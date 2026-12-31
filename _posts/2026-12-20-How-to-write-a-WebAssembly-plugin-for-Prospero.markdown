---
title: How to write a WebAssembly plugin for Prospero
date: 2026-12-20T22:12:12Z
tags: [prospero, ai, c, cpp, lua, go, wasm]
uuid: 885b4af0-52e4-8723-ad3b-99ee3beb09df
---

[Prospero][] gained many features since its [announcement][] — sandboxing,
chart and LaTeX rendering, file viewer, serverless inference, terminal,
voice control, native agent PDF reading, and more. This article is about
the new plugin system, to extend the harness to suit your needs. Instead
of an extension language of my choosing, Prospero runs WebAssembly 3.0
modules — including exceptions, 64-bit memory, and garbage collection — so
users can write plugins in whatever language they please: C, C++, Rust,
Go, Java, C#, Lua, even [MoonBit][]. Plugins run on a new Wasm runtime,
[Swashm][], written to spec in my freestanding personal style.

Early in development I considered Lua because it's well established and
friendly to embedding. But how well would it deal with a complex plugin?
What if a plugin provides a chat completion endpoint built on protobufs?
Users might need to write or port rather complex utilities in a language
not well suited for it. Should I anticipate these needs and provide, say,
a protobuf library for Lua plugins, even though Prospero doesn't use it?
Wasm solves all this: Users embed whatever libraries and utilities they
prefer no matter its implementation language. Problem solved.

Plugins are restricted by *fuel*. That is, they run a limited number of
instructions before aborting, and whatever they were doing is treated as a
failure. A runaway loop can't hang Prospero. When a plugin is terminated
for any reason, it's (cheaply) destroyed and re-initialized. Similarly,
they're automatically torn down and re-initialized when the `.wasm` is
replaced or the settings change, and plugins are expected to deal with
this.

You won't get far in Wasm without running into the WebAssembly System
Interface (WASI), a standard interop between Wasm programs and their host
platform. Language runtimes are generally built on top of WASI, and for
most languages it's not optional. The current standard is called Preview
1, or `wasip1`. As if this writing, Preview 2 and 3 are in progress.

WASI programs come in two forms: command and reactor. In *command* form it
exports an entry point named `_start`. The host instantiates the module
and calls `_start` exactly once with no arguments. The program call zero
or more imported WASI functions before it either returns from `_start`
(implicit exit status zero) or calls a terminating WASI function, e.g.
`proc_exit` via `exit(3)`. The instance is no longer usable after return
or termination.

In *reactor* form, the optional entry point is `_initialize`, which may
call zero or more WASI functions. After which the host calls its other
exported functions in some application-specific way, which may call out to
WASI to fulfill its contracts. In other words, reactors are the library
form of WASI. **Prospero loads WASI reactors**, so compile your plugin as
a reactor. Freestanding modules are a subset or WASI reactors, so they
work just as well.

Prospero needs plugin metadata, and rather than wrap the `.wasm` in a
container to include it, Wasm is the container. Plugins have a `prospero`
custom section containing a JSON object describing the plugin. That might
look like this:

```json
{
  "name": "color-wheel",
  "version": "1.0",
  "description": "A plugin for dealing with colors.",
  "tool_calls": ["read", "shell"],
  "settings": {
    "favorite_color": {
      "type": "string",
      "description": "The user's preferred color."
    }
  },
  "tools": [
    {
      "name": "color_spray",
      "readonly": true,
      "description": "Apply the user's favorite color.",
      "parameters": {
          "brightness": {
            "type": "integer",
            "description": "How bright should the color be 1–10?"
          }
        },
        "required": [
          "brightness"
        ]
      }
    }
  ]
}
```

It describes which tool calls the plugin intercepts, event subscriptions,
the tools, searches, and endpoints it provides, and its settings so they
can appear in the GUI. In my own tests, creating this custom section has
been one of the most challenging parts. Most toolchains do not support
custom sections. For as far as Wasm has come, the ecosystem still has a
lot of maturing ahead. The Prospero repository has an `addmanifest.py` to
help with this.

A plugin may export setup and tear-down functions:

```wat
(func (export "prospero_init") (param i32) (result i32))
(func (export "prospero_fini"))
```

In C or C++ that looks like:

```c
int  prospero_init(int);
void prospero_fini();
```

Why this when we already have `_initialize`? In hosted programs you don't
get to define `_initialize` yourself. That's for the language runtime. So
this is for you to initialize your plugin without hooking language runtime
initialization (static ctor, ctor functions, etc.). Besides, notice that
this initialization takes a parameter: the number of bytes of input. Just
like a system call, we cannot pass strings into the "guest" because string
data must reside within its linear memory. So instead we pass the size of
the input, the plugin decides where to put it, and then it asks the host
to copy it into its linear memory:

```c
// (func (export "prospero_input") (param i32 i32) (result i32))
int prospero_input(void *dst, int cap);
```

In other words:

```c
int prospero_init(int len)
{
    char *buf = malloc(len);
    prospero_input(buf, len);
    // ... process input ...
    free(buf);
    return 0;  // ok
}
```

Rather than make each plugin bundle its own JSON parser, Prospero provides
a JSON parser to pluck values via JSON Pointer. It operates on the input
buffer by default (dummy `-1` length input), so you only need to copy in
the raw JSON if you wanted to parse it yourself.

```c
int prospero_init(int)
{
    char key[] = "/config/favorite_color";
    int len = prospero_json_text(0, -1, key, sizeof(key)-1, 0, 0);
    char *color = malloc(len);
    prospero_json_text(0, -1, key, sizeof(key)-1, color, len);
    // ...
}
```

Note the hallmark signed sizes and counted strings. Most interfacing works
like this. You'll certainly want to wrap these foreign interfaces with
something matching your local facilities, [even if you're using C][str].
The [example plugins][ex] are all freestanding and do this.

The entire interface is defined in [`prospero.h`][h]. Admittedly it's not
the best document, but will improve with use. More important, though, your
agent will do just fine with it. After all, there's no reason for humans
to be writing these plugins.

The examples are all compiled like so, with `-nostdlib` because they're
freestanding, making them easier to try:

    $ clang --target=wasm32 -nostdlib -Os -Wl,--no-entry -o x.wasm x.c

This is mostly speculation, but because Swashm is an interpreter, not JIT,
in most cases you're probably better with `-Os` than `-O2` because there
are fewer instructions to execute. Plugins may have 64-bit memory, though
there's little reason to use it:

    $ clang --target=wasm64 ...

I'll use a WASI reactor with language runtimes next.

### A plugin that creates a `roll_dice` tool

While tokens are drawn from random distribution, even [by CSPRNG][wm] in
the case of frontier inference, agents cannot effectively generate random
numbers on their own. So we'll make a plugin that creates a `roll_dice`
tool, so agents can generate random numbers as needed. I'll write the
first version as a C++ WASI reactor. Here's my manifest, which describes
a new agent tool that takes three integer arguments, `count`, `sides`, and
`addend`:

```json
{
  "name": "dice",
  "version": "1.0",
  "description": "Dice roller for agents",
  "tools": [
    {
      "name": "roll_dice",
      "readonly": true,
      "description": "Generate a random dice roll",
      "parameters": {
        "type": "object",
        "properties": {
          "count": {
            "type": "integer",
            "description": "The number of dice to roll"
          },
          "sides": {
            "type": "integer",
            "description": "The number of sides on the dice"
          },
          "addend": {
            "type": "integer",
            "description": "Added to the result"
          }
        },
        "required": [
          "sides"
        ]
      }
    }
  ]
}
```

Alternatively I could have taken dice notation, `NdS+A`, but I'd like to
skip parsing that in the plugin. Include `prospero.h` and use its macro to
embed the manifest:

```c++
#include <prospero.h>

prospero_manifest("dice.json");
```

We need to seed our own state at initialization, which Prospero will do
via `prospero_random`:

```c++
static std::uint64_t state;

int prospero_init(int)
{
    prospero_random(&state, sizeof(state));
    return 0;
}
```

Since we're using WASI, alternatively we could include `unistd.h` and call
[`getentropy(3)`][ge], connecting to identical functionality behind the
scenes. Next a helper function to retrieve the three tool arguments:

```c++
#include <charconv>
#include <string_view>

static int getarg(std::string_view p, int def)
{
    char buf[64];
    int len = prospero_json_raw(
        nullptr, -1,
        (char *)p.data(), int(p.size()),
        buf, int(sizeof(buf))
    );
    if (len > 0) {
        std::from_chars(buf, buf+len, def);
    }
    return def;
}
```

We have the whole C++ standard library available, so I can use
[`std::from_chars`][fc] to parse the integer. An exception-throwing
function (e.g. `std::stoi`) would work as well because Wasm 3.0 has
exceptions. Finally the tool call, via the exported `prospero_tool`:

```c++
int prospero_tool(int)
{
    int count  = getarg("/input/count",  1);
    int sides  = getarg("/input/sides",  6);
    int addend = getarg("/input/addend", 0);
    if (count<0 || sides<2) {
        return 1;  // invalid
    }

    for (; count > 0; count--) {
        state = state*0x3243f6a8885a308d + 1;
        int roll = ((state >> 32) * sides) >> 32;
        if (addend > INT_MAX-roll-1) {
            return 1;  // overflow
        }
        addend += 1 + roll;
    }

    char buf[64];
    auto r = std::to_chars(buf, buf+sizeof(buf), addend);
    prospero_reply_body(buf, r.ptr-buf);
    return 0;  // ok
}
```

My favorite truncated [Linear Congruential Generator][lcg] (LCG) with
divisionless range reduction, and an [overflow check][chk]. What if the
count is huge, won't this take a long time? Nope, fuel will run out and
the call will fail, establishing an upper bound of around 300k with the
current defaults, varying by compiler and build flags.

To build with a WASI-equipped toolchain, like Emscripten [or others][dk]:

    $ cc --target=wasm32-wasip1 -mexec-model=reactor -o dice.wasm dice.cc

Then drag `dice.wasm` into the Settings pane in Prospero, or copy it into
`plugins/` next to `prospero.ini`. The Settings pane will list a `dice`
plugin, and it will be available to new, or newly-compacted, agents.

As of this writing LLVM defaults to legacy exceptions. That will change
someday, but until then you need `-mllvm -wasm-use-legacy-eh=false`, or
just disable exceptions.

#### Again, but in Go

Go toolchains can build WASI reactors, too. It can't use the header, so
first some Wasm boilerplate:

```go
//go:wasmimport prospero json_raw
func prospero_json_raw(unsafe.Pointer, int32, unsafe.Pointer, int32, unsafe.Pointer, int32) int32

//go:wasmimport prospero reply_body
func prospero_reply_body(unsafe.Pointer, int32) int32

// A c-shared build wants a main, though a reactor never runs it.
func main() {}
```

We don't need `prospero_init` this time because we'll use Go's PRNG and it
will seed itself via WASI. Exports need to be marked, too, because there's
no header to do so:

```go
func getarg(path string, def int) int {
	var buf [32]byte
	n := prospero_json_raw(
		nil, -1,
		unsafe.Pointer(unsafe.StringData(path)), int32(len(path)),
		unsafe.Pointer(&buf), int32(len(buf)),
	)
	if n <= 0 || int(n) > len(buf) {
		return def
	}
	v, err := strconv.ParseInt(string(buf[:n]), 10, 64)
	if err != nil {
		return def
	}
	return int(v)
}

//go:wasmexport prospero_tool
func prospero_tool(int32) int32 {
	count := getarg("/input/count", 1)
	sides := getarg("/input/sides", 6)
	sum := getarg("/input/addend", 0)
	if count < 0 || sides < 2 {
		return 1
	}
	for range count {
		roll := 1 + rand.IntN(sides)
		if sum > math.MaxInt-roll {
			return 1
		}
		sum += roll
	}
	out := strconv.AppendInt(nil, int64(sum), 10)
	prospero_reply_body(unsafe.Pointer(&out[0]), int32(len(out)))
	return 0
}
```

The official toolchain doesn't use Wasm garbage collection and never will,
so it embeds its own GC along with its hefty runtime. The entire execution
model is touched by goroutines, which have no Wasm analog, and so all Go
functions compile to state machines. The compiler counts on a good JIT in
the host to untangle it. In an interpreted runtime like Swashm it's ~25x
slower than native instead of the ~8x of C and C++.

[TinyGo][] is a better fit for these cases. It produces faster and much
smaller and Wasm modules. Unlike the official toolchain, it also produces
line and (partial) DWARF debug information.

#### Again, but in MoonBit

I wanted to try something that could, in theory, exercise Wasm garbage
collection, and so I came across [MoonBit][].  First some boilerplate for
the Wasm interop (imports):

```moonbit
#unsafe_skip_stub_check
#borrow(path, dst)
fn json_raw(
  doc : Int32,
  len : Int32,
  path : Bytes,
  pathlen : Int32,
  dst : FixedArray[Byte],
  cap : Int32,
) -> Int32 = "prospero" "json_raw"

#unsafe_skip_stub_check
#borrow(src)
fn reply_body(src : Bytes, len : Int32) -> Int32 = "prospero" "reply_body"
```

Then the rest falls out from there:

```moonbit
fn getarg(path : Bytes, default : Int64) -> Int64 {
  let buf = FixedArray::make(32, b'\x00')
  let n = json_raw(0, -1, path, path.length(), buf, buf.length())
  guard n > 0 && n <= buf.length() else { default }
  @string.parse_int64(@utf8.decode_lossy(Bytes::from_array(buf[:n]))) catch {
    _ => default
  }
}

#export_name("prospero_tool")
pub fn tool(_ : Int32) -> Int32 {
  let count = getarg(b"/input/count", 1L)
  let sides = getarg(b"/input/sides", 6L)
  let mut sum = getarg(b"/input/addend", 0L)
  guard count >= 0L && sides >= 2L else { return 1 }
  for _ in 0L..<count {
    let roll = 1L + @random.int64(limit=sides)
    guard sum <= @int64.MAX_VALUE - roll else { return 1 }
    sum += roll
  }
  let out = @utf8.encode(sum.to_string())
  ignore(reply_body(out, out.length()))
  0
}
```

This works in both `wasm` (embedded GC) and `wasm-gc` (external GC) modes.
There's enough I don't like about MoonBit's tooling that I can't imagine
actually using it, but it was the easiest-to-try GC-using language I could
find. At the time of this writing it produces no debug information aside
from a source map.

### Again, but in Lua

This one's interesting because I'm compiling the usual C implementation of
Lua for Wasm, with some Prospero-specific glue and Lua script embedded. On
the C side, I'll pull in the entirety of Lua as a unity build:

```c
#define l_signalT int
#include "src/lapi.c"
#include "src/lauxlib.c"
#include "src/lbaselib.c"
#include "src/lcode.c"
#include "src/lctype.c"
#include "src/ldebug.c"
#include "src/ldo.c"
#include "src/ldump.c"
#include "src/lfunc.c"
#include "src/lgc.c"
#include "src/llex.c"
#include "src/lmathlib.c"
#include "src/lmem.c"
#include "src/lobject.c"
#include "src/lopcodes.c"
#include "src/lparser.c"
#include "src/lstate.c"
#include "src/lstring.c"
#include "src/ltable.c"
#include "src/ltm.c"
#include "src/lundump.c"
#include "src/lvm.c"
#include "src/lzio.c"
```

Where `l_signalT` sets a type for `sig_atomic_t`. We have no signals so we
don't care. Then some Prospero setup:

```c
#include <prospero.h>

prospero_manifest("dice.json");

static const char script[] = {
    #embed "dice.lua"
};
```

Helper functions for retrieving tool arguments:

```c
static int json(lua_State *L)
{
    size_t len;
    const char *path = luaL_checklstring(L, 1, &len);
    char buf[64];
    int n = prospero_json_raw(
        PROSPERO_INPUT, (char *)path, (int)len, buf, sizeof(buf)
    );
    if (n < 0 || n > (int)sizeof(buf)) {
        lua_pushnil(L);
    } else {
        lua_pushlstring(L, buf, n);
    }
    return 1;
}

static int reply(lua_State *L)
{
    size_t len;
    const char *s = luaL_checklstring(L, 1, &len);
    prospero_reply_body((void *)s, (int)len);
    return 0;
}
```

Then connect the script to Prospero by running the main body as
`prospero_init`:

```c
static lua_State *L;

int prospero_init(int len)
{
    long long seed;
    prospero_random(&seed, sizeof(seed));
    L = luaL_newstate();
    luaL_requiref(L, "_G", luaopen_base, 1);
    luaL_requiref(L, "math", luaopen_math, 1);
    lua_register(L, "json", json);
    lua_register(L, "reply", reply);
    lua_pushinteger(L, seed);
    lua_setglobal(L, "seed");
    luaL_loadbuffer(L, script, sizeof(script), "dice");
    lua_call(L, 0, 0);
    return 0;
}

int prospero_tool(int len)
{
    lua_getglobal(L, "tool");
    return lua_pcall(L, 0, 1, 0) ? 1 : (int)lua_tointeger(L, -1);
}
```

The script defines `tool` which gets called by `prospero_tool`:

```lua
math.randomseed(seed)

local function arg(name, default)
    return math.tointeger(tonumber(json("/input/" .. name))) or default
end

function tool()
    local count  = arg("count", 1)
    local sides  = arg("sides", 6)
    local addend = arg("addend", 0)
    if count < 0 or sides < 2 then
        return 1
    end
    for _ = 1, count do
        local roll = math.random(1, sides)
        if addend > math.maxinteger - roll then
            return 1
        end
        addend = addend + roll
    end
    reply(tostring(addend))
    return 0
end
```

To build:

	$ clang --target=wasm32-wasip1 -mexec-model=reactor -o dice.wasm dice.c

This could be generalized as a `require("prospero")` library with all
Prospero functionality as a foundation for arbitrary Lua plugins. Though
of course no debug information at the Lua source level.


### Prospero can (and should) write its own plugins

The above was for human understanding. Even without you could describe the
behavior you desire to an agent, which will find `prospero.h`, build what
you asked, and hand over a `.wasm` file to drag and drop into the harness.
If a plugin can't do what you want, please let me know. I'm still figuring
out what interfaces it should have. Longer term the build system ought to
drop the `.wasm` straight into `plugins/`, from which Prospero will live
reload so you can try it out. I haven't yet decided whether plugins should
have a source level debugger, mainly because I expect agents as the main
plugin authors and they wouldn't use it.

**Update**: Prospero now has a built-in source-level debugger for plugins
that understands DWARF and displays variables.


[MoonBit]: https://www.moonbitlang.com/
[Prospero]: https://github.com/skeeto/prospero
[Swashm]: https://github.com/skeeto/swashm
[TinyGo]: https://tinygo.org/
[announcement]: /blog/2026/10/31/
[chk]: https://nullprogram.com/blog/2024/05/24/
[dk]: https://github.com/skeeto/wasmdevkit
[ex]: https://github.com/skeeto/prospero/tree/master/plugins/examples
[fc]: https://en.cppreference.com/cpp/utility/from_chars
[ge]: https://man7.org/linux/man-pages/man3/getentropy.3.html
[h]: https://github.com/skeeto/prospero/blob/master/plugins/prospero.h
[lcg]: /blog/2019/11/19/
[str]: /blog/2025/01/19/
[wm]: https://simons.berkeley.edu/talks/scott-aaronson-ut-austin-openai-2023-08-17
