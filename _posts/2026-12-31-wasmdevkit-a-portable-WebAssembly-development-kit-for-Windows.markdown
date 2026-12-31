---
title: 'wasmdevkit: a portable WebAssembly development kit for Windows'
date: 2026-12-31T00:15:56Z
tags: [c, cpp, wasm]
uuid: 0bfc16f3-ddc1-8f60-af7b-a011deb36566
---

In 2020 I made [w64devkit][], an no-install, no-nonsense C, C++, and
Fortran development environment for Windows, and my most successful
project. Obtaining a decent set of development tools for Windows was
unnecessarily difficult, practically out-of-reach for newcomers. It uses
Docker as a hermetic build environment *by side effect*: Build an image,
extract the build artifact, and discard the image. I [recently][] needed
WebAssembly tools to make WASI reactors, and just as before the offerings
were disappointing — though this time on all platforms — being incomplete,
messy, or non-standalone. So I solved it the same way with a new project:
**[wasmdevkit][]**. A small self-extracting archive with state-of-the-art
C and C++ toolchain (LLVM+[Binaryen][]), WASI runtimes, assembler, [binary
tools][wabt], [Wasm runtime][swashm] with WASI host (`wasm-run`), and the
**debut of a GUI WebAssembly debugger** (`wasm-debug`).

While w64devkit is a comprehensive development environment, including unix
utilities, shell, editor, build tools, and source control, *wasmdevkit is
just WebAssembly tools*, intended to complement w64devkit though by no
means requires it. Program names do not collide with w64devkit, most using
`wasm-` prefixes such as `wasm-cc` and `wasm-c++` for the compilers. For
example, with [u-config][]:

    $ wasm-cc -o pkg-config.wasm main_posix.c
    $ wasm-run pkg-config.wasm --help
    u-config 0.35.0 https://github.com/skeeto/u-config
    free and unencumbered software released into the public domain
    usage: pkg-config [OPTIONS...] [PACKAGES...]
      --cflags, --cflags-only-I, --cflags-only-other
      ...

Which links [wasi-libc][]. This particular project has its own WASI
runtime as a platform layer, and so a leaner freestanding build:

    $ wasm-cc -nostdlib -o pkg-config.wasm main_wasm.c

C++ programs link with LLVM's libc++, which is fairly lean as WebAssembly,
especially under LTO (`-flto`), which has both exception and no-exception
flavors. There are also 64-bit targets with `wasm64-cc`, etc., though
without WASI as it lacks a 64-bit definition.

The runtime, `wasm-run`, implements the full WebAssembly 3.0 specification
including exceptions and garbage collection. The C and C++ compilers also
target Wasm 3.0 exceptions by default, I believe the very first project to
distribute compilers in this configuration.

Despite the "web" in WebAssembly, **wasmdevkit is generally unsuited to
building software for the web**. In other words it does not replace
[Emscripten][]. It does not generate JavaScript glue to bind it into a web
page. You'd use it to craft `.wasm` modules to run in embedded contexts,
perhaps as a [software extension][recently]. This can include web contexts
if you're dealing with the bindings yourself.

When [I got into WebAssembly last year][init] I complained about the dire
debugging situation:

> Debugging Wasm programs is really dang hard!

At the time it was not possible to step through WebAssembly line by line
and inspect variables. My workaround was to build as a native program and
use a native debugger, or otherwise resort to printf debugging like a
caveman. So in [this year of debuggers][dcmake], wasmdevkit includes a
brand new debugger GUI for WebAssembly called `wasm-debug`.

[![](/img/screenshot/wasm-debug.png)](/img/screenshot/wasm-debug.png)

It reads DWARF and understands your program's types and exceptions. It's
the pleasant, first-class debugging experience we deserve. (Makes me wish
w64devkit had a debugger that worked this well…) It's a standalone `.exe`
so you can pluck it out of the kit and use it in any other context, Or
compile it from source on other platforms. It accepts the same command
line flags as `wasm-run`, except you can step through the program.

Neither `wasm-run` nor `wasm-debug` can run *reactors*, e.g. `_initialize`
entry point. Reactors require definitions for their non-WASI imports, and
so in practice they're not sufficiently standalone. Instead write a driver
*command*, e.g. `_start` entry point, that stubs these imports and drives
your tests. Then debug that driver.

wasmdevkit is the development environment I wished for a year and a half
ago. Better late than never! It's useful enough that it may be worth
porting to macOS and Linux as well.


[Binaryen]: https://github.com/webassembly/binaryen
[Emscripten]: https://emscripten.org/
[dcmake]: /blog/2026/04/07/
[init]: /blog/2025/04/04/
[recently]: /blog/2026/12/20/
[swashm]: https://github.com/skeeto/swashm
[u-config]: /blog/2023/01/18/
[w64devkit]: /blog/2020/05/15/
[wabt]: https://github.com/webassembly/wabt
[wasi-libc]: https://github.com/webassembly/wasi-libc
[wasmdevkit]: https://github.com/skeeto/wasmdevkit
