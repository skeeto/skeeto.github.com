---
title: Progressive web apps are great for deploying some kinds of software
date: 2026-12-18T20:36:17Z
tags: [cpp]
uuid: 6c84c4b4-ce88-8661-b161-46e107b7182d
---

I've been excited about WebAssembly (Wasm) ever since [getting into it a
couple years ago][wasm]. Despite its name, the key is to not think of it
as a web technology, but as software extension through language-agnostic,
embedded programming. My favorite techniques of [developing without a
language runtime][fav] are more timely than ever, which produce tiny,
efficient Wasm images.

That being said, only one of the web apps I'm sharing today was written in
that style, as [agents only got a handle on it this past September][ssg].
Though they all run as native desktop applications, and are simultaneously
desktop, web, and mobile apps in one build. In other words, [progressive
web apps (PWAs)][pwa]. Here are the ones worth checking out, ascending by
popularity:

* [Solitaire](https://nullprogram.com/solitaire) (Sawayama rules)
* [Triples](https://nullprogram.com/triples) (Threes! clone)
* [Euchre](https://nullprogram.com/euchre)
* [Twenty Four](https://nullprogram.com/twenty-four)
* [Shogi](https://nullprogram.com/shogi)

When you visit, even on desktop, you are given an install button (location
bar, etc.), depending on platform, browser, browser version, and seemingly
random chance. In app form it has the same permissions as a website — it
cannot directly touch your file system, etc. — but _appears_ like a native
app. It's discreetly running inside a browser tab and uses `localStorage`
and such. I'm just happy I have a way to create mobile apps without mobile
development tools. I can develop as a native desktop/laptop app, then
deploy as a Wasm-based PWA.

PWAs and Wasm are orthogonal, but they go well together. I could have
written these in JavaScript instead of C++, but I'm happier working in the
latter and it produces better results.

As native desktop applications, you can build a native version with
nothing but a C++ toolchain and CMake, including [w64devkit][]. Easy:

    $ cmake -B build
    $ cmake --build build --parallel

I say in the title "some software." I couldn't deliver a toolchain like
w64devkit in any usable form as a PWA, nor a coding harness like Prospero.
Commercial software in PWA form is tied to a service, with the real meat
running on the server, not the client, so just the UI can be deployed as
PWA. It's a great fit for these little, free games, though.

The rest of this article summarizes the games and why I made them. I've
spent more time playing each than it took me to make them, which makes
them a success in my book. By that measure, maybe the first time I've ever
made a successful game.

### Solitaire

![](/img/pwa/solitaire.png)

In particular this is based on [Last Call BSS][bbs] Sawayama Solitaire. My
wife is hooked at wanted a version she could play on her phone.

It's more strategic than Klondike due to reducing random chance. Cards in
the tableau are face up so you can plan ahead, the stock becomes a spare
slot once emptied, and you can put any card on empty slots. It's explained
with graphics in the built-in tutorial. Most random Sawayama deals are
already winnable, but in my version all games are winnable. Ahead of time
I pre-computed a whole lot of proven-winnable seeds, embedded in the app.

Source: <https://github.com/skeeto/solitaire>

### Triples

![](/img/pwa/triples.png)

I bought a copy of *Threes!* on Humble Bundle years ago, but the DRM-free
APK I got no longer works on any supported version of Android. Besides, my
wife now has an iPhone. So I made my own faithful PWA version that works
everywhere.

You're more likely familiar with 2048, a successor to Threes!, and the
goal is similar. Slide up, down, left, or right to combine tiles into
larger-valued tiles. Score as high as possible before inevitably running
out of moves. After playing a whole lot of it, too much depends on chance
for my tastes. A string of bad luck — which happens eventually — ends a
long run, and you're helpless to stop it.

Source: <https://github.com/skeeto/triples>

### Euchre

![](/img/pwa/euchre.png)

For years I enjoyed playing Euchre with friends and family, so I made an
app version. It was also an early test making something with [Prospero][].
Nothing special, just standard 4-player Euchre rules. It's not nearly as
fun as playing with real people, and, again with this one, now that I've
played more than ever I've found luck plays a larger role than I realized.

Source: <https://github.com/skeeto/euchre>

### Twenty Four

![](/img/pwa/twenty-four.png)

An version of [Math 24][] with my own personal take on interface. The goal
is to arrive at 24 from the four cards via arithmetic operations. Warning:
Some problems [require fractions][pw].

In my version you tap and drag a card over another card, then flick it
towards one of the four operators on the outside edges to combine them.
Once you get the hang of the interface it's half the fun.

Most puzzles have multiple solutions. They aren't grouped by difficulty,
so you may get a string of easy ones then a hard one that stumps you for
awhile.

Source: <https://github.com/skeeto/twenty-four>

### Shogi

![](/img/pwa/shogi.png)

I've been playing Shogi weekly with a friend for over four years now, so I
made my own PWA version I could play on my phone. Like Euchre it's a lot
more interesting with a person, but I've used the app to improve. Though
I'm still not very good, because I'm unable to beat my own game.

The AI is my favorite kind: [Monte Carlo Tree Search][mcts]. Among my
PWAs, this one uniquely uses Web Workers for multi-threading, coordinating
through share memory. Browser vendors locked this feature behind HTTPS,
gaving me a bit of difficulty in testing. Only a bit because, as I said,
these are also native desktop applications, too, and the (anticipated) PWA
part was added late.

Source: <https://github.com/skeeto/shogi>


[Math 24]: https://www.4nums.com/
[Prospero]: /blog/2026/10/31/
[bbs]: https://www.zachtronics.com/last-call-bbs/
[fav]: /blog/2025/01/19/
[mcts]: /blog/2017/04/27/
[pw]: https://possiblywrong.wordpress.com/2017/03/11/the-hardest-24-puzzles/
[pwa]: https://en.wikipedia.org/wiki/Progressive_web_app
[ssg]: /blog/2026/10/04/
[w64devkit]: https://github.com/skeeto/w64devkit
[wasm]: /blog/2025/04/04/
