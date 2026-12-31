# Wirewright

<img width="300" alt="Wirewright MuSoma Logo" src="https://github.com/user-attachments/assets/0bb06a8f-8ddf-4e49-99fe-0c0b1f44b760" align="right" />
Wirewright treats programs as evolving worlds. You describe the initial state, symbolically, and Wirewright evolves it step-by-step. Changes between steps become your program's effects: from UI updates to file writes.

Here are some interesting aspects of Wirewright:

- Interactive components have insides, the same way a button in the real world is a box with a mechanism inside it. A Wirewright button is a tiny machine containing models of its own appearance, mice, inputs, and so on.
- Programs can look around and move.
- Editors inhabit the same world they edit.
- Sorting is understood as a law that reduces disorder.
- Some of the core distinctions of modern programming do not apply. The same _term_ can act as data, state, code, and UI.
- Instead of *evaluation*, Wirewright has *evolution* and *simulation*.

## Outline

This README is unfortunately quite long so I made this outline to make the whole thing easier to navigate.

The guides are more practically oriented and are my attempt to carefully introduce various parts of Wirewright. If you want to jump right into Wirewright, follow the guides:
- [Wirewright: The Guide (Part 0) — Introduction & basic nodes](<guides/Guide (Part 0).md>)
- [Wirewright: The Guide (Part 1) — Terms and variants of the feed node](<guides/Guide (Part 1).md>)
- [Wirewright: The Guide (Part 2) — Delay, discard, queue, path, fs, db](<guides/Guide (Part 2).md>)
- [Wirewright: The Guide (Part 3) — Transform, view, feed](<guides/Guide (Part 3).md>)
- [Wirewright: The Guide (Part 4) — Building interactive apps with MxRack](<guides/Guide (Part 4).md>)
- [Wirewright: The Guide (Part 5) — Basic grouping and self-observation](<guides/Guide (Part 5).md>)
- ... TODO ...

The guides and the associated assets are stored in the `guides/` directory. They are also shipped with each Wirewright release. Guides that you see here in the repo may not necessarily work with the latest release (the latest release might not have the necessary features). Instead, refer to the guides in the specific release.

There's the [Gallery](#gallery) section where I maintain a selection of screenshots and videos of Wirewright. Some of them can be outdated, but they should give you a rough idea of how Wirewright looks like regardless.

Then there are the more philosophical sections of this README:
- [Introduction to Wirewright](#introduction-to-wirewright) — What Wirewright is trying to do.
- [An overview of Wirewright](#an-overview-of-wirewright) —  What Wirewright is in practice.
- [A more detailed overview of Wirewright](#a-more-detailed-overview-of-wirewright) — Just like the title says.
- [References](#references) — How Wirewright relates to other things and work of other people.

Now to more technical sections:
- [Running Wirewright](#running-wirewright) — Describes how to download and run Wirewright.
- [Docs](#docs) — Describes where to find the documentation for the project.
- [Building Wirewright](#building-wirewright) — Describes how to build Wirewright from source.

I spend a lot of time in my dev cave isolated from the rest of the world, so I can be unavailable at times. But I do publish occasional videos on the YouTube channel of Wirewright: [Wirewright — YouTube](https://www.youtube.com/@wirewright). I'm also happy to discuss the project via GitHub Discussions, or if you want to talk to me directly, at homonoidian on Telegram — pick whichever one you like most, although if you were to ask me, Telegram is by far the most reliable choice.

Most documentation is still in progress, but the guides above will get you started, and the doctool has much of the rest.

The big disclaimer is that Wirewright is still deeply experimental (it isn't even versioned properly yet!), and can change quite a lot without much notice. So if you have any questions, or if you want to do something but don't know how, or if the thing wrecks itself in a fun way, feel free to communicate that to me.

## Gallery

Like in Blender you can have one or more projections of the same cube (say), in Wirewright, you can have one or more projections of the same *circuit*. In most screenshots and videos below, you'll see two projections of the same circuit: on the left is the *visual* projection (a window and so on), and on the right is a pretty-printed term. What I want to say is, both are effectively *views* of the same thing (and let me not digress on what that thing is!).

### MuSoma in MuSoma

One of peculiarities of having a self-hosted implementation of MuSoma (NOTE: it is still in progress) is that we can open and edit and see, live, how an instance of MuSoma runs & works inside another instance of MuSoma.

<img width="1920" height="1054" alt="MuSoma open in MuSoma, inner MuSoma shows the calculator example" src="https://github.com/user-attachments/assets/fae71e58-8443-49b4-93e3-e2f8a52c0b5a" />

### Todo list

This is an example of a basic CRUD TODO app. It also supports search and filtering. The whole app spans about 250 lines of code,
counting comments and blank lines. If you remove them it's about 130 lines, and I believe it's going to go down to sub-100 in
the near future. Of course the number means nothing but it *can* act as a loose "compression success score", as in how well
Wirewright manages to compress the concept and the implementation of an interactive app.

<img width="1920" height="1026" alt="TODO list app running in MuSoma" src="https://github.com/user-attachments/assets/454f5604-bce6-49aa-9694-dcfb426c1314" />

Reference: `examples/todo-list.musoma.wwml`.

### Pong

A simple implementation of the Pong game.

<img width="1920" height="1026" alt="Pong running in MuSoma" src="https://github.com/user-attachments/assets/325875fb-8d8a-4401-b931-53e39421308f" />

Reference: `examples/pong.musoma.wwml`.

### Calculator

This is an example of an interactive calculator. The UI manipulates "AST" directly instead of working with strings. The app is about ~200 lines of code, *including* comments, blank lines, etc. Starting from the middle of the video I show time-travel.

https://github.com/user-attachments/assets/5ec961a9-61f9-4761-91a3-428de10b709f

Reference: `examples/calculator.musoma.wwml`.

### SQLite

A very simple app that uses an SQLite database. The point is to show how databases can be represented in the symbolic world: as a black box that takes queries and spits out responses after some time. Starting from the middle of the video I show time-travel (which is pure; i.e., the database is not changed as I move through time).

https://github.com/user-attachments/assets/63624868-23b3-4990-9993-90dfd700d85e

Reference: `examples/sqlite.musoma.wwml`.

### Bounce

This is an example of a simple "moving" program. The `circuit` defines the boundaries of a "symbolic world". The backsystem `backsys` defines some "laws". And the `module` inside the world implements a basic bouncing behavior. The module is subjected to a mix of "laws" defined in the `backsys`, and the laws of Rack, which is the "ultimate" physics here, responsible for animating `backsys`, `circuit`, etc. themselves.

https://github.com/user-attachments/assets/8c4d54ae-669a-49fd-b9c5-4ff2528b3c33

Reference: `examples/bounce.rack.wwml`.

### Merge sort

This example demonstrates how merge sort (or something very much like it...) can be imagined as a symbolic machine (or a group of symbolic machines).

https://github.com/user-attachments/assets/3213e84f-2696-49a0-a286-5908f77ecbcd

Reference: `examples/msort.rack.wwml`.

### WebSocket server

In this example, I time-travel through a small "conversation". You can see how each connection is given its own `device`, and devices interact with each other using `sensor`s and `appearance`s. There is no centralized "chat" state inside the program; *the symbolic world itself* plays the role of centralized state, so to speak.

https://github.com/user-attachments/assets/a3141c05-4242-4b40-8a05-f2c632a659f3

Reference: `examples/websocket-chat.rack.wwml`.
## Introduction to Wirewright

What if a program was not a sequence of instructions, but a world? A world you can populate with things, then watch how they evolve one step at a time — how they give rise to new things as old things disappear and change; a world you can manipulate, live, introducing new things and removing the things you don't like.

Wirewright is an experimental project built around this idea: that a program is a live world containing symbolic things, and these things are subject to laws of physics -- *symbolic physics*; and also to an invisible "force" called the runtime.

Programs in most programming languages ultimately look like this:

```text
do A;
do B;
do C;
```

Even in cases where the surface appears declarative, there is still a machine down there and you're telling it how to carry out a task, step-by-step.  Your program may be a beautiful Haskell program, but to run, it must be compiled or in other ways translated to a sequence of instructions just like the one above. The underlying machine can then be an actual CPU, or it can be virtual — JVM, BEAM, and so on.

Wirewright is different. A Wirewright program is effectively a serialized snapshot of a world:

```wwml
(cell @x 100)
(cell @y)
(feed @x @y)
```

In this snippet, there are three *things*, called *nodes*: two `cell`s and one `feed`. One of the cells holds the number `100`.

The snippet is not a piece of code in the conventional sense. It isn't a sequence of instructions, and there is no machine that can "execute" it. Instead, it is a description of a symbolic world frozen in time. This description is called a *circuit* in Wirewright, and the term is synonymous to *symbolic world*, although the latter is mainly used in prose and the former in actual code. The snippet you see above can be *evolved*. In that sense it is a *seed*, the *zeroth* *frame* of evolution. As you turn the "crank of time", you get *frames*. All frames are immutable.

Now, all of this is very nice, but what does your CPU actually do when you run a Wirewright circuit, ifit can't be run in the conventional sense of the word?

Imagine *symbolic physics* as a function that takes a frame, and produces the next frame. The result is two frames: the predecessor and the successor frame. The seed above, with Rack (which you can imagine as a particular instance of symbolic physics — a particular function), produces the following frame:

```wwml
(cell @x)
(cell @y 100)
(feed @x @y)
```

That's the first thing your CPU does when it's running a circuit. It takes the current frame and uses a symbolic physics to produce the next frame, via pattern matching, rewriting, and so on.

The beautiful thing about having two frames, a predecessor and a successor frame, is that you can *diff* them: you can compute, algorithmically, a sequence of *actions* which tell you what has changed. That is, you can turn an otherwise opaque "physics" frame transition into a sequence of actions.

That's the second thing you CPU does when it's running a circuit. Given two successive frames, it diffs them (though most of the times only conceptually; see below), and obtains a list of actions. Some of these actions are treated as *effects*. They are used to manipulate real world assets through the operating system: create and destroy sockets, read and write files, and so on.

Then there's the third thing that's sort of intertwined with the second in practice. The CPU is busy making *projections* — various bidirectional views — of the circuit. The same circuit can be *looked at* as a collection of windows containing graphical and interactive elements of all sorts. It can be *looked at* as a collection of socket servers and clients, too. Another way to *look at* the same circuit can be as an audio graph. These projections are constantly being derived and inspected by the CPU, and the *intertwined* part above refers to how the projections themselves are viewed as frames, to be diffed, and the resulting actions analyzed.

The fourth thing Wirewright does when it's running a circuit is it listens for real world events (user interactions, file changes, network packets, and so on) and *manipulates* the circuit symbolically to incorporate those events.

Now let's look at how day-to-day programming looks like in Wirewright. Instead of telling an existing general-purpose machine how to do things step-by-step through *algorithms* (which must specify the behavior of the machine exhaustively and preemptively), you arrange specialized *machines* and other kinds of *symbolic objects* to do tasks. The result is analogically closer to a factory or a bureaucracy, with queues, workers, managers, homeostatic and other cybernetic loops, devices, chains, producers, consumers, black boxes, and so forth.

As an interesting consequence, machine-building machines become possible; as do machine-controlling machines, and so forth. The limit is, really, your imagination.

One of the central themes of Wirewright is an attempt to make programming be more about *nouns* and systems of interacting nouns (machines; organisms, even, if you forgive me my metaphor) — nouns rather than verbs (algorithms, plans, sequences of instructions, decisions, and so on). In other words, instead of telling the machine what to do in each case, you set up a world, and let that world react to its surroundings: "relax" its way into equilibria (through symbolic physics), *generating* or *synthesizing* behavior along the way (through diffing); grow structure in response to stimuli (through those stimuli manipulating the world with their "God's hand"), etc. To give a simple example of this noun-oriented approach, you do not *select* or *query* (both are not at all nouns), but have a *sensor* (a noun!) that supplies a continuous view; and instead of *notifying* a sensor you maintain an *appearance* (a noun!) that sensors can see and incorporate into their view.

As a side note, the terminology of *seed*s, *evolution*, and so on is borrowed primarily from the field of cellular automata, which Wirewright can be related to (I am deliberately loose here, see the References section at the bottom).

Wirewright can also be seen through the lens of a game analogy. Imagine Wirewright as implementing a game, but instead of entities you have data structures, and instead of graphics you have extended S-expressions; and physics is not about boxes and vectors and collisions and other kinds of math, but about making data structures interact with each other in various ways through rewrite rules.

## An overview of Wirewright

Wirewright is an *ecosystem*. The major components of this ecosystem are:
- **Data and syntax**: Terms (immutable values such as numbers, strings, dictionaries, etc.), WwML (a notation for expressing terms)
- **Pattern matching, transformation, and evaluation** of terms: Alloy (a structural templating language, a bit like JSX), Nitrene (an expression language, a bit like Excel formulas), M1 (a pattern matching engine).
- **Styling and graphics**: Microfold (a styling engine; imagine if Tailwind was CSS, that's roughly what Microfold is), Scenery (layout and graphics).
- **Symbolic physics and IO**: Rack (symbolic physics), Harmony (something remotely resembling Kubernetes but for IO).
- **Interface**: MuSoma (an interactive graphical environment for Rack), irack (a command-line interface to Rack).


## A more detailed overview of Wirewright

So what is Wirewright? Good question. As a software project (as opposed to a philosophical endeavor of mine), [my definition of Wirewright](https://youtu.be/rkWXB-3ReV0) is an ecosystem of components which together support a particular "style" of symbolic computation -- one that is heavily inspired by physics. I call this "style" *symbolic physics*.

At the foundation of Wirewright are **terms**. All terms are immutable. There are six types of terms: numbers, strings, booleans, symbols, dictionaries, and blobs (for binary data). Dictionaries are of most interest. Conceptually, a dictionary is a list of *entries*, where each entry is the pair `(key, value)`, and keys are unique. An entry can be an *item* (its key is 0 or a successor of an item key), or a *pair* (all other entries). Items therefore form a chain called the *itemspart* (i.e., keys 0, 1, 2, etc.). The rest of entries form the dictionary's *pairspart*.

A term is an abstract object, a kind of "Platonic" entity. The machine represents them with bits and bytes and trees in memory, but for a human, a *text* representation is much more useful. Wirewright Main Language, WwML for short (and if you want it even shorter, ML), is such a representation.

**WwML** started as S-expressions extended with key-value pairs, e.g. `(/ 1 2 precision: 3)`. Over time, it evolved into a notation with *a lot* of shorthands, so much so that sometimes it stops looking like S-expressions at all:

```wwml
(limit _ ⍊ up-w⫽h: (arg ±λ ⍊ -◇_) ±⟦min,max⟧-w⫽h)
  <> {λ: ^(⟦max,min⟧ ⟦min,max⟧-w⫽h λ), ◇: true}
```

Much of WwML doesn't look like this, though; this is an exaggeration to prove my point about shorthands. It looks like a normal language, even if a little bit unconventional. See the examples below for how "normal" stuff looks like, as well as the `examples/` directory, `runtime/`, and `tests/`. These directories are full of WwML code so you can acquaint yourself with it "in its natural habitat".

Terms can be matched and transformed using **M1**, a pattern matching and *backmapping* engine. If Wirewright was an organism, M1 would be its sensory organ.

**Alloy** is a structural templating language. Structural templating is like Lisp's `quote`, `unquote`, `quasiquote`. It can also be compared with something like JSX. Alloy looks roughly like this:

```wwml
(^each (fragments as fragment_)
 (^match fragment
   (when (m-span text_string)
     (^each ((words text) as word_string)
       ^word))
   (when (m-key key_)
     (Key ^key))
   (when (m-key expects-mode_ key_)
     (^unless (= mode expects-mode)
       (Key "Esc"))
     (Key ^key))))
```

Here, things starting with `^` pertain to Alloy.

**Nitrene** is more conventional: it treats a term as a conventional program, with function calls and such. It is called an *expression language*, and plays a role similar to the one played by formulas in Excel. In the Alloy example above, expressions such as `(= mode expects-mode)`, `(words text)` and so on are Nitrene.

**Microfold** is part of the UI stack. It implements Tailwind-like styling among other things (such as e.g. "cue flow", a bidirectional flow of "cues" which lets you do things like group hover).  Below is an example showing Microfold (`style: "..."`) , Alloy, and Nitrene simultaneously:

```wwml
(group style: "flow-row vertical:flow-col px-3 py-3/2 -@only:border-b-sm -@only:border-theme-overlay in-focused:bg-theme-surface"
       vertical: ^(= preferred-direction vertical)
   (group style: "flow-row gap-3/2 fr-1"
     (icon ^icon style: "center-y")
     (p ^path style: "fr-1 leading-none"))
   (p ^*center style: "flow-row gap-3/2 fr-2")
   (p ^*right style: "flow-row gap-3/2"))
```

**Scenery** is a vector graphics and layout engine. Microfold is lowered to Scenery, emitting descriptions of the UI containing things like `img`s, `svg`s, `text` nodes, `x-stack`s and `y-wrap`s. Scenery is then tasked with converting those descriptions to arrays of pixels.

**Rack** is a specimen of *symbolic physics*. In fact, at times, it is closer to being a meta-physics. Rack introduces concepts like `cell`s, `backsys`tems (think simultaneous rewrite laws) and so on. The "meta" aspect is from the fact that most of Rack is concerned with the definition of rules, rule application, rewriting, and so forth. Rack is one of the central components of Wirewright. In fact, in many descriptions of Wirewright (such as the one in the very beginning of this readme), we are actually talking about Rack.

**Harmony** is the thing managing servers, clients, and other kinds of IO for Rack — restarting them and so on

Finally, there's **MuSoma**. It is an interactive graphical environment for Rack. Like some systems divide themselves into a *graphical interface* and a *kernel*, Wirewright has the division between MuSoma and Rack.
## Running Wirewright

You should hopefully be able to just [download the latest release](https://github.com/wirewright/wirewright/releases/latest).

It's an archive which you will have to extract. Inside the archive are:
- `musoma-x86_64.AppImage`, an AppImage for MuSoma, a GUI for Rack.
- `irack`, short for *interactive Rack*, a static binary which you can use to interact with Rack directly, if MuSoma doesn't work for you (e.g. you're on a server or using WSL), is too slow, or feels bloated.  `irack` is used in some of the basic tutorials.
- `doctool`, a static binary to serve Wirewright docs as `127.0.0.1:9811`.
- `examples/`, the examples directory (the same one as in the repo).

To run MuSoma, make the AppImage executable if it isn't already:

```console
chmod +x musoma-x86_64.AppImage
```

Then you should be able to run one of the examples.

```console
./musoma-x86_64.AppImage examples/calculator.musoma.wwml
```

If you want to start MuSoma with an empty file, you'd probably want to have an editor in it. You can create the file and put the editor in it like so:

```console
echo '((I modify: true structural: true multiline: true compose: true) ("" * "") 0)' > /tmp/example.wwml
```

The `((I ...) ...)` thing *is* the editor, and you've just placed it in the world.

Then you can run MuSoma:

```console
./musoma-x86_64.AppImage /tmp/example.wwml
```

If you hit `Shift-R` in normal mode (which MuSoma starts in), you'll be able to edit `/tmp/example.wwml` and MuSoma will live-reload. Do note that any running state will be lost on reload.

> [!NOTE]
> A notable inconvenience which is actually a feature for now is that Wirewright doesn't quit when you close the window (by pressing "X"); it only hides the window. You'll have to Ctrl-C by hand.
>
> This isn't exactly a bug, more of a "design complication". MuSoma can be thought of as a "server" which "watches" the file you give it. When you close the window, well, you close the window... One action among many, that's it. If the program wanted to react to that, it should be able to, since the window, like many other things in Wirewright, is too a symbolic object, which the program can observe.
## Docs

### In MuSoma

Hover over things to learn more about them in the MuSoma app (or, well, at least about things I've bothered implementing tooltips for...)

The main things of interest right now are the examples. See the `examples/` directory.

If you feel like exploring, look into the `runtime/` directory and the `*.wwml` files in it.

Consider opening MuSoma with the various examples and clicking the arrows and panning around.

Hit `?` in MuSoma in Normal mode to open the help pane. Right now it's pretty much empty, but in the future, I hope to make it into a help center with access to the `doctool`.

#### Basic controls

- In the right pane (the circuit pane) you can pan around by pressing
  the Left button and dragging.
- You can also zoom in/out using the mouse wheel while over the circuit
  pane. Use the Middle button to reset zoom.
- In Normal mode, *you* control the pan. In Insert mode, *the editor* in
  the circuit controls the pan. Imagine the circuit pane as a "camera", which
  follows your instructions in Normal mode, but tracks/follows the editor
  in Insert mode. You can still pan/zoom in Insert mode, but the "camera"
  will force the editor to remain in focus, preventing you from zooming or
  panning it out of view.
- Use `+` and `-` in Normal mode to increase / decrease REM, which is the root
  font size on which most of the UI depends. Note, however, that certain designs/
  examples may start overflowing & get clipped as you increase the size,
  in particular because the window size in the left pane is defined in pixels...
  but, I digress, I know.

### For Wirewright in general

Use the `doctool` binary that is shipped with the latest release. It serves docs, which are baked into the binary. It serves them at `127.0.0.1:9811`. Just run the doctool using something like `./doctool`. The doctool is a static binary which doesn't depend on anything else.

### Misc

Note also that you check out the tests in `tests/` to get a feel of what the system is capable of at the moment, and the approximate scope of the project. The names may all sound a little bit weird, but that's not something I can control, unfortunately; the names work, they're short, and have nice abbreviations; so I'm all for them. Referring to things with foo, bar, X, Y, or Greek letters is more or less in the past at this point, although some components of the project are still named this way.


## Building Wirewright

> [!NOTE]
> Wirewright currently only runs on Linux.

### Building with Docker

This is probably the easiest way to build Wirewright. Note that I'm not an expert
on Docker, so the Dockerfiles may not be the best ones on the planet.

You can use the `build` shell script:

```console
sh build.sh
```

It will eventually output ww-dist.tar.gz (which is the same ww-dist I put in Releases).
The archive contains the AppImages, binaries, and miscellaneous files.

> [!NOTE]
> AppImages built this way may produce OpenSSL errors on some distros, breaking Wirewright's networking.
>
> The hacky way to fix them is to run MuSoma (or `irack`, or MxRack) with the SSL_CERT_DIR environment variable pointing to your distro's SSL certificates directory. See also: https://github.com/rustls/openssl-probe/blob/main/src/lib.rs
>
> Hopefully I'll have time to fix this sometime. The idea is to do what the Rust library I've linked does, as far as I understand.

### Building without Docker

Wirewright can be built with Crystal 1.21.0 or later. If I forget to update the version number here, please remember that Wirewright more than likely depends on the newest features and bug-fixes in Crystal. So you are advised to build Wirewright with the latest version of Crystal.

### Dependencies

You will need to install [Crystal](https://github.com/crystal-lang/crystal) before building Wirewright.

Wirewright requires the following libraries. You should install them before building
the project. Most Linux distributions have these in their package registry.

- [SDL2](https://www.libsdl.org/) (but we are migrating to SDL3, so it should also be installed)
- [FriBidi](https://github.com/fribidi/fribidi)
- [FreeType](https://freetype.org/)
- [HarfBuzz](https://github.com/harfbuzz/harfbuzz)
- [GMP](https://gmplib.org/)
- [PCRE2](https://github.com/PCRE2Project/pcre2)
- [SQLite3](https://sqlite.org)

If you get a linker error, this probably means I forgot to include something in
the list above. Let me know if that's the case so that it can be made more accurate.

Wirewright vendors the following libraries (see the vendor/ directory):

- [PlutoVG](https://github.com/sammycage/plutovg)
- [PlutoSVG](https://github.com/sammycage/plutosvg)
- [Raqm](https://github.com/HOST-Oman/libraqm)
- [Unibreak](https://github.com/adah1972/libunibreak/)
- [XXhash](https://github.com/Cyan4973/xxHash)

> [!NOTE]
> Wirewright vendors `.a` files that I built on my machine. I didn't set anything
> while building them so they should run fine as long as you're on x86-64. However,
> this is really brittle unless you happen to have the same versions of dependencies
> as I have or later. So:

If the linker or something else explodes with weird errors, this probably
means `.a`s shipped with Wirewright are junk for your machine, for whatever reason -- modern tech is complicated enough, I suppose. So you may need to build them yourself.

Each package in vendor/ is structured reasonably well (... I guess?) to answer
any questions you might have, such as which version of the package to build. Some
packages have the patched code there (for transparency, I include a PATCHES file
as well). Others don't: you'll have to find their code and clone it yourself,
according to the VERSION file. Afterwards, simply replace the `.a`s shipped
with Wirewright with your ones.

An alternative route for you is to inspect Dockerfiles in build/ and see what you
have to install and do. One notable detail is that you can build with the `syslibs`
flag (`dev g <preset>; dev flag syslibs`) to use system libraries instead of
the vendored ones unconditionally, which may be helpful if you want most control.

### Installing shards

```console
shards install
```

### Building the dev tool

Wirewright uses a custom dev tool to manage the various subprojects inside the repo. You can build
the dev tool with:

```console
crystal build src/dev.cr --progress
```

### Using the dev tool

After running the dev tool build command you should be able to run the `dev` executable:

```console
./dev
```

There are several *presets* available. You can print them with:

```console
./dev g
```

Right now, the only interesting presets are `tests` and `musoma`. Switch using:

```console
./dev g tests # or musoma
```

And build with:

```console
./dev b
```

You should then have the `testtool` executable, which will run tests in the `tests/` directory.
Or `musoma`, which is, well, MuSoma.

To build the doctool, first, generate the articles.txt file:

```console
./dev g docdump && ./dev r
```

Then build the doctool:

```console
./dev g doctool && ./dev b
```
## References

I think Wirewright combines a lot of existing ideas into something (hopefully) coherent.

The relevant ideas come mainly from the field of *cybernetics*. My thinking appears to have been influenced in particular by Francisco Varela, Humberto Maturana,  Niklas Luhmann.

Another bunch of ideas comes from cellular automata, in particular from Stephen Wolfram's A New Kind of Science book and his Physics Project.

There are considerable similarities with so-called propagators (see The Art of the Propagator).

Some inspiration is coming from the work of Michael Levin, and also Joscha Bach.

Complex systems and systems theory and philosophy appear relevant. Wirewright's notion of a *world* or a *circuit* is very similar if not the same as the notion of a *system* in the most general sense of the word; although an important difference is, I think, the fact that a system's behavior is determined by its composition more than any imposed *laws* (as in laws of physics); although of course laws act as the thing that "evaluates" or time-steps the system eventually. Put plainly, a *world* in Wirewright's sense is matter under law; whereas a system is more like a set of interacting components.

On the side of philosophy, Wirewright appears (to my untrained eye) to be aligned with what is called the "non-reductive physicalism" approach to the mind-body problem -- if one applies Wirewright's "worldview" onto the latter, that is.

Bret Victor demonstrated what interactivity means, and Wirewright tries to follow his advice.

*Obviously* I must reference Casey Muratori and Jonathan Blow.

The ideas of Alan Key have proved useful as well.

The *term* side of the project and the project's focus on immutability are greatly inspired by the work and talks of Rich Hickey.

Wirewright is influenced and inspired by biology, in particular cellular biology and neurobiology.

There are significant influences from philosophy as well, especially from the fields of philosophy of consciousness, phenomenology, and metaphysics.

Since the project is in active development, it is very early to attribute and link things precisely. Hopefully, that would be possible later.

The project did not start with a "research" phase but rather with improvisation, so it is hard to pinpoint exactly what influenced me and where it comes from; hence the very vague words "ideas" and "work" in the references above. I am sure no part of Wirewright is truly new, though. Clearly, a lot of things Wirewright touches are well-studied in academia: in automata theory, in term rewriting, in reactive systems, transition systems, graph and hypergraph rewriting, and so on. I am not smart enough (or interested? or both?) to explore these topics deeply, so all I know about them are their names and their very loose meanings. The *synthesis* of the aforementioned ideas and stuff, together with the goal of *practicality*, is where my hopes on the project's usefulness are.

### Misc

Wirewright's Microfold is heavily inspired by (and in some places copies!)  [Tailwind CSS](https://tailwindcss.com/)

Wirewright MuSoma includes colors from the following themes.

- [Rose Pine](https://rosepinetheme.com)

