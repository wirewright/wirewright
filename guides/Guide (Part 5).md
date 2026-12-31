In this part of the guide, we're going to go back to using `irack`. We're going to cover several nodes concerned with *grouping* and *observation*.

## `group`

The simplest specimen is `group` (`rack.group`), which we are already familiar with. It is used to treat zero or more nodes as a single unit — a *group*. In `seed.wwml`, write:

```wwml
(group
  (cell @x 0)
  (cell @y)
  (feed @x @y))
```

Running this produces:

```bash session
$ ./irack --single-step seed.wwml
(group
  (cell @x 0)
  (cell @y)
  (feed @x @y))
<Press Enter>
  
(group
  (cell @x)
  (cell @y 0)
  (feed @x @y))
<Press Enter>

$
```

The wrapping `group` is ignored entirely. If we move some things out of the group:

```wwml
(cell @x 0)
(group
  (cell @y)
  (feed @x @y))
```

This will not change how the circuit evolves:

```bash session
$ ./irack --single-step seed.wwml
(cell @x 0)
(group
  (cell @y)
  (feed @x @y))
<Press Enter>
  
(cell @x)
(group
  (cell @y 0)
  (feed @x @y))
<Press Enter>

$
```

Nodes immediately below `group` are called its *children*. That is, it's either *children*, if there can be zero or more of them, or it's *child* if there can be zero or one of them. The same goes for most other nodes we are going to cover here — `module`, `locals`, and so forth. They, too, have *children*.

Groups aren't very useful by themselves. They are most often seen in combination with `node`. We will cover `node` soon. *Styled* groups are very common in MxRack — they behave like normal Rack groups, but also have the `style: _` pair. The pair asks MxRack to interpret the group visually.

Groups can also be used (to a *very* limited extent) to optimize circuits, but this is going to be less true in the future when the implementation of Rack is more advanced. In fact, I'd actively discourage you from even thinking these things — *optimization*! It is more or less in the domain of Wirewright to optimize things — not in your domain. That's part of the philosophy that comes "pre-packaged" with Wirewright — you cede some things to us, and gain others, such as well-defined self-modification and self-observation. But you have to remember there is also optimization in your domain — closer in essence to big O complexity.

To explain the optimization point further, I can say this: in a sense, having more *compartmentalization* makes it easier for Rack to navigate your circuit; which in turn leads to less work during lookups, traversals, and so forth, internally. However, in most practical circuits, there is already enough compartmentalization — so you *probably* don't need to think about this. After some work on the Wirewright end — which I can't promise will come very soon — you *definitely* won't have to think about any of this. The thing is self-optimizing and self-indexing — to the extent that my laziness allows :^)

## `module`

The next node we're going to look at is the `module` node (`rack.module`). The module node is related to the idea of *scopes* in conventional languages ­— lexical scopes to be precise.

`module` is basically a group. Additionally, it carries a *bindings* dictionary. The bindings dictionary binds edges *inside* the module to edges *outside* it. So the keys of a bindings dictionary refer to edges inside the module, and the corresponding values refer to edges outside it. A useful mnemonic is to imagine the values of keys to be "evaluated" in the outer scope. For example, in:

```wwml
(cell @foo 0)
(cell @bar)
(module {@x: @foo, @y: @bar}
  (feed @x @y))
```

... the module says in its bindings dict that edge `@x` comes from the outside, where it is known as `@foo`; and then `@bar` is known internally under the name `@y`. 

In the example, the `feed` node is the only child of `module`. The circuit evolves like so:

```bash session
$ ./irack --single-step seed.wwml
(cell @foo 0)
(cell @bar)
(module {@x: @foo, @y: @bar}
  (feed @x @y))
<Press Enter>
  
(cell @foo)
(cell @bar 0)
(module {@x: @foo, @y: @bar}
  (feed @x @y))
<Press Enter>

$
```

The bindings dict of `module`s is *closed*: edges not mentioned in it are excluded from the interior of the module. Now try this:

```wwml
(cell @foo 0)
(cell @bar)
(module {@x: @foo}
  (feed @x @bar))
```

Here, we "import" `@foo` under `@x`, but do not do so for `@bar`. This results in immediate quiescence:

```bash session
$ ./irack --single-step seed.wwml
(cell @foo 0)
(cell @bar)
(module {@x: @foo}
  (feed @x @bar))
<Press Enter>

$
```

…. which is caused by the fact that the `feed` node is unable to find a cell at its destination edge, `@bar`. `feed`'s lookup ascends, queries the module for `@bar`, and gets deflected with "No, I don't know what `@bar` is." As there are no other active nodes in the circuit — only inert `cell`s — the circuit reaches quiescence, causing `irack` to quit.

Note that it doesn't matter whether the edges are "defined" inside or outside the module (with the corresponding interior or exterior name).

In fact, there is no notion of "defining edges" in Rack. Edges are simply groups that nodes may choose to participate in. Edges are declared *on site*: there is no special time or place when or where you have to "define" them. Nodes agree on edges independently (predominantly through *you*).

So in this example:

```wwml
(cell @foo 0)
(cell @bar)
(module {@x: @foo, @y: @bar}
  (feed @x @y))
```

... the `feed` node inspects the `@x` edge. Its lookup ascends through the module to `@foo`. The same kind of thing happens for `@y`. Thus `feed` finds both `cell`s, and moves the `0` from one to the other.

We can try placing `cell`s inside the module. Note that we will have to use the respective interior names: 

```wwml
(module {@x: @foo, @y: @bar}
  (cell @x 0)
  (cell @y))
(feed @foo @bar)
```

Stepping this circuit gives:

```bash session
$ ./irack --single-step seed.wwml
(module {@x: @foo, @y: @bar}
  (cell @x 0)
  (cell @y))
(feed @foo @bar)
<Press Enter>
  
(module {@x: @foo, @y: @bar}
  (cell @x)
  (cell @y 0))
(feed @foo @bar)
<Press Enter>

$
```

So it doesn't matter where the cells or edges are "defined"— inside or outside the module — because cell lookups can descend as well as they can ascend.

It is therefore best to imagine modules as *selectively permeable membranes*. They help do edge translation and isolation. Philosophy aside, though, it's often convenient to think of `module`s simply as scopes.

## `locals`

`module` is closed but sometimes you want it to be open. That is, sometimes you want a select few of edges to be local, and make all other edges flow through unrestricted.

The `locals` node exists just for that. It allows you to specify a list of local edges. It then *blocks* ascending and descending lookups specifically for those edges, and lets lookups for all other edges flow through unrestricted.

Consider the following circuit:

```wwml
(cell @foo 0)
(cell @bar)
(locals (@bar)
  (cell @bar)
  (feed @foo @bar))
```

It evolves as follows:

```bash session
$ ./irack --single-step seed.wwml
(cell @foo 0)
(cell @bar)
(locals (@bar)
  (cell @bar)
  (feed @foo @bar))
<Press Enter>
  
(cell @foo)
(cell @bar)
(locals (@bar)
  (cell @bar 0)
  (feed @foo @bar))
<Press Enter>

$
```

Here, the `locals` node asks for a fresh local `@bar` edge. Inside, both `cell` and `feed` are attached to the edge. The `feed` node also refers to `@foo`. This reference flows right through `locals` up to the `@foo` cell.

## `guard`

The next interesting node is `guard`. In `seed.wwml`, write:

```wwml
(queue (@x @xs) (1 2 3))

(guard (@x 1)
  (feed @x @a))

(guard (@x 2)
  (feed @x @b))

(guard (@x 3)
  (feed @x @c))

(cell @a)
(cell @b)
(cell @c)
```

The result looks like this:

```bash session
$ ./irack --single-step seed.wwml
# Frame 0 (seed)
(queue (@x @xs) (1 2 3))
(guard (@x 1) (feed @x @a))
(guard (@x 2) (feed @x @b))
(guard (@x 3) (feed @x @c))
(cell @a)
(cell @b)
(cell @c)
<Press Enter>

# Frame 1
(queue (@x @xs) (2 3))
(guard (@x 1) (feed @x @a))
(guard (@x 2) (feed @x @b))
(guard (@x 3) (feed @x @c))
(cell @a 1)
(cell @b)
(cell @c)
<Press Enter>

# Frame 2
(queue (@x @xs) (3))
(guard (@x 1) (feed @x @a))
(guard (@x 2) (feed @x @b))
(guard (@x 3) (feed @x @c))
(cell @a 1)
(cell @b 2)
(cell @c)
<Press Enter>

# Frame 3
(queue (@x @xs) ())
(guard (@x 1) (feed @x @a))
(guard (@x 2) (feed @x @b))
(guard (@x 3) (feed @x @c))
(cell @a 1)
(cell @b 2)
(cell @c 3)
<Press Enter>

$
```

The `guard` node enables or disables its children based on whether the cell (or more generally, the place) it refers to is occupied. Moreover, it enables the children only if the value that occupies the cell matches the `guard`'s pattern:

```text
           pattern (here, simply the literal `1`)
           v
(guard (@x 1)
        --
        cell/place to watch
        
  (feed @x @a)) ] children
```

In our example circuit above, we have three guards. Each has a pattern. We've set the whole thing up so that the patterns are mutually exclusive: none of them overlap. So only one `guard` is ever going to be active in a frame — or none will, in case `@x` is something none of the guards recognize.

Now, in Frame 0, the term at `@x` — the head of the queue — is `1`, so the first guard is happy. It enables its children — here only one child, `(feed @x @a)`.  The feed carries out its task and moves `1` to `@a`. We see the result of this in Frame 1.

In Frame 1, `@x` is `2`, so the first guard is no longer active; now the second one is. So, similarly, we see `(feed @x @b)` — its child — carry out its task and move `2` to `@b`. This is reflected in Frame 2.

In Frame 2, the third guard is active, and its feed moves the `3` to `@c`.

Finally, in Frame 3, we see the outcome of the whole setup:  the queue is empty, the cells are occupied, and none of the guards are active.

Now, our guard nodes have only one child. It is easy to imagine guard nodes with many children. For example, we can modify our example like so:


```wwml
(queue (@x @xs) (1 2 3))

(guard (@x 1)
  (feed @x @a)
  (feed @x @b)
  (feed @x @c))

(cell @a)
(cell @b)
(cell @c)
```

Here, the guard node has the three `feed`s as its children:

```text
           pattern (here, simply the literal `1`)
           v
(guard (@x 1)
        --
        cell/place to watch
        
  (feed @x @a)  ] 
  (feed @x @b)  ] children
  (feed @x @c)) ]
```

Running the modified example produces:

```bash session
$ ./irack --single-step seed.wwml
# Frame 0 (seed)
(queue (@x @xs) (1 2 3))
(guard (@x 1)
  (feed @x @a)
  (feed @x @b)
  (feed @x @c))
(cell @a)
(cell @b)
(cell @c)
<Press Enter>

# Frame 1
(queue (@x @xs) (2 3))
(guard (@x 1)
  (feed @x @a)
  (feed @x @b)
  (feed @x @c))
(cell @a 1)
(cell @b 1)
(cell @c 1)
<Press Enter>

$
```

The `guard` is happy because `@x` is `1`. Thus it enables its children — it lets them evolve, participating in the formation of the next frame. The children — the three `feed` nodes — all agree that the front item of the queue should be removed. Then each feed places its copy of the item  in the corresponding cell. This whole process produces Frame 1.

When Rack attempts to produce Frame 2, it finds an unhappy `guard`: `@x` is no longer `1` but `2`. Therefore, the guard prevents its children from evolving — from participating in the formation of the next frame. Since Rack has nothing else to evolve in the circuit, it declares quiescence, so `irack` exists.

An important thing to note is that guards suspend the evolution of their content *immediately*. So wrapping a bunch of nodes in a `guard` is not the same as having a proper shutdown procedure. In fact, it doesn't take much thought to see the two things — `guard` and shutdown — are basically unrelated.

So why am I bringing this up? This is because, especially in MxRack, you'll want to hide things — for example, buttons or popups. I can't speak for everyone, but my hand immediately reaches for `guard`. The matter is a bit more nuanced, though.

Sometimes guards are a good choice. Other times, they're not. This is because the interior of the guard is basically frozen in time when the guard deactivates. Later, when the guard activates, the interior is unfrozen. Sometimes that's fine. Other times, you'll essentially see a frozen computation continue from where it left off , get to a "clean" state, and then let you proceed.

For example, imagine a button that you can press. The button is inside a guard. Pressing the button deactivates the guard. The result is that on press, visually, the button disappears. In the circuit, though, inside the guard, the button ends up "frozen"in the pressed state.

Unfreezing it later, it briefly appears visually in the pressed state, and it quickly "unpresses" itself. It is fairly easy to see why: the button, upon "waking up", has to "fix" itself first — reacquaint itself with its surroundings, notice it's not being hovered anymore, and so forth. Sometimes, the whole affair may look "glitchy", even though it's not a glitch in the strictest sense of the word.

In cases where it matters, you can use Microfold's `present` and `absent` utilities which only hide the visuals. Another approach is to use `node` to populate and unpopulate a `slot`, avoiding the problem entirely, and also making life easier for Rack — as there would now be no possibility for it to wander into effectively invisible and inactive things while navigating the circuit.

Again, I'm only mentioning all this — arguably in a quite out-of-narrative way — because not understanding this "bit" me. Knowing all this, it is possible to "wield" `guard` and other nodes with much more deliberation and confidence.

An interesting example featuring `guard` and how it suspends execution, is this:

```wwml
(cell @turn 0)
(view (@turn ±n @turn) ^(mod (+ n 1) 2))

(guard (@turn 0)
  (module {}
    (cell @x 0)
    (cell @y)
    (feed @x @y @x)))
    
(guard (@turn 1)
  (module {}
    (cell @x 0)
    (cell @y)
    (feed @x @y @x)))
```

Stepping the circuit produces:

![Video of the circuit](<./slides/Guide 5/guard.mp4>)

I've highlighted the guards that are active on the respective frame. On the next frame, you see that the guard has been evolved by Rack, and is now inactive. The whole process can continue indefinitely.

## `node`

The next node we're going to look at is called `node`. We've already encountered it in the previous part of the guide. However, I did not provide much explanation.

The `node` node is concerned with observation and manipulation of arbitrary nodes. To hype things up a bit, let me say that `node` is among the philosophical "killer features" of Wirewright.

First, `node` lets you inspect a snapshot of its child — as it was in the complete previous frame, or equivalently as it is at the start of the current frame. `node` lets you modify the child in an arbitrary way. In that sense, it works pretty much like a `cell`:

```wwml
(node @x 0)
(node @y)
(feed @x @y)
```

Runs like so:

```bash session
$ ./irack --single-step seed.wwml
(node @x 0)
(node @y)
(feed @x @y)
<Press Enter>

(node @x)
(node @y 0)
(feed @x @y)
<Press Enter>

$
```

Simultaneously, `node` lets its child evolve. Consider the following seed:

```wwml
(node @x (delay 100 "Just to have something here"))
(reading @x)
```

Running it produces:

```bash session
$ ./irack --single-step seed.wwml
# Frame 0 (seed)
(node @x (delay 100 "Just to have something here"))
(reading @x)
<Press Enter>

# Frame 1
(node @x (delay 99 "Just to have something here"))
(reading @x (delay 100 "Just to have something here"))
<Press Enter>

# Frame 2
(node @x (delay 98 "Just to have something here"))
(reading @x (delay 99 "Just to have something here"))
<Press Enter>

# Frame 3
(node @x (delay 97 "Just to have something here"))
(reading @x (delay 98 "Just to have something here"))
<Ctrl-C>

$
```

`reading` is an auxiliary node that lets you inspect what value is currently at an edge. Imagine it as a kind of probe, metaphorically like a multimeter or an oscilloscope. As I've said in one of the first parts of this guide, I still haven't given names to these different "species" of nodes — but there definitely is "speciation". We've already encountered one candidate "species" — symbolic machines such as `fs` . Nodes such as `reading` are perhaps another — of the "instrumentation" species.

In the example above, in Frame 1, we see `reading` reflect the state of the node `@x` at the start of Frame 1 (or equivalently, in the complete previous frame Frame 0). Since `@x` is not modified, it evolves to `(delay 99 ...)`. Subsequent frames continue likewise.

With `node`, your modifications win. But if you don't modify anything, the child's modifications (due to evolution) win. For example, in the following circuit, we're modifying the node using `view`:

```wwml
(node @x (delay 100 "Just to have something here"))
(view (@x (delay ±n _) @x) ^(+ n 1))
```

Notice how we're incrementing `delay`'s counter in the `view`, whereas with evolution, we'd expect it to decrement.

```bash session
$ ./irack --single-step seed.wwml
(node @x (delay 100 "Just to have something here"))
(view (@x (delay ±n _) @x) ^(+ n 1))
<Press Enter>

(node @x (delay 101 "Just to have something here"))
(view (@x (delay ±n _) @x) ^(+ n 1))
<Press Enter>

(node @x (delay 102 "Just to have something here"))
(view (@x (delay ±n _) @x) ^(+ n 1))
<Ctrl-C>

$
```

`view` is winning here, and `delay` is "starved" of evolution. This works even for nested structures. Take `group` as a child:

```wwml
(node @x
  (group
    (cell @a 0)
    (cell @b)
    (feed @a @b @a)))
(node @y)
(feed @x @y @x)
```

Here, `feed` is the source of modifications to both `node`s, rather than `view` as in our previous example.

```bash session
$ ./irack --single-step seed.wwml
(node @x
  (group
    (cell @a 0)
    (cell @b)
    (feed @a @b @a)))
(node @y)
(feed @x @y @x)
<Press Enter>

(node @x)
(node @y
  (group
    (cell @a 0)
    (cell @b)
    (feed @a @b @a)))
(feed @x @y @x)
<Press Enter>

(node @x
  (group
    (cell @a 0)
    (cell @b)
    (feed @a @b @a)))
(node @y)
(feed @x @y @x)
<Ctrl-C>

$
```

Notice how the `group` is never given a chance to evolve. The feed just makes the two `node`s throw it to each other, like a "hot potato", not giving a chance to even a step of evolution inside `group`.

Since we're familiar with inhibited `feed`s, we can try introducing a delay of one tick with the following "quirky contraption":

```wwml
(node @n
  (group
    (cell @a 0)
    (cell @b)
    (feed @a @b @a)))
(node @m)

(feed (not @x) @n @m)
(feed (not @x) @m @n)

(cell @x .)
(cell @y)
(feed @x @y @x)
```

Stepping the circuit produces:

![Video of the circuit](<./slides/Guide 5/node-feed.mp4>)

`node`s can contain nested `node`s. They can contain anything, really, but it's useful to highlight this specific fact.

```wwml
(node @contraption
  (group
    (node @in)
    (node @out (cell @b))
    (feed @a @b)))

(cell @temp (cell @a 100))
(feed @temp @in)
(view (@out (cell _ _) (over @contraption)) (^splice))
```

Let's see what happens:

```bash session
$ ./irack --single-step seed.wwml
# Frame 0 (seed)
(node @contraption
  (group
    (node @in)
    (node @out (cell @b))
    (feed @a @b)))
(cell @temp (cell @a 100))
(feed @temp @in)
(view (@out (cell _ _) (over @contraption)) (^splice))
<Press Enter>

# Frame 1
(node @contraption
  (group
    (node @in (cell @a 100))
    (node @out (cell @b))
    (feed @a @b)))
(cell @temp)
(feed @temp @in)
(view (@out (cell _ _) (over @contraption)) (^splice))
<Press Enter>

# Frame 2
(node @contraption
  (group
    (node @in (cell @a))
    (node @out (cell @b 100))
    (feed @a @b)))
(cell @temp)
(feed @temp @in)
(view (@out (cell _ _) (over @contraption)) (^splice))
<Press Enter>

# Frame 3
(node @contraption)
(cell @temp)
(feed @temp @in)
(view (@out (cell _ _) (over @contraption)) (^splice))
<Press Enter>

$
```

In Frame 0, we see `(cell @a 100)` stored in the `@temp` cell ­— as a regular term, a dictionary that consists of three items: the symbol `cell`, the edge `@a` (same as writing `(edge a)`), and the number `100`.

In Frame 1, we see the `(feed @temp @in)` node move `(cell @a 100)` from `@temp` to `@in` (which is found inside the `node @contraption`).

In Frame 2, `(feed @a @b)` finds both of its cells `(cell @a 100)` and `(cell @b)` (both inside nested `node`s), and performs the move. At the end of Frame 2, we see `100` is now inside `(cell @b)`: `(cell @b 100)`.

In Frame 3, the `view` notices that the `@out` node contains an occupied cell, namely `(cell @b 100)`. The view then replaces the `@contraption` node with `(^splice)`. The latter is a way, in Alloy, to basically say, "replace this with nothing".

Importantly, as we saw in previous examples and as we can see now in this last one, `node`s have no boundary between their interior and their exterior. Edges in the interior of a `node` can refer to nodes outside it, and vice versa:

```wwml
(node @contraption
  (group
    (cell @x 100)
    (feed @x @y)))
(cell @y)
```

Running this produces:

```bash session
$ ./irack --single-step seed.wwml
(node @contraption
  (group
    (cell @x 100)
    (feed @x @y)))
(cell @y)
<Press Enter>

(node @contraption
  (group
    (cell @x)
    (feed @x @y)))
(cell @y 100)
<Press Enter>

$
```

Moreover, this applies to the `node`'s own edge too. In the interior of the node, the `node`'s edge is available and can be inspected.

```wwml
(node @contraption
  (reading @contraption))
```

Stepping the circuit produces:

```bash session
$ ./irack --single-step seed.wwml
(node @contraption
  (reading @contraption))
<Press Enter>

(node @contraption
  (reading @contraption
    (reading @contraption)))
<Press Enter>

(node @contraption
  (reading @contraption
    (reading @contraption
      (reading @contraption))))
<Press Enter>

(node @contraption
  (reading @contraption
    (reading @contraption
      (reading @contraption
        (reading @contraption)))))
<Ctrl-C>

$
```

The closest thing I can relate this to in the real world is making a mirror reflect itself. As time progresses (in our case discrete evolution steps), the "tunnel" of `reading`s will deepen. The tunnel will continue deepening indefinitely (currently, there is no limit, but one is planned).

The example above works and doesn't turn into infinite regress (within the current frame, that is) thanks to the combination of three things: discrete time, synchronous evolution, and immutability.

As we saw already, a `node` presents a *snapshot* of its interior at its edge. The snapshot is "captured" at the end of the previous frame, or equivalently at the beginning of the current one. It is not live, so the thing doesn't blow up.

Here's another example using self-reference. This tiny contraption copies itself through nesting:

```wwml
(node @current
  (module {@parent: @current}
    (feed (copy @parent) @current)
    (node @current)))
```

The output is as follows:

```bash session
$ ./irack --single-step seed.wwml
(node @current
  (module {@parent: @current}
    (feed (copy @parent) @current)
    (node @current)))
<Press Enter>

(node @current
  (module {@parent: @current}
    (feed (copy @parent) @current)
    (node @current
      (module {@parent: @current}
        (feed (copy @parent) @current)
        (node @current)))))
<Press Enter>

(node @current
  (module {@parent: @current}
    (feed (copy @parent) @current)
    (node @current
      (module {@parent: @current}
        (feed (copy @parent) @current)
        (node @current
          (module {@parent: @current}
            (feed (copy @parent) @current)
            (node @current)))))))
<Ctrl-C>

$
```

It's possible for a node's interior to modify itself, which sort of blends the two modes of interaction with a `node` (its modification as a cell vs. evolution of its interior):

```wwml
(node @contraption
  (group
    (cell @count 0)
    (view (@contraption (group (cell @count ±n) me_) @contraption)
      (group
        (cell @count ^(+ n 1))
        ^me))))
```

The above is, really, one of the more baroque ways of simply incrementing the count:

```bash session
$ ./irack --single-step seed.wwml
(node @contraption
  (group
    (cell @count 0)
    (view (@contraption (group (cell @count ±n) me_) @contraption)
      (group
        (cell @count ^(+ n 1))
        ^me))))
<Press Enter>

(node @contraption
  (group
    (cell @count 1)
    (view (@contraption (group (cell @count ±n) me_) @contraption)
      (group
        (cell @count ^(+ n 1))
        ^me))))
<Press Enter>

(node @contraption
  (group
    (cell @count 2)
    (view (@contraption (group (cell @count ±n) me_) @contraption)
      (group
        (cell @count ^(+ n 1))
        ^me))))
<Ctrl-C>

$
```

This example can be simplified quite a bit by using the `backsys` node, which we'll cover later in the guide. In fact, this is a nice opportunity to see what the point of `backsys` and *backmaps* in particular is, even before we experiment with them specifically:

```wwml
(node @contraption
  (group
    (cell @count 0)
    (backsys @contraption
      (group (cell _ ±n) _) <> {n: ^(+ n 1)})))
```

Running this produces:

```bash session
$ ./irack --single-step seed.wwml
(node @contraption
  (group
    (cell @count 0)
    (backsys @contraption
      (group (cell _ ±n) _) <> {n: ^(+ n 1)})))
<Press Enter>

(node @contraption
  (group
    (cell @count 1)
    (backsys @contraption
      (group (cell _ ±n) _) <> {n: ^(+ n 1)})))
<Press Enter>

(node @contraption
  (group
    (cell @count 2)
    (backsys @contraption
      (group (cell _ ±n) _) <> {n: ^(+ n 1)})))
<Ctrl-C>

$
```

So a `node` offers a way to "fence off" a portion of a *live* circuit and give it a name. `node` lets the circuit observe its constituents. Additionally, `node` lets the circuit manipulate its constituents: create them, remove them, or modify them in various ways. In other words, `node`s in a circuit are a piece of "self-monitoring and self-manipulation equipment".

`node` is also a way to go from computing about *data* (e.g. in cells) to computing about *live nodes*. A `node` wrapping a `node` then offers a way to compute about *live nodes computing about live nodes*. This "cybernetic tower" can continue indefinitely. By stacking nodes this way, you move to higher and higher orders of observation and manipulation (though most of the times, in an arguably toy way).

Another interesting example is using a `node` to manipulate a `view`'s template. The following is a tiny demo of the unprecedented dynamism and self-modification capabilities offered by Wirewright/Rack (I'm sorry for the marketing lingo here).

(Note that in this case I'm going to use a `backsys` right away; just bear with me. At some point the things you can express with backsystems become basically impossible or very hard to express with nodes like `view` or `transform`, which I'd argue is the case here.)

```wwml
(cell @a 100)
(node @view (view (@a ±a @b) ^(+ a 1)))
(cell @b)

(backsys @view
  (view _ ^(+ a ±n)) <> {n: ^(+ n 1)})
```

This gives us the following:

```bash session
$ ./irack --single-step seed.wwml
# Frame 0 (seed)
(cell @a 100)
(node @view (view (@a ±a @b) ^(+ a 1)))
(cell @b)
(backsys @view
  (view _ ^(+ a ±n)) <> {n: ^(+ n 1)})
<Press Enter>

# Frame 1
(cell @a 100)
(node @view (view (@a ±a @b) ^(+ a 2)))
(cell @b 101)
(backsys @view
  (view _ ^(+ a ±n)) <> {n: ^(+ n 1)})
<Press Enter>

# Frame 2
(cell @a 100)
(node @view (view (@a ±a @b) ^(+ a 3)))
(cell @b 102)
(backsys @view
  (view _ ^(+ a ±n)) <> {n: ^(+ n 1)})
<Press Enter>

# Frame 3
(cell @a 100)
(node @view (view (@a ±a @b) ^(+ a 4)))
(cell @b 103)
(backsys @view
  (view _ ^(+ a ±n)) <> {n: ^(+ n 1)})
<Ctrl-C>

$
```

In Frame 1, we see `view` compute `@b` with the template `(+ a 1)`. The result is `(cell @b 101)` — 100 plus 1. Simultaneously, the higher-order `backsys` changes the `view`'s template to `(+ a 2)`. 

In Frame 2, we see `view` compute `@b` with the template `(+ a 2)`. The result is `(cell @b 102)` — 100 plus 2. Simultaneously, the higher-order `backsys` changes the `view`'s template to `(+ a 3)`. 

In Frame 3, ... you get the idea.

I can keep writing about `node`, but I think the idea has more or less crystallized: it offers the circuit a way for to modify its own constitution.

The crucial thing is that it's not unique in that. The distinction between `node` and some other nodes — which we'll cover in the next part of the guide — is that it doesn't impose any boundary between the interior and exterior. Therefore, it must necessarily have some semantic peculiarities (most of which we've already covered; most importantly, the preference of exogenous manipulation through the edge over endogenous evolution).

## `node` with a pattern

There's a useful variant of `node` — node with a pattern. To demonstrate it, I'll rewrite the latest example like so:

```wwml
(cell @a 100)
(node (@n (view _ ^(+ a ±n)))
  (view (@a ±a @b) ^(+ a 1)))
(cell @b)

(view (@n ±n @n) ^(+ n 1))
```

It works in exactly the same way (incrementing `1` inside the `view` to `2`, `3`, and so on). But note that the pattern variant of `node` lets us refer to the thing we want to work with — the number inside `view`'s template — directly, with the name `n`. This is done by capturing it. The capture name must be the same as the edge name. In other words, `node`'s `@n` and `±n` in its pattern are the same `n`.

## `nodes`

The last thing we're going to cover in this part of the guide is `nodes`. It is simply a variant of `node` that accepts multiple children. Up to this point we've been using `group` inside `node` to define multiple children. We can use `nodes` instead:

```wwml
(nodes @contraption
  (cell @a 100)
  (cell @b)
  (feed @a @b))
  
(reading @contraption)
```

Stepping the circuit produces:

```bash session
$ ./irack --single-step seed.wwml
(nodes @contraption
  (cell @a 100)
  (cell @b)
  (feed @a @b))  
(reading @contraption)
<Press Enter>

(nodes @contraption
  (cell @a)
  (cell @b 100)
  (feed @a @b))  
(reading @contraption
  ((cell @a 100)
   (cell @b)
   (feed @a @b)))
<Press Enter>

(nodes @contraption
  (cell @a)
  (cell @b 100)
  (feed @a @b))  
(reading @contraption
  ((cell @a)
   (cell @b 100)
   (feed @a @b)))
<Press Enter>

$
```

Notice how at `@contraption`, the child nodes form simply a list.
