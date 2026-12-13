---
title: "Writing a compiler in F#, part 5: bytecode finale"
category: compilers, fsharp
---

*This is the written companion to [part 5 of the video series](#the-video) in which I build a
compiler backend for Fang, a small functional language, in F#.*

After [part 4](/posts/2022-05-14-fang-4-bytecode-let-bindings.html) the bytecode compiler could
handle integers, arithmetic, comparison, variables and `let` bindings. That makes a very
sophisticated calculator with very low utility, since it has no functions. This final part adds
lambda abstraction, closures, function application and conditionals: the most interesting and
the most complicated part of the bytecode compiler. A good third of the video is spent debugging,
and the bugs are worth keeping, so they are here too.

<script src="/scripts/fang-vm.js" defer></script>

<!--more-->

<div class="fang-series">
**Writing a compiler in F#**, a companion to the [video series](/posts/2022-09-12-writing-compiler-series.html):

<ol>
<li><a href="/posts/2021-12-28-fang-1-term-reduction.html">Term reduction by substitution</a></li>
<li><a href="/posts/2022-01-10-fang-2-environments-closures.html">Environments, closures, let-bindings</a></li>
<li><a href="/posts/2022-05-09-fang-3-bytecode-basics.html">Bytecode basics</a></li>
<li><a href="/posts/2022-05-14-fang-4-bytecode-let-bindings.html">Bytecode and let-bindings</a></li>
<li class="is-here">Bytecode finale</li>
</ol>
</div>

A few months passed between this part and the previous one. One reason is that I got carried
away with [Marksman](https://github.com/artempyanykh/marksman), an LSP server for Markdown, which
is also written in F#.

# How to compile a lambda

Before writing any code, let's think about how a lambda should be compiled and then executed.
Take this program:

```
let a = 7 in
let x = 5 in
let f = (\x. x + a) in
42 + (f x)
```

The code for the first two lines is familiar: `IntConst`, then `EnvSave`. Then comes the lambda.
Its body is code too, and bytecode has to be generated for it. But where does that bytecode go?
Three observations shape the design.

**1. We need several chunks of instructions.** The body's code cannot go in line with the rest,
because it must not run when the lambda is *defined*. It runs much later, when the lambda is
*called*. So a single tape of instructions is not enough. When the generator meets a lambda, it
starts a new chunk, generates the body there, and gives the chunk a label. At the end all chunks
can be concatenated into one tape, with the labels patched to point at the right positions, and
the VM jumps wherever it needs to.

**2. Compiling a lambda must still produce a value on the stack.** Semantically, the lambda is a
value: it is what gets bound to `f`. So while the body goes into a separate chunk, the *current*
chunk gets an instruction that creates that value, a sort of function pointer.

**3. The value must reference the environment where the lambda was defined.** To *generate* code
for the body `x + a` we need nothing from the environment. To *execute* it we need to know what
`a` is, and that is known where the lambda is defined, not where it is called.

Put together, the instruction for a lambda is "make a closure". It takes the lambda's bound
variable and the label of the chunk that holds the body. When the VM executes it, it creates a
closure value out of those two and the current environment.

# Chunks

`Generate` gets one more parameter: the chunk to generate into. The top-level function allocates
an entry chunk and starts there:

```fsharp
let genBytecode (expr: Expr) : Bytecode =
    let bb = BytecodeBuilder()
    let entryChunk, _ = bb.AllocNamedChunk("entry")
    bb.Generate(entryChunk, expr)
    bb.EmitInstr(entryChunk, Instr.Halt)
    bb.Build()
```

(The `Halt` at the end was not there at first. It is the subject of [bug 2](#bug-2-know-thy-halt).)

The builder now holds a list of chunks where it used to hold one buffer, and a mapping from
labels to places in those chunks:

```fsharp
type ChunkNum = int
type ChunkPointer = { chunk: ChunkNum; offset: int }

type BytecodeBuilder() =
    let constPool = ConstPoolBuilder()

    let labelManager = LabelManager()
    let labelMapping: Dictionary<LabelNum, ChunkPointer> = Dictionary()

    let bytecodeChunks: ResizeArray<ResizeArray<Instr>> = ResizeArray()

    member this.EmitInstr(chunk: ChunkNum, instr: Instr) =
        bytecodeChunks.[chunk].Add(instr)

    member this.AllocNamedChunk(name: string) : ChunkNum * LabelNum =
        let labelNum = labelManager.Add(name)
        let chunkNum = bytecodeChunks.Count
        labelMapping.Add(labelNum, { chunk = chunkNum; offset = 0 })
        bytecodeChunks.Add(ResizeArray())
        chunkNum, labelNum
```

Labels are numbers in the bytecode, for the same reason that variable names are. The
`LabelManager` hands them out. Every lambda asks for a chunk called `L`, so the manager makes
names unique by appending a number when a name is already taken:

```fsharp
type LabelNum = int

type LabelManager() =
    let name2num: Dictionary<string, LabelNum> = Dictionary()

    member this.Add(label: string) : LabelNum =
        let nextNum = name2num.Count

        let uniqueName =
            if name2num.ContainsKey(label) then
                $"{label}{nextNum}"
            else
                label

        name2num.Add(uniqueName, nextNum)
        nextNum
```

# Code generation for functions

Three new instructions:

```fsharp
    | MakeClosure of var: ConstNum * code: LabelNum
    | Apply
    | Return
```

**Abstraction.** Allocate a chunk, generate the body into it, and finish the chunk with `Return`,
because whoever jumps to this code will need to get back to where they were. Then emit
`MakeClosure` into the *current* chunk:

```fsharp
        | Abs (var, body) ->
            let bodyChunk, bodyLabel = this.AllocNamedChunk("L")
            this.Generate(bodyChunk, body)
            this.EmitInstr(bodyChunk, Instr.Return)

            let varNum = constPool.Add(var)
            this.EmitInstr(chunk, Instr.MakeClosure(varNum, bodyLabel))
```

**Application** is easier. Generate the argument, generate the function, emit `Apply`:

```fsharp
        | App (expr, arg) ->
            this.Generate(chunk, arg) // stack: argValue
            this.Generate(chunk, expr) // stack: argValue closureValue
            this.EmitInstr(chunk, Instr.Apply) // stack: applicationValue
```

`Apply` has no arguments of its own. It finds the closure on top of the stack and the argument
right below it.

# Stitching the chunks together

Now the hard part of the generator. The builder has a list of chunks, and the VM wants a flat
array of instructions. `Build` has to do two things: concatenate the chunks, and resolve every
label to a position in the final array.

```fsharp
    member this.Build() =
        let flatBytecode: ResizeArray<Instr> = ResizeArray()
        let chunkOffsets: ResizeArray<int> = ResizeArray()

        let mutable currentOffset = 0

        for chunk in bytecodeChunks do
            chunkOffsets.Add(currentOffset)
            flatBytecode.AddRange(chunk)
            currentOffset <- currentOffset + chunk.Count

        let labelOffsets = Array.zeroCreate labelMapping.Count
        let labelNames = Array.zeroCreate labelMapping.Count

        for labelName, labelNum in labelManager.Labels do
            let mapping = labelMapping.[labelNum]

            let chunkOffset =
                chunkOffsets.[mapping.chunk] + mapping.offset

            labelNames.[labelNum] <- constPool.Add(labelName)
            labelOffsets.[labelNum] <- chunkOffset

        let instr = Array.ofSeq flatBytecode
        let constPool = constPool.Build()

        let labels =
            { names = labelNames
              offsets = labelOffsets }

        { instr = instr
          labels = labels
          constPool = constPool }
```

The chunks are concatenated in the order they were created, with no reordering. It would be
interesting to see whether placing chunks that are used together close to each other makes
anything faster, but that is not needed to get things working.

The `Bytecode` type is no longer a bare array. It is a record with the instructions and the
table of label offsets. In the repository it also carries the constant pool and the label names,
which is the debug information that was missing in part 4.

<figure class="fig" id="fang-chunks">
<div class="fig-body">
<div class="fang-chunks fig-mono">
<div class="col">
<div class="cap">Chunks in the builder</div>
<div class="chunk"><div class="name">entry</div><pre>MakeClosure x, L
EnvSave     plus42
IntConst    3
EnvLoad     plus42
Apply
EnvRestore  plus42
Halt</pre></div>
<div class="chunk is-hl"><div class="name">L</div><pre>EnvLoad     x
IntConst    42
IntBinaryOp Add
Return</pre></div>
</div>
<div class="arrow">Build →</div>
<div class="col">
<div class="cap">Flat bytecode</div>
<div class="chunk"><pre> 0  MakeClosure x, L
 1  EnvSave     plus42
 2  IntConst    3
 3  EnvLoad     plus42
 4  Apply
 5  EnvRestore  plus42
 6  Halt
<b> 7  EnvLoad     x
 8  IntConst    42
 9  IntBinaryOp Add
10  Return</b></pre></div>
<div class="cap">Label offsets</div>
<div class="chunk"><pre>entry ↦ 0
<b>L     ↦ 7</b></pre></div>
</div>
</div>
</div>
<figcaption>The program <code>let plus42 x = x + 42 in plus42 3</code>. The lambda's body is generated into its own chunk. <code>Build</code> appends it after the entry chunk and records that label <code>L</code> now means position 7.</figcaption>
</figure>

# Closures in the virtual machine

The VM gets a new kind of value. A closure has an environment, the number of its variable, and a
code pointer in the form of a label:

```fsharp
    type Value =
        | Int of intVal: int
        | Closure of closureVal: Closure
        | Blackhole

    and Env = Map<ConstNum, Value>

    and Closure =
        { mutable env: Env
          var: ConstNum
          codePointer: LabelNum }
```

`MakeClosure` is straightforward: build the value from the instruction's two arguments and the
current environment, and push it.

```fsharp
                | Instr.MakeClosure (var, code) ->
                    let closure =
                        Value.Closure
                            { env = env
                              var = var
                              codePointer = code }

                    valueStack.Push(closure)
```

`Apply` pops the closure and then the argument. It builds the environment for the call, puts the
current environment aside on the environment stack, and jumps to the closure's code. But the VM
also has to find its way back, so the current code pointer is saved as well, on a third stack:

```fsharp
                | Instr.Apply ->
                    let closure = valueStack.Pop() |> Value.asClosure
                    let arg = valueStack.Pop()

                    let closureEnv = Map.add closure.var arg closure.env
                    envStack.Push(env)
                    env <- closureEnv

                    returnStack.Push(codePointer)
                    codePointer <- labelOffsets.[closure.codePointer]
                | Instr.Return ->
                    env <- envStack.Pop()
                    codePointer <- returnStack.Pop()
```

`Return` undoes both: it restores the environment and the code pointer. The function's result
needs no handling at all. It is on top of the value stack, which is where the caller expects it.

That makes three stacks, which is too many. It keeps the implementation simple, so I went with
it.

# Debugging

At this point two example programs should have worked: `plus42`, a function of one argument, and
`plusN`, a function that returns a function. I ran them, and *every* example failed, including the
ones that had worked before.

## Bug 1: the assignment fiasco

The debugger showed that the bytecode coming out of `Build` was wrong before the VM even
started. The cause was one character. In `Build` I had written `=` where I meant `<-`. In F#,
`<-` assigns to a mutable variable, and `=` compares. So the line compared two things and threw
the result away, when it should have replaced one with the other. It is fascinating how small
things like this can trip you up.

## Bug 2: know thy halt

With that fixed, there was progress: `plus42` now failed *inside the VM*. Stepping through it
showed everything going well for a long time. The closure is created and saved, the argument is
pushed, the call happens, `3 + 42` is computed, `Return` brings us back, the binding's scope is
closed… and then the VM carries on.

Try it. This is the bytecode as it was then:

<figure class="fig fang-vm" data-program='{"src":"let plus42 x = x + 42 in plus42 3","instr":[["MakeClosure",1,1],["EnvSave",0],["IntConst",3],["EnvLoad",0],["Apply"],["EnvRestore",0],["EnvLoad",1],["IntConst",42],["IntBinaryOp","Add"],["Return"]],"offsets":[0,6],"labels":["entry","L"],"pool":["plus42","x","entry","L"]}'>
<div class="fig-body">
<pre class="fang-listing fig-mono">entry:
   0  MakeClosure x, L
   1  EnvSave     plus42
   2  IntConst    3
   3  EnvLoad     plus42
   4  Apply
   5  EnvRestore  plus42
L:
   6  EnvLoad     x
   7  IntConst    42
   8  IntBinaryOp Add
   9  Return</pre>
</div>
<figcaption>The buggy version. The program is finished after instruction 5, with the answer 45 on the stack. Nothing tells the VM to stop, so it walks past the end of the entry chunk into the body of the lambda.</figcaption>
</figure>

When all the code was one tape, the end of the program was the end of the tape. With chunks, the
entry chunk is followed by the bodies of lambdas. This is where the `Halt` instruction, defined
at the very beginning of part 3 and not used since, finally earns its place: `genBytecode` emits
it at the end of the entry chunk.

<figure class="fig fang-vm" data-program='{"src":"let plus42 x = x + 42 in plus42 3","instr":[["MakeClosure",1,1],["EnvSave",0],["IntConst",3],["EnvLoad",0],["Apply"],["EnvRestore",0],["Halt"],["EnvLoad",1],["IntConst",42],["IntBinaryOp","Add"],["Return"]],"offsets":[0,7],"labels":["entry","L"],"pool":["plus42","x","entry","L"]}'>
<div class="fig-body">
<pre class="fang-listing fig-mono">entry:
   0  MakeClosure x, L
   1  EnvSave     plus42
   2  IntConst    3
   3  EnvLoad     plus42
   4  Apply
   5  EnvRestore  plus42
   6  Halt
L:
   7  EnvLoad     x
   8  IntConst    42
   9  IntBinaryOp Add
  10  Return</pre>
</div>
<figcaption>The fixed version. <code>Halt</code> ends the entry chunk, and the VM stops with 45 on top of the stack.</figcaption>
</figure>

## Bug 3: which environment?

`plus42` now worked, and `plusN` still failed, with an error about a name that is not bound. The
difference between the two programs is that `plusN` has a lambda inside a lambda:

```
let plusN N x = x + N in plusN 3 5
```

Stepping through the VM showed that the environment built for a call contained the wrong things.
I had written `Apply` so that it extended the *current* environment with the argument. But the
whole point of a closure is observation 3 above: the body must run in the environment where the
lambda was *defined*. The inner lambda `\x. x + N` is defined while `N` is bound to `3`, and it
is called later, when that binding is gone.

Here is the buggy VM running `plusN`. Watch the environment at the second `Apply`:

<figure class="fig fang-vm" data-apply-env="current" data-program='{"src":"let plusN N x = x + N in plusN 3 5","instr":[["MakeClosure",2,1],["EnvSave",0],["IntConst",5],["IntConst",3],["EnvLoad",0],["Apply"],["Apply"],["EnvRestore",0],["Halt"],["MakeClosure",1,2],["Return"],["EnvLoad",1],["EnvLoad",2],["IntBinaryOp","Add"],["Return"]],"offsets":[0,9,11],"labels":["entry","L","L2"],"pool":["plusN","x","N","entry","L","L2"]}'>
<div class="fig-body">
<pre class="fang-listing fig-mono">entry:
   0  MakeClosure N, L
   1  EnvSave     plusN
   2  IntConst    5
   3  IntConst    3
   4  EnvLoad     plusN
   5  Apply
   6  Apply
   7  EnvRestore  plusN
   8  Halt
L:
   9  MakeClosure x, L2
  10  Return
L2:
  11  EnvLoad     x
  12  EnvLoad     N
  13  IntBinaryOp Add
  14  Return</pre>
</div>
<figcaption>The buggy version of <code>Apply</code>. The inner closure is created with <code>N ↦ 3</code> in its captured environment, but the call ignores the captured environment, and the lookup of <code>N</code> fails.</figcaption>
</figure>

The fix is one word: extend `closure.env`, not `env`. With it, both examples work:

<figure class="fig fang-vm" data-program='{"src":"let plusN N x = x + N in plusN 3 5","instr":[["MakeClosure",2,1],["EnvSave",0],["IntConst",5],["IntConst",3],["EnvLoad",0],["Apply"],["Apply"],["EnvRestore",0],["Halt"],["MakeClosure",1,2],["Return"],["EnvLoad",1],["EnvLoad",2],["IntBinaryOp","Add"],["Return"]],"offsets":[0,9,11],"labels":["entry","L","L2"],"pool":["plusN","x","N","entry","L","L2"]}'>
<div class="fig-body">
<pre class="fang-listing fig-mono">entry:
   0  MakeClosure N, L
   1  EnvSave     plusN
   2  IntConst    5
   3  IntConst    3
   4  EnvLoad     plusN
   5  Apply
   6  Apply
   7  EnvRestore  plusN
   8  Halt
L:
   9  MakeClosure x, L2
  10  Return
L2:
  11  EnvLoad     x
  12  EnvLoad     N
  13  IntBinaryOp Add
  14  Return</pre>
</div>
<figcaption>The fixed version. The second call runs in the closure&#39;s own environment, where <code>N</code> is 3, and the result is 8.</figcaption>
</figure>

# Recursive bindings, properly

In part 4 the `EnvUpdate` instruction, which finishes a recursive binding, only updated the
environment, because there were no closures yet. Now there are, and it needs the same trick
that the tree interpreter used in
[part 2](/posts/2022-01-10-fang-2-environments-closures.html). If the value is a closure, its
captured environment is replaced by the new environment, the one in which the name is bound to
the closure itself:

```fsharp
                | Instr.EnvUpdate n ->
                    let value = valueStack.Pop()
                    env <- Map.add n value env

                    match value with
                    | Value.Closure c -> c.env <- env
                    | _ -> ()
```

This is why the closure's `env` field is mutable.

# Conditionals

The last piece is `if`. The predicate comes first: we need its value before deciding which branch
to take, so its code is generated into the current chunk. For the branches I chose this shape:

```
        code for the predicate
        JumpTrue TB
        code for the false branch
        Jump CONT
TB:     code for the true branch
CONT:   Nop
```

If the predicate is true, `JumpTrue` jumps over the false branch to the true branch. If it is
false, execution falls through into the false branch, and the unconditional `Jump` at its end
skips the true branch. Either way exactly one branch runs, and both paths meet at `CONT`.

That takes three new instructions:

```fsharp
    | Jump of LabelNum
    | JumpTrue of LabelNum
    | Nop
```

`Nop` does nothing. It exists so that the label `CONT` has an instruction to be bound to.

There is one complication. Until now a label always pointed at the beginning of a chunk. These
labels point into the middle of one, and where exactly is only known once the code before them
has been generated. So a label is first created unbound, and is bound later to a chunk *and an
offset within it*, which is what the `ChunkPointer` type above is for:

```fsharp
        | Cond (pred, trueBranch, falseBranch) ->
            this.Generate(chunk, pred)
            let tbLabel = labelManager.Add("TB")
            let contLabel = labelManager.Add("CONT")
            this.EmitInstr(chunk, Instr.JumpTrue tbLabel)

            this.Generate(chunk, falseBranch)
            this.EmitInstr(chunk, Instr.Jump contLabel)

            this.BindLabel(
                tbLabel,
                { chunk = chunk
                  offset = bytecodeChunks.[chunk].Count }
            )

            this.Generate(chunk, trueBranch)

            this.BindLabel(
                contLabel,
                { chunk = chunk
                  offset = bytecodeChunks.[chunk].Count }
            )

            this.EmitInstr(chunk, Instr.Nop)
```

In the VM, a jump is an assignment to the code pointer:

```fsharp
                | Instr.JumpTrue label ->
                    let predValue = valueStack.Pop() |> Value.asInt

                    if predValue <> 0 then
                        codePointer <- labelOffsets.[label]
                | Instr.Jump label -> codePointer <- labelOffsets.[label]
                | Instr.Nop -> ()
```

<figure class="fig fang-vm" data-program='{"src":"if 1 &lt; 2 then 10 else 20","instr":[["IntConst",1],["IntConst",2],["IntBinaryOp","Less"],["JumpTrue",1],["IntConst",20],["Jump",2],["IntConst",10],["Nop"],["Halt"]],"offsets":[0,6,7],"labels":["entry","TB","CONT"],"pool":["entry","TB","CONT"]}'>
<div class="fig-body">
<pre class="fang-listing fig-mono">entry:
   0  IntConst    1
   1  IntConst    2
   2  IntBinaryOp Less
   3  JumpTrue    TB
   4  IntConst    20
   5  Jump        CONT
TB:
   6  IntConst    10
CONT:
   7  Nop
   8  Halt</pre>
</div>
<figcaption>A conditional on its own: <code>if 1 &lt; 2 then 10 else 20</code>. The predicate is true, so the VM jumps over the false branch.</figcaption>
</figure>

## Bug 4: jump, jump, jump

With conditionals in, the Fibonacci program should have worked. It hung. I suspected
`EnvUpdate`, but the bytecode for the body of `fib` looked odd, and walking through the
generator once more found it: I had created the two labels and never emitted the `JumpTrue`
instruction. Without it the false branch always runs, and for `fib` the false branch is the
recursive one, so the recursion never stops.

# All together

With that fixed, everything works: the simple examples, multiple applications of lambdas, and
Fibonacci. In the video the bytecode interpreter is also quite a bit faster than the tree
interpreter, which, given how much more effort it took, is kind of expected. (It is not the whole
story; see [the numbers](#numbers) below.) The one rough edge is the bad recursive
binding `let rec x = 1 + x in x`: it fails, as it should, but the error message is not as good as
the tree interpreter's.

Here is the whole machine at work on a recursive function. This program uses every instruction
introduced in parts 3 to 5 except unary negation.

<figure class="fig fang-vm" data-program='{"src":"let rec fib n = if n &lt; 2 then 1 else fib (n - 1) + fib (n - 2) in fib 3","instr":[["Blackhole"],["EnvSave",0],["MakeClosure",1,1],["EnvUpdate",0],["IntConst",3],["EnvLoad",0],["Apply"],["EnvRestore",0],["Halt"],["EnvLoad",1],["IntConst",2],["IntBinaryOp","Less"],["JumpTrue",2],["EnvLoad",1],["IntConst",1],["IntBinaryOp","Sub"],["EnvLoad",0],["Apply"],["EnvLoad",1],["IntConst",2],["IntBinaryOp","Sub"],["EnvLoad",0],["Apply"],["IntBinaryOp","Add"],["Jump",3],["IntConst",1],["Nop"],["Return"]],"offsets":[0,9,25,26],"labels":["entry","L","TB","CONT"],"pool":["fib","n","entry","L","TB","CONT"]}'>
<div class="fig-body">
<pre class="fang-listing fig-mono">entry:
   0  Blackhole
   1  EnvSave     fib
   2  MakeClosure n, L
   3  EnvUpdate   fib
   4  IntConst    3
   5  EnvLoad     fib
   6  Apply
   7  EnvRestore  fib
   8  Halt
L:
   9  EnvLoad     n
  10  IntConst    2
  11  IntBinaryOp Less
  12  JumpTrue    TB
  13  EnvLoad     n
  14  IntConst    1
  15  IntBinaryOp Sub
  16  EnvLoad     fib
  17  Apply
  18  EnvLoad     n
  19  IntConst    2
  20  IntBinaryOp Sub
  21  EnvLoad     fib
  22  Apply
  23  IntBinaryOp Add
  24  Jump        CONT
TB:
  25  IntConst    1
CONT:
  26  Nop
  27  Return</pre>
</div>
<figcaption><code>fib 3</code> from start to finish. Press Run and watch the return stack grow and shrink with the recursion. Label <code>L</code> is the body of <code>fib</code>; <code>TB</code> and <code>CONT</code> belong to its conditional.</figcaption>
</figure>

# Numbers

Part 2 ended with timings, so here is the same benchmark for the whole series: `fib 30`, run on
all three back ends. These are fresh measurements and not the ones from the videos. I took them
on an Apple M1 Pro with the .NET 9 SDK, as the median of five runs after one warm-up run, so they
are not comparable with the numbers in part 2, which came from a different machine.

<figure class="fig" id="fang-times-5">
<div class="fig-body">
<div class="fang-bars">
<div class="row"><span class="name">Substitution <small>part 1, fixed-point, release</small></span><span class="bar"><i style="width:82%"></i><em>3.27 s</em></span></div>
<div class="row"><span class="name">Tree interpreter <small>part 2, debug build</small></span><span class="bar"><i style="width:36.1%"></i><em>1.44 s</em></span></div>
<div class="row"><span class="name">Tree interpreter <small>part 2, release build</small></span><span class="bar"><i style="width:12.8%"></i><em>0.51 s</em></span></div>
<div class="row is-hl"><span class="name">Bytecode VM <small>part 5, debug build</small></span><span class="bar"><i style="width:19.8%"></i><em>0.79 s</em></span></div>
<div class="row is-hl"><span class="name">Bytecode VM <small>part 5, release build</small></span><span class="bar"><i style="width:18.8%"></i><em>0.75 s</em></span></div>
<div class="row"><span class="name">Python 3 <small>for reference</small></span><span class="bar"><i style="width:1.8%"></i><em>0.07 s</em></span></div>
</div>
</div>
<figcaption>Time to compute <code>fib 30</code>; shorter is better. The tree interpreter and the VM run the <code>let rec</code> definition. The substitution interpreter has no <code>let</code>, so it runs the fixed-point version.</figcaption>
</figure>

In a debug build, which is what I was running in the video, the bytecode VM is almost twice as
fast as the tree interpreter: 0.79 seconds against 1.44. That matches what I saw on screen.

In a release build the picture flips. The tree interpreter becomes almost three times faster, and
the VM barely changes, so the tree interpreter wins: 0.51 seconds against 0.75. The time to
generate the bytecode does not matter here; it is too small to measure next to the run itself.

So the VM, as written, does not yet earn its extra complexity. The reason is the one given in the
closing remarks below: every function call copies an immutable map, pushes onto three stacks and
looks names up by number in that map, and none of that gets cheaper when the compiler optimises
the run loop around it. A VM is faster than a tree walker when its instructions are cheap, and
these are not cheap yet. Python, which is also a bytecode VM, shows how much room there is.

# What's next

We now have a fully functional bytecode compiler for a small, OCaml-like functional language.
Two closing remarks.

First, everything in Fang happens in memory. A logical next step is to serialise the bytecode
and dump it into a file, and then perhaps to implement the virtual machine in another language,
such as Rust. That would be an interesting exercise, and it would achieve a true separation
between compiling code and executing it.

Second, the bytecode is far from optimal. Function application is *the* operation in a
functional language, and right now it is heavy, because it involves a lot of manipulation of
maps. With some time and energy it could be optimised. In the real world there would also be
another layer between the AST and the code generator, an intermediate representation, where
most transformations and optimisations happen. None of that changes the fundamentals covered in
this series.

The source code of Fang is [on GitHub](https://github.com/artempyanykh/Fang); the code generator
and the VM live in `Core/Bytecode.fs`.

# The video

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/5mvQOScXDl0" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>

<style>
.fang-chunks { display: grid; grid-template-columns: minmax(0, 1fr) auto minmax(0, 1fr); gap: 1.6rem; align-items: center; }
.fang-chunks .col { display: grid; gap: 0.8rem; }
.fang-chunks .cap { font-family: "Source Sans Pro", sans-serif; font-size: 1.2rem; font-weight: 600; letter-spacing: 0.08em; text-transform: uppercase; }
.fang-chunks .chunk { border: 0.1rem solid var(--ink); background: #fff; }
.fang-chunks .chunk.is-hl { border-color: var(--hl); }
.fang-chunks .chunk .name { padding: 0.2rem 0.8rem; background: var(--ink); color: #fff; }
.fang-chunks .chunk.is-hl .name { background: var(--hl); }
.fig .fang-chunks pre { margin: 0; padding: 0.6rem 0.8rem; background: none; border: 0; font: inherit; line-height: 1.45; overflow-x: auto; }
.fig .fang-chunks pre b { color: var(--hl); font-weight: 600; }
.fang-chunks .arrow { color: var(--muted); font-family: "Source Sans Pro", sans-serif; white-space: nowrap; }
@media (max-width: 640px) {
  .fang-chunks { grid-template-columns: minmax(0, 1fr); }
}
</style>
