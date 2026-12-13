---
title: "Writing a compiler in F#, part 4: bytecode and let-bindings"
category: compilers, fsharp
---

*This is the written companion to [part 4 of the video series](#the-video) in which I build a
compiler backend for Fang, a small functional language, in F#.*

After [part 3](/posts/2022-05-09-fang-3-bytecode-basics.html) the bytecode compiler and its
virtual machine could do arithmetic. The next milestone is variables and `let` bindings. That
means new instructions in the instruction set and an environment inside the virtual machine, and
the two are designed together.

<script src="/scripts/fang-vm.js" defer></script>

<!--more-->

<div class="fang-series">
**Writing a compiler in F#**, a companion to the [video series](/posts/2022-09-12-writing-compiler-series.html):

<ol>
<li><a href="/posts/2021-12-28-fang-1-term-reduction.html">Term reduction by substitution</a></li>
<li><a href="/posts/2022-01-10-fang-2-environments-closures.html">Environments, closures, let-bindings</a></li>
<li><a href="/posts/2022-05-09-fang-3-bytecode-basics.html">Bytecode basics</a></li>
<li class="is-here">Bytecode and let-bindings</li>
<li><a href="/posts/2022-09-12-fang-5-bytecode-finale.html">Bytecode finale</a></li>
</ol>
</div>

# An environment made of instructions

The tree interpreter from [part 2](/posts/2022-01-10-fang-2-environments-closures.html) handled
variables and `let` bindings with an environment: a mapping from variable names to values.

A real machine has no concept of an environment. There, environments are built from much more
basic blocks. But we are targeting a *virtual* machine, and we get to design it. So we can
introduce very high-level instructions, such as "load a value from the environment" and "store a
value in the environment", and leave it to whoever implements the VM to handle them in the most
efficient way. Or in the most straightforward way, if the goal is to be done quickly. That is the
approach here.

# Names become numbers

The first new instruction loads a variable's value from the environment. What is its argument?

In the AST a variable is identified by its name, which is a string. Strings are not the best
thing to put into bytecode; an instruction's argument should have a fixed size, like an integer.
So we need an index of all the strings in the program, and instructions that refer to a string by
its number. This index is a **constant pool**:

```fsharp
type ConstNum = int

type ConstPool() =
    let name2num: Dictionary<string, ConstNum> = Dictionary()
    let num2name: Dictionary<ConstNum, string> = Dictionary()

    member this.Add(name: string) : ConstNum =
        if name2num.ContainsKey(name) then
            name2num.[name]
        else
            let nextNum = name2num.Count
            name2num.Add(name, nextNum)
            num2name.Add(nextNum, name)
            nextNum

    member this.FindName(num: ConstNum) : string = num2name.[num]
```

`Add` returns the number of a name. If the name is already in the pool it is not added again,
and its existing number is returned. `FindName` goes the other way.

# The new instructions

```fsharp
[<RequireQualifiedAccess>]
type Instr =
    // ... the instructions from part 3, and:
    | Blackhole
    | EnvLoad of ConstNum
    | EnvSave of ConstNum
    | EnvUpdate of ConstNum
    | EnvRestore of ConstNum
```

<div class="fang-instr-table">

| Instruction | What the VM does |
|---|---|
| `EnvLoad x` | Looks `x` up in the environment and pushes its value onto the stack. |
| `EnvSave x` | Pops a value off the stack and binds `x` to it, opening a new scope. |
| `EnvRestore x` | Closes the scope of `x`: whatever `x` meant before, it means again. |
| `Blackhole` | Pushes a black hole, a placeholder for a value that is not ready yet. |
| `EnvUpdate x` | Pops a value off the stack and rebinds `x` to it within the current scope. |

</div>

# Generating code for variables and bindings

The builder gets a constant pool, and a variable becomes a single instruction:

```fsharp
        | Var name ->
            let nameNum = constPool.Add(name)
            this.EmitInstr(Instr.EnvLoad nameNum)
```

Bindings have two cases, as they did in the tree interpreter.

```fsharp
        | Bind (recursive, var, body, expr) ->
            let varNum = constPool.Add(var)

            if not recursive then
                this.Generate(body)
                this.EmitInstr(Instr.EnvSave varNum)
                this.Generate(expr)
                this.EmitInstr(Instr.EnvRestore varNum)
            else
                this.EmitInstr(Instr.Blackhole)
                this.EmitInstr(Instr.EnvSave varNum)
                this.Generate(body)
                this.EmitInstr(Instr.EnvUpdate varNum)
                this.Generate(expr)
                this.EmitInstr(Instr.EnvRestore varNum)
```

**A non-recursive binding** `let x = body in expr` compiles to four pieces in a row:

1. the code for `body`, which leaves the body's value on the stack;
2. `EnvSave x`, which moves that value from the stack into the environment;
3. the code for `expr`, which runs with `x` bound;
4. `EnvRestore x`, which puts back the previous meaning of `x`, if there was one.

**A recursive binding** needs the name to be in the environment *before* the body is evaluated.
The tree interpreter bound the name to a black hole first, so that a body which uses its own name
too early fails with a clear error. The bytecode does the same thing in the open:

1. `Blackhole` pushes the placeholder, and `EnvSave x` binds `x` to it;
2. the code for `body` runs with `x` bound to the black hole;
3. `EnvUpdate x` replaces the black hole with the real value of the body;
4. the code for `expr` runs, and `EnvRestore x` closes the scope.

Whether the placeholder is misused is for the virtual machine to detect and report.

# The environment in the virtual machine

On the VM side the environment maps constant numbers to values. Each instruction gets a handler
in the run loop:

```fsharp
    type Env = Map<ConstNum, Value>

    type VM(bc: Bytecode) =
        let stack: Stack<Value> = Stack()
        let mutable env: Env = Map.empty
        let envStack: Stack<Env> = Stack()
        let mutable codePointer: int = 0

        // ... inside the run loop:
                | Instr.EnvLoad n ->
                    let value = Map.find n env
                    stack.Push(value)
                | Instr.EnvSave n ->
                    let value = stack.Pop()
                    envStack.Push(env)
                    env <- Map.add n value env
                | Instr.EnvUpdate n ->
                    let value = stack.Pop()
                    env <- Map.add n value env
                | Instr.EnvRestore _ -> env <- envStack.Pop()
                | Instr.Blackhole -> stack.Push(Value.Blackhole)
```

The environment is an immutable map held in a mutable field. Since scopes have to be restored,
there is also a stack of environments. `EnvSave` pushes the current environment onto that stack
before extending it, and `EnvRestore` pops it back. Surely there are more efficient ways, and
this is not what a production implementation would do. It is the simplest thing that works.

Two details are worth pointing out.

`EnvUpdate` only makes full sense when the value of the body is a closure, because a closure
is what needs to see its own name. There are no closures in the VM yet, so for now the
instruction updates the environment and nothing more. It gets its extra handling in
[part 5](/posts/2022-09-12-fang-5-bytecode-finale.html).

`EnvRestore` ignores its argument. Because of the environment stack, the VM does not need to know
which variable is going out of scope. So the bytecode carries information that this VM does not
use. A different VM, with a different representation of environments, might need it. I think
this is a nice demonstration of what separating the two buys: the bytecode describes *what*
should happen, and each virtual machine is free to decide *how*.

# Running it

This unlocks the next example program, bindings with arithmetic inside:

```
let x = 2 + 3 * 4 in let y = 42 in x - y
```

The bytecode interpreter evaluates it to −28, the same value the tree interpreter gives, and a
little faster.

<figure class="fig fang-vm" data-program='{"src":"let x = 2 + 3 * 4 in let y = 42 in x - y","instr":[["IntConst",2],["IntConst",3],["IntConst",4],["IntBinaryOp","Mul"],["IntBinaryOp","Add"],["EnvSave",0],["IntConst",42],["EnvSave",1],["EnvLoad",0],["EnvLoad",1],["IntBinaryOp","Sub"],["EnvRestore",1],["EnvRestore",0]],"offsets":[],"labels":[],"pool":["x","y"]}'>
<div class="fig-body">
<pre class="fang-listing fig-mono">   0  IntConst    2
   1  IntConst    3
   2  IntConst    4
   3  IntBinaryOp Mul
   4  IntBinaryOp Add
   5  EnvSave     x
   6  IntConst    42
   7  EnvSave     y
   8  EnvLoad     x
   9  EnvLoad     y
  10  IntBinaryOp Sub
  11  EnvRestore  y
  12  EnvRestore  x</pre>
</div>
<figcaption>The first five instructions are the program from part 3. Then <code>EnvSave</code> moves the result into the environment as <code>x</code>. Step through to watch the environment grow, and shrink again when the scopes close.</figcaption>
</figure>

The figure shows names where the real bytecode has numbers: `EnvSave x` is really `EnvSave 0`,
and `0` is the number of `x` in the constant pool. When I looked at this in the debugger, the
constant pool was not there to consult. It lives in the bytecode *builder* and is not part of the
bytecode. The VM does not need names to execute anything, but a human reading the instructions
does. So the bytecode type should eventually carry the pool along as debug information.

# Where this leaves us

Operationally we still have a calculator, though a very sophisticated one. But the instruction
set and the virtual machine were extended together, and that co-design is the pattern for
everything that follows. Two things are left: functions, that is abstraction and application,
and conditionals. Both are in [part 5](/posts/2022-09-12-fang-5-bytecode-finale.html).

The source code of Fang is [on GitHub](https://github.com/artempyanykh/Fang); the code generator
and the VM live in `Core/Bytecode.fs`.

# The video

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/cjv4Qrf2rsA" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>
