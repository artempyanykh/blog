---
title: "Writing a compiler in F#, part 3: bytecode basics"
category: compilers, fsharp
---

*This is the written companion to [part 3 of the video series](#the-video) in which I build a
compiler backend for Fang, a small functional language, in F#.*

The first two parts interpreted a program by walking its syntax tree. From here on we *compile*
it: the tree is turned into a flat sequence of instructions, and a small virtual machine executes
them. This part lays the groundwork. By the end, the compiler and the VM can handle arithmetic,
which is not much, but all the moving parts are in place.

<script src="/scripts/fang-vm.js" defer></script>

<!--more-->

<div class="fang-series">
**Writing a compiler in F#**, a companion to the [video series](/posts/2022-09-12-writing-compiler-series.html):

<ol>
<li><a href="/posts/2021-12-28-fang-1-term-reduction.html">Term reduction by substitution</a></li>
<li><a href="/posts/2022-01-10-fang-2-environments-closures.html">Environments, closures, let-bindings</a></li>
<li class="is-here">Bytecode basics</li>
<li><a href="/posts/2022-05-14-fang-4-bytecode-let-bindings.html">Bytecode and let-bindings</a></li>
<li><a href="/posts/2022-09-12-fang-5-bytecode-finale.html">Bytecode finale</a></li>
</ol>
</div>

The video was recorded on 20 February 2022 and published in May. It opens with a few words about
why it took that long.

# Compilation: native and bytecode

Say we have a program in source form, such as `let x = 7 in x + 42`. To compile it is to
transform it into another form, which is usually a sequence of instructions.

When those instructions can be understood and executed by a real computer, we have *native*
compilation and a native executable. Alternatively, the instructions can target an imaginary
machine, a *virtual machine* (VM). That indirection is what lets a program be compiled once and
run everywhere a VM exists, which is the promise that Java, C# and many other languages make.
Compiling to instructions for a virtual machine is called *bytecode* compilation.

Fang's virtual machine is *stack-based*. It has:

- a **stack**, where all intermediate values go, and on which the instructions operate;
- a **code pointer**, which points at the next instruction to execute.

Suppose there is an instruction `IntConst n` that pushes the integer `n` onto the stack, and an
instruction `Add` that has no arguments of its own: it pops two values off the stack, adds them,
and pushes the result back. Then `IntConst 5`, `IntConst 7`, `Add` leaves a stack with a single
`12` on it.

If Fang had only arithmetic, this would not be very interesting. But Fang has lambdas and
closures, and working out how to compile and execute those is where the fun is. That comes in
[part 5](/posts/2022-09-12-fang-5-bytecode-finale.html). Bytecode needs more setup than a
tree-walking interpreter did, so the work is split across three parts.

# Instructions and bytecode

We start with the type of instructions. Its first inhabitant is `Halt`, which makes the virtual
machine stop. Bytecode is a sequence of instructions, so for now it is an array of them:

```fsharp
[<RequireQualifiedAccess>]
type Instr =
    | Halt
    | IntConst of int
    | IntBinaryOp of IntBinaryOp
    | IntUnaryOp of IntUnaryOp

type Bytecode = array<Instr>
```

None of these types is final. They change as more of the compiler gets written.

As a side note, I really like the `RequireQualifiedAccess` attribute. Haskell has qualified
imports, where the *user* of a module decides to refer to its names with a prefix. Here the
control is inverted: the *author* of a type decides that its cases must always be written with
the type's name in front, as in `Instr.Halt`. I find myself using it often.

Arithmetic and comparison are both families of binary operators on integers. They could be kept
apart, but one type for all of them is simpler:

```fsharp
[<RequireQualifiedAccess>]
type IntBinaryOp =
    | Add
    | Sub
    | Mul
    | Div
    | Less
    | Equal
    | Greater

[<RequireQualifiedAccess>]
type IntUnaryOp = | Neg
```

Two small functions, `IntBinaryOp.fromArithmeticFn` and `IntBinaryOp.fromComparisonFn`, translate
the AST's `ArithmeticFn` and `ComparisonFn` into this type.

# Generating bytecode

Code generation is a function from an expression to bytecode. Instructions are produced
gradually while walking the tree, so a helper class collects them. When every node has been
processed, `Build` returns the finished bytecode:

```fsharp
type BytecodeBuilder() =
    let bytecodeBuffer: ResizeArray<Instr> = ResizeArray()

    member this.EmitInstr(instr: Instr) = bytecodeBuffer.Add(instr)

    member this.Generate(expr: Expr) =
        match expr with
        | Lit (BType.Int i) -> this.EmitInstr(Instr.IntConst i)
        | Lit BType.Unit -> this.EmitInstr(Instr.IntConst 0)
        | Builtin (BuiltinFn.Arithmetic (fn, opA, opB)) ->
            this.Generate(opA) // stack: valueA
            this.Generate(opB) // stack: valueA valueB

            let opType = IntBinaryOp.fromArithmeticFn fn
            this.EmitInstr(Instr.IntBinaryOp opType)
        | Builtin (BuiltinFn.Comparison (fn, lhs, rhs)) ->
            this.Generate(lhs) // stack: valueL
            this.Generate(rhs) // stack: valueL valueR

            let opType = IntBinaryOp.fromComparisonFn fn
            this.EmitInstr(Instr.IntBinaryOp opType)
        | Builtin (BuiltinFn.UnaryArithmetic (fn, expr)) ->
            this.Generate(expr)

            match fn with
            | Neg -> this.EmitInstr(Instr.IntUnaryOp IntUnaryOp.Neg)
        | other -> failwith $"Not supported yet: {other}"

    member this.Build() : Bytecode = bytecodeBuffer.ToArray()

let genBytecode (expr: Expr) : Bytecode =
    let bb = BytecodeBuilder()
    bb.Generate(expr)
    bb.Build()
```

The expression type is recursive, and so is `Generate`.

**Literals** are the easiest case: emit one `IntConst`. By this point the language also has a
unit literal. How to represent the unit value is debatable; I emit `IntConst 0`, because why not.
It can be changed later, since we control both sides.

**Binary operations** already show the recursive nature of code generation. To generate code for
`a + b`:

1. Generate the code for `a`. Whatever that code is, when it has run, the value of `a` is on top
   of the stack.
2. Generate the code for `b`. When it has run, the value of `b` is on top and the value of `a` is
   right below it.
3. Emit the instruction for the operation, which pops both and pushes the result.

The generator never needs to know what `a` and `b` are. It relies on one invariant: the code for
any expression leaves exactly one new value on the stack. Comparison works the same way, and a
unary operation has one operand instead of two.

# The virtual machine

Virtual machines are inherently imperative things, so I think it is appropriate to make the VM an
object. It takes the bytecode as a constructor argument and has two methods: `Execute` runs the
bytecode, and `CurrentValue` returns the top of the stack, if there is one.

What goes on the stack? This is not a simple question. Some virtual machines support only boxed
values, some support both boxed and unboxed ones. Working with boxed values only is easier, so
Fang's VM has one `Value` type that wraps everything:

```fsharp
module VM =
    [<RequireQualifiedAccess>]
    type Value =
        | Int of int
        | Blackhole

    module Value =
        let asInt v =
            match v with
            | Value.Int i -> i
            | other -> failwith $"Expected int value: {other}"
```

`asInt` is the same kind of helper the tree interpreter had: it fails when a value is not of the
type we need. `Blackhole` is there for the same reason as in
[part 2](/posts/2022-01-10-fang-2-environments-closures.html), and will be needed later for
recursive bindings.

The heart of the VM is its run loop. While there are instructions left, take the one under the
code pointer, advance the pointer, and do what the instruction says:

```fsharp
    type VM(bc: Bytecode) =
        let stack: Stack<Value> = Stack()
        let mutable codePointer: int = 0

        member this.Execute() =
            let mutable shouldHalt = false

            while (codePointer < bc.Length && not shouldHalt) do
                let instr = bc.[codePointer]
                codePointer <- codePointer + 1

                match instr with
                | Instr.Halt -> shouldHalt <- true
                | Instr.IntConst i -> stack.Push(Value.Int i)
                | Instr.IntBinaryOp op ->
                    let arg2 = stack.Pop() |> Value.asInt
                    let arg1 = stack.Pop() |> Value.asInt

                    let result =
                        match op with
                        | IntBinaryOp.Add -> arg1 + arg2
                        | IntBinaryOp.Sub -> arg1 - arg2
                        | IntBinaryOp.Mul -> arg1 * arg2
                        | IntBinaryOp.Div -> arg1 / arg2
                        | IntBinaryOp.Less -> if arg1 < arg2 then 1 else 0
                        | IntBinaryOp.Equal -> if arg1 = arg2 then 1 else 0
                        | IntBinaryOp.Greater -> if arg1 > arg2 then 1 else 0

                    stack.Push(Value.Int result)
                | Instr.IntUnaryOp IntUnaryOp.Neg ->
                    let arg = stack.Pop() |> Value.asInt
                    stack.Push(Value.Int(-arg))

        member this.CurrentValue() : Option<Value> =
            if stack.Count = 0 then
                None
            else
                Some(stack.Peek())
```

For `Halt` there were two options: move the code pointer past the end so that the loop exits on
its own, or set a flag. I went with the flag.

Note the order in the binary operation. The generator emitted the code for the first operand
first, so the *second* operand is on top of the stack and is popped first. For addition the order
does not matter, but for subtraction and for comparison it does.

Putting the two halves together gives an `eval` for the bytecode back end:

```fsharp
let eval (expr: Expr) : VM.Value =
    let bc = genBytecode expr
    let vm = VM.VM(bc)
    vm.Execute()
    vm.CurrentValue() |> Option.get
```

Getting a value out of an option with `Option.get` is frowned upon. These are toy examples, so
let's go wild.

# Running it

The first example program is plain arithmetic, `2 + 3 * 4`. The tree interpreter and the
bytecode interpreter both produce 14.

In the video I put a breakpoint in the VM and stepped through the bytecode in the debugger to get
a better feel for it. Here you can do the same in the page. The compiler generates five
instructions: three constants, a multiplication that applies to `3` and `4`, and an addition that
applies to `2` and the product.

<figure class="fig fang-vm" data-program='{"src":"2 + 3 * 4","instr":[["IntConst",2],["IntConst",3],["IntConst",4],["IntBinaryOp","Mul"],["IntBinaryOp","Add"]],"offsets":[],"labels":[],"pool":[]}'>
<div class="fig-body">
<pre class="fang-listing fig-mono">   0  IntConst    2
   1  IntConst    3
   2  IntConst    4
   3  IntBinaryOp Mul
   4  IntBinaryOp Add</pre>
</div>
<figcaption>The bytecode for <code>2 + 3 * 4</code>. Press Step to execute one instruction at a time. The multiplication comes before the addition because it is deeper in the syntax tree.</figcaption>
</figure>

Notice that the instructions are in *postfix* order: operands first, operation last. Operator
precedence, which was resolved when the tree was built, has turned into nothing more than the
order of instructions.

# Where this leaves us

We have the basic structure of a bytecode generator and a virtual machine. It is quite a bit more
involved than the tree-walking interpreter, and so far it can only do what a calculator does. The
extra performance is what makes the effort worth it.

Next, in [part 4](/posts/2022-05-14-fang-4-bytecode-let-bindings.html), we add variables and the
environment. After that come function abstraction and application.

The source code of Fang is [on GitHub](https://github.com/artempyanykh/Fang); the code generator
and the VM live in `Core/Bytecode.fs`.

# The video

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/ZID0IJiOJdE" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>
