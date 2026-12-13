---
title: System calls at the assembly level
category: linux, asm
---

*This is the written version of [a video](#the-video) about system calls on Linux.*

A user application cannot do anything other than burn CPU cycles without asking the kernel for
help. Opening a file, establishing a network connection, writing to the terminal, spawning a
process: all of it has to go through the kernel, and the way to ask is a *system call*, or syscall
for short. In this post we look at what syscalls are, why they exist, and what the slow and the
fast ways of making one look like in assembly. Along the way we browse the Linux kernel source to
answer the questions that come up.

<script src="/scripts/syscall.js" defer></script>

<!--more-->

# Why system calls exist

It all starts in the hardware. A long time ago CPUs had one mode of operation, called *real
mode*, in which a program could do pretty much anything. It was a simple model with many
drawbacks, so after a while we got *protected mode*. In protected mode, different programs have
different access to resources, depending on their *privilege level*.

Modern x86 CPUs have four privilege levels, also called rings.

<figure class="fig" id="rings-fig">
<div class="fig-body">
<div class="rings">
<svg viewBox="0 0 300 300" role="img" aria-label="Four nested rings. Ring 0 in the centre is the kernel, rings 1 and 2 are for drivers, ring 3 on the outside is user space.">
<circle cx="150" cy="150" r="145" fill="#f3f1ec" stroke="#1a1a1a"/>
<circle cx="150" cy="150" r="108" fill="#fff" stroke="#999" stroke-dasharray="4 4"/>
<circle cx="150" cy="150" r="76" fill="#fff" stroke="#999" stroke-dasharray="4 4"/>
<circle cx="150" cy="150" r="44" fill="#0b8a73" stroke="#0b8a73"/>
<text x="150" y="155" text-anchor="middle" font-size="15" style="fill:#fff;font-weight:700">Ring 0</text>
<text x="150" y="92" text-anchor="middle" font-size="13" style="fill:#6b6b6b">Ring 1</text>
<text x="150" y="60" text-anchor="middle" font-size="13" style="fill:#6b6b6b">Ring 2</text>
<text x="150" y="27" text-anchor="middle" font-size="15" style="font-weight:700">Ring 3</text>
</svg>
<dl>
<dt class="is-kernel">Ring 0: the kernel</dt>
<dd>Has access to all hardware resources and can execute any instruction.</dd>
<dt class="is-mid">Rings 1 and 2</dt>
<dd>Privilege levels meant for drivers.</dd>
<dt>Ring 3: user space</dt>
<dd>Where regular applications live. No direct access to files, the network, or other processes.</dd>
</dl>
</div>
</div>
<figcaption>The privilege levels of an x86 processor. The closer to the centre, the more a program is allowed to do.</figcaption>
</figure>

Applications in ring 3 cannot do much, and that is a good thing. Imagine that any application on
your computer could talk to the network device directly and sniff the traffic, or read the memory
of other applications. That would be a security disaster.

But we do want our programs to do something meaningful. So an application in ring 3 needs a way
to ask the kernel for help, since the kernel can do pretty much anything. And there is a second
problem: an application cannot simply switch itself to ring 0 when it feels like it, because that
would defeat the whole idea of privilege levels.

What we need is a mechanism to call kernel functionality from user space, and it has to be
secure. That mechanism is the system call. One thing to understand about it from the start: it
does not happen in software alone or in hardware alone. It is a collaboration between the two.

# A program that does nothing

Let's start with something simple, and nothing is simpler than a program that does nothing. More
specifically: a program that starts and then exits with a given exit code.

To really see what is going on we want to be as close to the metal as possible, so the program is
written in assembly, in a file called `empty.S`. The skeleton is a text section and an entry
point, the `_start` label, which has to be exported so that the tooling can find it:

```gas
    .global _start

    .text

_start:
```

Two commands turn this into an executable. The assembler, `as`, produces an object file, and the
linker, `ld`, turns the object file into a static binary. For now both are told to produce 32-bit
output; the reason will become clear shortly.

```bash
as --32 empty.S -o empty.o
ld -m elf_i386 -static empty.o -o empty
./empty
```

Running the result fails with an "exec format error". There is not a single instruction in it.
Let's add one, `ret`, and try again. Now we get a segmentation fault. That is progress: we have
clearly built a proper executable, and something is running. But `ret` takes whatever is on top
of the stack and uses it as an address to return to, and at program start there is no return
address there.

A program cannot just return. To end properly it has to call into the kernel: invoke the `exit`
system call and give it an exit code.

# The slow way: an interrupt

A bit of searching says that to invoke a system call we need to issue an interrupt. But the
source is the truth, so let's look it up in the kernel. In the Linux source tree, the file
`arch/x86/entry/entry_64_compat.S` documents the 32-bit convention (quoted here from Linux 5.9,
the release that was current at the time):

```
 * 32-bit x86 Linux system calls traditionally used the INT $0x80
 * instruction.  INT $0x80 lands here.
 * ...
 * Arguments:
 * eax  system call number
 * ebx  arg1
 * ecx  arg2
 * edx  arg3
 * esi  arg4
 * edi  arg5
 * ebp  arg6
```

So the system call number goes into `eax` and the first argument, our exit code, into `ebx`. The
number itself comes from another file, `arch/x86/entry/syscalls/syscall_32.tbl`, which says that
`exit` is system call number 1:

```
1	i386	exit			sys_exit
```

That is enough to write the program:

```gas
    .global _start

    .text

_start:
    mov $1, %eax
    mov $42, %ebx
    int $0x80
```

Interrupt number `0x80` is the Linux convention for system calls. Assemble, link, run:

```bash
./empty
echo $?
```

There is no error this time, and the exit code is 42. Exactly what we wanted.

Note, however, that an interrupt is not a regular function call, and it is not a simple jump
either. Handling an interrupt involves a lot of overhead. The kernel's own comment says as much
further down in the same file: "This is considered a slow path. It is not used by most libc
implementations on modern hardware except during process startup." People came up with something
better.

# The fast way: the syscall instruction

The *AMD64 Architecture Programmer's Manual* has a section on fast system calls. It describes two
instructions, `SYSCALL` and `SYSRET`, as a low-latency way to enter and leave the kernel. This is
the 64-bit mechanism, which is why the first version of the program had to be built as 32-bit: it
used the old one.

The convention is different, so back to the kernel source. This time the file is
`arch/x86/entry/entry_64.S`:

```
 * Registers on entry:
 * rax  system call number
 * rcx  return address
 * r11  saved rflags (note: r11 is callee-clobbered register in C ABI)
 * rdi  arg0
 * rsi  arg1
 * rdx  arg2
 * r10  arg3 (needs to be moved to rcx to conform to C ABI)
 * r8   arg4
 * r9   arg5
```

The numbers are different too. In `syscall_64.tbl`, `exit` is not 1 but 60:

```
60	common	exit			sys_exit
```

<figure class="fig" id="conv-fig">
<div class="fig-body">
<table class="conv fig-mono">
<thead><tr><th></th><th>32-bit, <code>int $0x80</code></th><th>64-bit, <code>syscall</code></th></tr></thead>
<tbody>
<tr><th>System call number</th><td>eax</td><td>rax</td></tr>
<tr><th>Arguments, in order</th><td>ebx, ecx, edx, esi, edi, ebp</td><td>rdi, rsi, rdx, r10, r8, r9</td></tr>
<tr><th>Number of <code>exit</code></th><td>1</td><td>60</td></tr>
<tr><th>Number of <code>write</code></th><td>4</td><td>1</td></tr>
<tr><th>How the kernel is entered</th><td>software interrupt</td><td>dedicated instruction</td></tr>
</tbody>
</table>
</div>
<figcaption>The two conventions side by side, as documented in the kernel source. The registers differ, and so do the numbers: the two tables were numbered independently.</figcaption>
</figure>

The 64-bit version of the program:

```gas
    .global _start

    .text

_start:
    mov $60, %rax
    mov $42, %rdi
    syscall
```

On a 64-bit host the assembler and the linker need no special flags any more:

```bash
as empty.S -o empty.o
ld -static empty.o -o empty
./empty
echo $?
```

And it prints 42 again. Like magic.

# Hello, world

Time for something a bit more interesting. As dictated by law, the next program must print
"Hello, world!" to the terminal.

That takes another system call, `write`. According to its manual page, `write` has three
arguments: a file descriptor, which is a plain number; a pointer to the start of the data; and
the number of bytes to write. The file descriptor of the standard output is 1. The table says
that in the 64-bit world `write` is system call number 1, and the convention above says where the
three arguments go: `rdi`, `rsi` and `rdx`.

The string is embedded in the program with the `.string` directive, under a label of its own.
Counting its bytes by hand is no fun, so the assembler does it: `.` is the current address, and
`. - hello_msg` is the distance from the start of the string to the point right after it.

```gas
    .global _start

    .text

_start:
    mov $1, %rax
    mov $1, %rdi
    mov $hello_msg, %rsi
    mov $hello_msg_len, %rdx
    syscall
    jmp exit

exit:
    mov $60, %rax
    mov $42, %rdi
    syscall

hello_msg:
    .string "Hello, world!\n"

hello_msg_len = . - hello_msg
```

<figure class="fig" id="syscall-fig">
<div class="fig-body">
<table class="sys-code fig-mono">
<thead><tr><th></th><th>Instruction</th><th>Purpose</th></tr></thead>
<tbody>
<tr><td></td><td>mov $1, %rax</td><td>system call number: write</td></tr>
<tr><td></td><td>mov $1, %rdi</td><td>argument 1: file descriptor of stdout</td></tr>
<tr><td></td><td>mov $hello_msg, %rsi</td><td>argument 2: address of the string</td></tr>
<tr><td></td><td>mov $hello_msg_len, %rdx</td><td>argument 3: number of bytes</td></tr>
<tr class="is-sys"><td></td><td>syscall</td><td>enter the kernel</td></tr>
<tr><td></td><td>jmp exit</td><td></td></tr>
<tr><td></td><td>mov $60, %rax</td><td>system call number: exit</td></tr>
<tr><td></td><td>mov $42, %rdi</td><td>argument 1: exit code</td></tr>
<tr class="is-sys"><td></td><td>syscall</td><td>enter the kernel</td></tr>
</tbody>
</table>
</div>
<figcaption>A system call is a handful of register moves followed by one instruction. The program fills in the registers that the convention names, and <code>syscall</code> hands control to the kernel.</figcaption>
</figure>

## Not enough dollars

My first attempt did not get this far. For one thing, I forgot the `syscall` instruction after
setting up the arguments for `write`. With that fixed, the program assembled, linked, and
crashed with a segmentation fault.

Stepping through it in `gdb` showed that it crashed *before* the `syscall`, on a `mov`. In this
assembly syntax the operand of `mov` can be an immediate value, written with a dollar sign, or a
memory location, written without one. I had left out the dollar signs. So `mov 1, %rax` did not
mean "put the number 1 into `rax`". It meant "read the memory at address 1 and put what you find
into `rax`", and there is nothing to read at address 1.

It is frustrating when your program segfaults for lack of dollars. Jokes aside, assembly is
tricky, and you have to pay a lot of attention to what you are doing.

# Should you do this?

So we can invoke system calls straight from assembly, at the lowest and rawest level. Should we?
Probably not. It is better to use the wrappers that libc provides. Here is the same program in C,
using the `syscall` function, a libc wrapper that takes care of the low-level details:

```c
#include <unistd.h>
#include <sys/syscall.h>
#include <string.h>

int main()
{
    const char *msg = "Hello, world\n";

    syscall(SYS_write, 1, msg, strlen(msg));
    return 42;
}
```

The header gives the system call numbers names, so we write `SYS_write` and not `1`. The rest is
the same four values as in the assembly: the number, the file descriptor, the pointer and the
length.

# What we skipped

These are only two examples, but they are enough to see what goes on under the hood. Some details
were left out. For the interrupt mechanism to work, the kernel must have set up the interrupt
vector beforehand. For the `syscall` instruction to work, the kernel must have set up some
model-specific registers, which tell the processor where to jump.

Overall, though, there is no magic. A system call is a well-orchestrated collaboration between
hardware and software, which lets a program in user space invoke privileged kernel functionality
in a controlled way.

The source code for the lab is [on GitHub](https://github.com/artempyanykh/blog/tree/master/lab/syscall).

# The video

<div class="video-container">
<iframe class="video" src="https://www.youtube.com/embed/UW7a1n3VEFg" frameborder="0" allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture" allowfullscreen></iframe>
</div>

<style>
.rings { display: grid; grid-template-columns: minmax(0, 22rem) minmax(0, 1fr); gap: 2.4rem; align-items: center; }
.rings dl { margin: 0; }
.rings dt { font-weight: 600; margin-top: 1rem; padding-left: 1rem; border-left: 0.4rem solid var(--ink); }
.rings dt:first-child { margin-top: 0; }
.rings dt.is-kernel { border-left-color: var(--hl); }
.rings dt.is-mid { border-left-color: #bbb; }
.rings dd { margin: 0.2rem 0 0 1.4rem; color: #444; }
.fig table.conv, .fig table.sys-code { width: 100%; border-collapse: collapse; margin: 0; }
.fig table.conv th, .fig table.conv td, .fig table.sys-code th, .fig table.sys-code td { text-align: left; padding: 0.5rem 0.8rem; border: 0; border-bottom: 0.1rem solid var(--rule); vertical-align: top; }
.fig table.conv thead th, .fig table.sys-code thead th { border-bottom: 0.1rem solid var(--ink); font-family: "Source Sans Pro", sans-serif; font-size: 1.3rem; }
.fig table.conv tbody th { font-family: "Source Sans Pro", sans-serif; font-weight: 600; }
.fig table.sys-code td:first-child { width: 1.6rem; color: var(--hl); padding-right: 0; }
.fig table.sys-code td:last-child { font-family: "Source Sans Pro", sans-serif; color: var(--muted); }
.fig table.sys-code tr.is-sys td:nth-child(2) { font-weight: 700; }
.fig table.sys-code tr.is-ip td { background: var(--wash); }
.fig table.sys-code tr.is-ip td:nth-child(2) { font-weight: 700; }
.sys-ui { margin-top: 1.6rem; }
.sys-regs { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 0.6rem; }
.sys-reg { display: grid; grid-template-columns: 4rem minmax(0, 1fr); border: 0.1rem solid var(--ink); padding: 0.4rem 0.8rem; background: #fff; }
.sys-reg.is-empty { border-color: #bbb; color: var(--muted); }
.sys-reg.is-new { border-color: var(--hl); box-shadow: inset 0.4rem 0 0 var(--hl); }
.sys-term { margin-top: 1rem; padding: 0.8rem 1rem; background: var(--ink); color: #fff; white-space: pre; min-height: 9rem; }
.sys-note { margin: 1.2rem 0 !important; min-height: 6.3rem; padding-left: 1.2rem; border-left: 0.3rem solid var(--ink); }
.sys-note.is-kernel { border-left-color: var(--hl); }
@media (max-width: 640px) {
  .rings { grid-template-columns: minmax(0, 1fr); }
  .rings svg { max-width: 20rem; }
  .sys-regs { grid-template-columns: minmax(0, 1fr); }
}
</style>
