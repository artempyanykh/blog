// "System calls at the assembly level": step through hello.S and watch the
// registers fill up before each syscall instruction hands control to the kernel.
// Without JavaScript the figure is a plain annotated listing.
(function () {
  "use strict";
  var fig = document.getElementById("syscall-fig");
  if (!fig) return;
  var rows = [].slice.call(fig.querySelectorAll("tbody tr"));
  var body = fig.querySelector(".fig-body");

  function el(tag, cls, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text != null) e.textContent = text;
    return e;
  }

  // Each state: the row about to run, register contents, and what just happened.
  var MSG = "address of \"Hello, world!\\n\"";
  var states = [
    { row: 0, regs: {}, note: "The program starts in user space, in ring 3. Nothing is set up yet." },
    { row: 1, regs: { rax: "1" }, note: "rax holds the system call number. 1 is write." },
    { row: 2, regs: { rax: "1", rdi: "1" }, note: "rdi holds the first argument: file descriptor 1, the standard output." },
    { row: 3, regs: { rax: "1", rdi: "1", rsi: MSG }, note: "rsi holds the second argument: where the string starts." },
    { row: 4, regs: { rax: "1", rdi: "1", rsi: MSG, rdx: "14" }, note: "rdx holds the third argument: how many bytes to write. Everything is in place." },
    { row: 5, regs: { rax: "14", rdi: "1", rsi: MSG, rdx: "14" }, out: true, kernel: true,
      note: "syscall: the processor switches to ring 0 and the kernel runs write(1, msg, 14). The text appears on the terminal, and control returns to ring 3 with the result, 14 bytes written, in rax." },
    { row: 6, regs: { rax: "14", rdi: "1", rsi: MSG, rdx: "14" }, out: true, note: "An ordinary jump. No kernel involved." },
    { row: 7, regs: { rax: "60", rdi: "1", rsi: MSG, rdx: "14" }, out: true, note: "A new system call number: 60 is exit." },
    { row: 8, regs: { rax: "60", rdi: "42", rsi: MSG, rdx: "14" }, out: true, note: "The first argument of exit is the exit code." },
    { row: -1, regs: { rax: "60", rdi: "42", rsi: MSG, rdx: "14" }, out: true, kernel: true, done: true,
      note: "syscall: the kernel runs exit(42) and the process is gone. The shell sees exit code 42." },
  ];

  var ui = el("div", "sys-ui");
  var regs = el("div", "sys-regs fig-mono");
  var regCells = {};
  ["rax", "rdi", "rsi", "rdx"].forEach(function (r) {
    var cell = el("div", "sys-reg");
    cell.appendChild(el("b", null, r));
    var v = el("span", null, "");
    cell.appendChild(v);
    regs.appendChild(cell);
    regCells[r] = { cell: cell, v: v };
  });
  ui.appendChild(regs);
  var term = el("div", "sys-term fig-mono");
  ui.appendChild(term);
  var note = el("p", "sys-note");
  note.setAttribute("aria-live", "polite");
  ui.appendChild(note);
  var controls = el("div", "fig-controls");
  function button(text, quiet) {
    var b = el("button", "fig-btn" + (quiet ? " is-quiet" : ""), text);
    b.type = "button";
    controls.appendChild(b);
    return b;
  }
  var back = button("Back", true), step = button("Step"), reset = button("Reset", true);
  var status = el("span", "fig-status");
  controls.appendChild(status);
  ui.appendChild(controls);
  body.appendChild(ui);
  fig.classList.add("is-live");

  var at = 0;
  function render() {
    var s = states[at], prev = at > 0 ? states[at - 1] : { regs: {} };
    rows.forEach(function (r, i) {
      r.classList.toggle("is-ip", i === s.row);
      r.firstElementChild.textContent = i === s.row ? "▸" : "";
    });
    Object.keys(regCells).forEach(function (r) {
      var val = s.regs[r];
      regCells[r].v.textContent = val == null ? "not set" : val;
      regCells[r].cell.classList.toggle("is-empty", val == null);
      regCells[r].cell.classList.toggle("is-new", val != null && val !== prev.regs[r]);
    });
    term.textContent = "$ ./hello\n" + (s.out ? "Hello, world!\n" : "") + (s.done ? "$ echo $?\n42\n" : "");
    note.textContent = s.note;
    note.classList.toggle("is-kernel", !!s.kernel);
    status.textContent = "step " + at + " of " + (states.length - 1);
    back.disabled = at === 0;
    step.disabled = at === states.length - 1;
  }
  back.addEventListener("click", function () { at = Math.max(0, at - 1); render(); });
  step.addEventListener("click", function () { at = Math.min(states.length - 1, at + 1); render(); });
  reset.addEventListener("click", function () { at = 0; render(); });
  render();
})();
