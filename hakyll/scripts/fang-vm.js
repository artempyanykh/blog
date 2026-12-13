// "Writing a compiler in F#": a step-through stack VM for Fang bytecode.
// Every <figure class="fang-vm" data-program='{...}'> becomes a stepper. The
// VM below mirrors the F# one from the posts, instruction for instruction.
// Without JavaScript the figure keeps its static bytecode listing.
(function () {
  "use strict";

  var OPS = { Add: "+", Sub: "−", Mul: "×", Div: "÷", Less: "<", Equal: "=", Greater: ">" };
  var MAX_STEPS = 600;

  function el(tag, cls, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text != null) e.textContent = text;
    return e;
  }

  function showValue(v, self) {
    if (v.kind === "int") return String(v.n);
    if (v.kind === "hole") return "blackhole";
    if (v === self) return "itself";
    return "closure";
  }

  function simulate(prog, opts) {
    var pool = prog.pool, offsets = prog.offsets, labels = prog.labels, instr = prog.instr;
    var stack = [], env = {}, envStack = [], retStack = [], pc = 0;
    var states = [];

    function showClosure(c) {
      var names = Object.keys(c.env);
      var captured = names.map(function (k) { return k + " ↦ " + showValue(c.env[k], c); });
      return "closure(" + c.v + ", " + c.label + ")" + (captured.length ? " {" + captured.join(", ") + "}" : "");
    }
    function show(v) { return v.kind === "closure" ? showClosure(v) : showValue(v); }
    function showEnv(e) {
      return Object.keys(e).map(function (k) { return [k, show(e[k])]; });
    }
    function snap(note, flags) {
      states.push({
        pc: pc,
        last: flags && flags.last != null ? flags.last : null,
        note: note,
        stack: stack.map(show),
        env: showEnv(env),
        envStack: envStack.map(function (e) { return "{" + Object.keys(e).join(", ") + "}"; }),
        retStack: retStack.slice(),
        halted: !!(flags && flags.halted),
        error: !!(flags && flags.error),
      });
    }
    function asInt(v) {
      if (v.kind !== "int") throw new Error("Expected an int value, got " + show(v) + ".");
      return v.n;
    }
    function pop() {
      if (!stack.length) throw new Error("The value stack is empty.");
      return stack.pop();
    }
    function extend(e, k, v) {
      var out = {};
      Object.keys(e).forEach(function (n) { if (n !== k) out[n] = e[n]; });
      out[k] = v;
      return out;
    }

    snap("Ready. The code pointer is at instruction 0 and every stack is empty.");
    try {
      for (var steps = 0; steps < MAX_STEPS; steps++) {
        if (pc >= instr.length) {
          snap("End of the bytecode: the run loop stops. The result is the top of the stack"
            + (stack.length ? ": " + show(stack[stack.length - 1]) + "." : "."), { halted: true });
          break;
        }
        var cur = instr[pc];
        var op = cur[0], a = cur[1], b = cur[2];
        var at = pc;
        pc += 1;
        var note, name, v, x, y, r, c;
        if (op === "Halt") {
          pc = at;
          snap("Stop. The result is the top of the stack" + (stack.length ? ": " + show(stack[stack.length - 1]) + "." : "."), { halted: true, last: at });
          break;
        } else if (op === "Nop") {
          note = "Do nothing. This instruction exists so that a label has an instruction to point at.";
        } else if (op === "IntConst") {
          stack.push({ kind: "int", n: a });
          note = "Push " + a + ".";
        } else if (op === "IntBinaryOp") {
          y = asInt(pop()); x = asInt(pop());
          r = a === "Add" ? x + y : a === "Sub" ? x - y : a === "Mul" ? x * y : a === "Div" ? Math.trunc(x / y)
            : a === "Less" ? (x < y ? 1 : 0) : a === "Equal" ? (x === y ? 1 : 0) : (x > y ? 1 : 0);
          stack.push({ kind: "int", n: r });
          note = "Pop " + y + " and " + x + ", push " + x + " " + OPS[a] + " " + y + " = " + r + "."
            + (a === "Less" || a === "Equal" || a === "Greater" ? " (1 is true, 0 is false.)" : "");
        } else if (op === "IntUnaryOp") {
          x = asInt(pop());
          stack.push({ kind: "int", n: -x });
          note = "Pop " + x + ", push " + -x + ".";
        } else if (op === "EnvLoad") {
          name = pool[a];
          if (!(name in env)) throw new Error("Unbound name: " + name + ".");
          stack.push(env[name]);
          note = "Look up " + name + " in the environment and push its value.";
        } else if (op === "EnvSave") {
          name = pool[a];
          v = pop();
          envStack.push(env);
          env = extend(env, name, v);
          note = "Pop a value, put the current environment aside on the environment stack, and bind " + name + " to the value.";
        } else if (op === "EnvUpdate") {
          name = pool[a];
          v = pop();
          env = extend(env, name, v);
          if (v.kind === "closure") v.env = env;
          note = "Pop a value and rebind " + name + " to it, replacing the black hole."
            + (v.kind === "closure" ? " The value is a closure, so its captured environment is patched too: now the function can see itself." : "");
        } else if (op === "EnvRestore") {
          if (!envStack.length) throw new Error("The environment stack is empty.");
          env = envStack.pop();
          note = "The scope of " + pool[a] + " ends: bring back the environment that was put aside.";
        } else if (op === "Blackhole") {
          stack.push({ kind: "hole" });
          note = "Push a black hole: a placeholder for a value that is not ready yet.";
        } else if (op === "MakeClosure") {
          stack.push({ kind: "closure", v: pool[a], label: labels[b], target: offsets[b], env: env });
          note = "Push a closure: parameter " + pool[a] + ", code at label " + labels[b] + ", plus the current environment.";
        } else if (op === "Apply") {
          c = pop();
          if (c.kind !== "closure") throw new Error("Expected a closure value, got " + show(c) + ".");
          v = pop();
          envStack.push(env);
          env = extend(opts.applyEnv === "current" ? env : c.env, c.v, v);
          retStack.push(pc);
          pc = c.target;
          note = "Pop the closure and its argument. Put the environment and the return address " + (at + 1)
            + " aside, switch to the " + (opts.applyEnv === "current" ? "current" : "closure's") + " environment extended with "
            + c.v + " ↦ " + show(v) + ", and jump to " + c.label + ".";
        } else if (op === "Return") {
          if (!retStack.length) throw new Error("Return with an empty return stack: there is nowhere to go back to.");
          env = envStack.pop();
          pc = retStack.pop();
          note = "Bring back the caller's environment and jump back to instruction " + pc + ". The result stays on the value stack.";
        } else if (op === "JumpTrue") {
          x = asInt(pop());
          if (x !== 0) pc = offsets[a];
          note = "Pop " + x + ". " + (x !== 0 ? "It is true, so jump to " + labels[a] + "." : "It is false, so carry on with the next instruction.");
        } else if (op === "Jump") {
          pc = offsets[a];
          note = "Jump to " + labels[a] + ".";
        } else {
          throw new Error("Unknown instruction " + op + ".");
        }
        snap(note, { last: at });
      }
    } catch (e) {
      pc = pc > 0 ? pc - 1 : 0;
      snap("The VM fails here. " + e.message, { halted: true, error: true, last: pc });
    }
    return states;
  }

  function operand(prog, ins) {
    var op = ins[0];
    if (op === "IntConst") return String(ins[1]);
    if (op === "IntBinaryOp" || op === "IntUnaryOp") return ins[1];
    if (/^Env/.test(op)) return prog.pool[ins[1]];
    if (op === "Jump" || op === "JumpTrue") return prog.labels[ins[1]];
    if (op === "MakeClosure") return prog.pool[ins[1]] + ", " + prog.labels[ins[2]];
    return "";
  }

  function build(fig) {
    var prog;
    try { prog = JSON.parse(fig.getAttribute("data-program")); } catch (e) { return; }
    var opts = { applyEnv: fig.getAttribute("data-apply-env") || "closure" };
    var states = simulate(prog, opts);
    var body = fig.querySelector(".fig-body");
    var uses = function (re) { return prog.instr.some(function (i) { return re.test(i[0]); }); };
    var hasEnv = uses(/^(Env|MakeClosure|Apply)/), hasCalls = uses(/^Apply$/);

    var labelAt = {};
    prog.offsets.forEach(function (off, i) { (labelAt[off] = labelAt[off] || []).push(prog.labels[i]); });

    var root = el("div", "fang-vm-ui");
    var src = el("p", "fang-src");
    src.appendChild(el("small", null, "Source "));
    src.appendChild(el("code", null, prog.src));
    root.appendChild(src);

    var grid = el("div", "fang-grid");
    var tape = el("div", "fang-tape fig-mono");
    var rows = prog.instr.map(function (ins, i) {
      if (labelAt[i]) tape.appendChild(el("div", "fang-label", labelAt[i].join(", ") + ":"));
      var row = el("div", "fang-row");
      row.appendChild(el("span", "fang-pc", ""));
      row.appendChild(el("span", "fang-addr", String(i)));
      row.appendChild(el("span", "fang-op", ins[0]));
      row.appendChild(el("span", "fang-arg", operand(prog, ins)));
      tape.appendChild(row);
      return row;
    });
    grid.appendChild(tape);

    var side = el("div", "fang-side");
    function panel(title, hint) {
      var p = el("div", "fang-panel");
      var h = el("div", "fang-panel-title", title);
      if (hint) h.appendChild(el("small", null, " " + hint));
      p.appendChild(h);
      var c = el("div", "fang-panel-body fig-mono");
      p.appendChild(c);
      side.appendChild(p);
      return c;
    }
    var pStack = panel("Value stack", "top on the right");
    var pEnv = hasEnv ? panel("Environment") : null;
    var pEnvStack = hasEnv ? panel("Environment stack", "top on the right") : null;
    var pRet = hasCalls ? panel("Return stack", "top on the right") : null;
    grid.appendChild(side);
    root.appendChild(grid);

    var note = el("p", "fang-note");
    note.setAttribute("aria-live", "polite");
    root.appendChild(note);

    var controls = el("div", "fig-controls");
    function button(text, quiet) {
      var b = el("button", "fig-btn" + (quiet ? " is-quiet" : ""), text);
      b.type = "button";
      controls.appendChild(b);
      return b;
    }
    var back = button("Back", true), step = button("Step"), run = button("Run", true), reset = button("Reset", true);
    var status = el("span", "fig-status");
    controls.appendChild(status);
    root.appendChild(controls);

    var at = 0, timer = null;
    function cells(host, items, empty) {
      host.textContent = "";
      if (!items.length) { host.appendChild(el("span", "fang-empty", empty)); return; }
      items.forEach(function (t, i) {
        host.appendChild(el("span", "fang-cell" + (i === items.length - 1 ? " is-top" : ""), String(t)));
      });
    }
    function render() {
      var s = states[at];
      rows.forEach(function (r, i) {
        var cur = i === s.pc;
        r.classList.toggle("is-pc", cur && !s.error);
        r.classList.toggle("is-fault", cur && s.error);
        r.classList.toggle("is-last", i === s.last && !cur);
        r.firstChild.textContent = cur ? "▸" : "";
      });
      var row = rows[s.pc];
      if (row && tape.scrollHeight > tape.clientHeight) {
        tape.scrollTop = Math.max(0, row.offsetTop - tape.clientHeight / 2);
      }
      cells(pStack, s.stack, "empty");
      if (pEnv) {
        pEnv.textContent = "";
        if (!s.env.length) pEnv.appendChild(el("span", "fang-empty", "empty"));
        s.env.forEach(function (kv) {
          var line = el("div", "fang-bind");
          line.appendChild(el("b", null, kv[0]));
          line.appendChild(document.createTextNode(" ↦ " + kv[1]));
          pEnv.appendChild(line);
        });
      }
      if (pEnvStack) cells(pEnvStack, s.envStack, "empty");
      if (pRet) cells(pRet, s.retStack, "empty");
      note.textContent = "";
      if (s.last != null) {
        var ins = prog.instr[s.last];
        note.appendChild(el("span", "fang-note-instr fig-mono", (ins[0] + " " + operand(prog, ins)).trim()));
      }
      note.appendChild(document.createTextNode(s.note));
      note.classList.toggle("is-error", s.error);
      note.classList.toggle("is-done", s.halted && !s.error);
      status.textContent = "step " + at + " of " + (states.length - 1);
      back.disabled = at === 0;
      step.disabled = at === states.length - 1;
      run.disabled = at === states.length - 1 && !timer;
      run.textContent = timer ? "Pause" : "Run";
    }
    function stop() { if (timer) { clearInterval(timer); timer = null; } }
    back.addEventListener("click", function () { stop(); at = Math.max(0, at - 1); render(); });
    step.addEventListener("click", function () { stop(); at = Math.min(states.length - 1, at + 1); render(); });
    reset.addEventListener("click", function () { stop(); at = 0; render(); });
    run.addEventListener("click", function () {
      if (timer) { stop(); render(); return; }
      timer = setInterval(function () {
        if (at >= states.length - 1) { stop(); render(); return; }
        at += 1;
        if (at >= states.length - 1) stop();
        render();
      }, 700);
      render();
    });

    var fallback = body.querySelector(".fang-listing");
    if (fallback) fallback.hidden = true;
    body.appendChild(root);
    render();
  }

  [].slice.call(document.querySelectorAll("figure.fang-vm")).forEach(build);
})();
