// "Assembling a no-op": step the instruction pointer past the end of the code.
(function () {
  "use strict";
  var fig = document.getElementById("noop-fig");
  if (!fig) return;
  var rows = [].slice.call(fig.querySelectorAll("tbody tr"));
  var status = fig.querySelector(".noop-status");
  var controls = document.createElement("div");
  controls.className = "fig-controls";
  var step = document.createElement("button");
  step.type = "button";
  step.className = "fig-btn";
  step.textContent = "Step";
  var reset = document.createElement("button");
  reset.type = "button";
  reset.className = "fig-btn is-quiet";
  reset.textContent = "Reset";
  controls.appendChild(step);
  controls.appendChild(reset);
  status.parentNode.appendChild(controls);

  var states = [
    "The program starts with the instruction pointer at <code>_main</code>. Register <code>rax</code> holds 0.",
    "<code>nop</code> did nothing, as asked. There is no <code>exit</code>, so the processor moves on to the next address, which is past the end of our code.",
    "<b>Bus error.</b> The bytes at 0x2000 decode as <code>add al, byte ptr [rax]</code>. With <code>rax</code> = 0 that reads memory at address 0, and the kernel kills the process.",
  ];
  var at = 0;
  function show() {
    rows.forEach(function (r, i) {
      var ip = Math.min(at, 1);
      r.classList.toggle("is-ip", i === ip);
      r.classList.toggle("is-done", i < ip);
      r.classList.toggle("is-fault", at === 2 && i === 1);
      r.querySelector(".ip").textContent = i === ip ? (at === 2 ? "fault ▸" : "rip ▸") : "";
    });
    status.innerHTML = states[at];
    step.disabled = at === 2;
  }
  step.addEventListener("click", function () { at = Math.min(2, at + 1); show(); });
  reset.addEventListener("click", function () { at = 0; show(); });
  show();
})();
