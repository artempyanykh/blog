// "Coding interview in Haskell": step through the minimum-swaps algorithm.
// The figure ships with a static table of steps; this script replaces the
// table with a stepper over the same input (or a shuffled one).
(function () {
  "use strict";
  var fig = document.getElementById("swaps-fig");
  if (!fig) return;
  var body = fig.querySelector(".fig-body");
  var fallback = fig.querySelector(".swaps-static");

  function el(tag, cls, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text != null) e.textContent = text;
    return e;
  }

  function parse(text) {
    return text.trim().split(/\s+/).map(Number);
  }

  // Same algorithm as the Haskell solutions: 1-based indices, an array of
  // elements and an array of positions, one pass from left to right.
  function simulate(input) {
    var n = input.length;
    var elements = [0].concat(input);
    var positions = [0];
    var i;
    for (i = 1; i <= n; i++) positions[elements[i]] = i;
    var swaps = 0;
    var states = [];
    function snap(idx, other, note, kind) {
      states.push({
        elements: elements.slice(1), positions: positions.slice(1),
        idx: idx, other: other, swaps: swaps, note: note, kind: kind,
      });
    }
    snap(0, 0, "The input, and next to it the position of every element. Nothing is sorted yet.", "start");
    for (i = 1; i <= n; i++) {
      var cur = elements[i];
      if (cur === i) {
        snap(i, 0, "Index " + i + " already holds " + i + ". Nothing to do; move on.", "ok");
      } else {
        var p = positions[i];
        snap(i, p, "Index " + i + " holds " + cur + ", but it should hold " + i + ". The positions array says "
          + i + " is at index " + p + ".", "look");
        positions[cur] = p;
        elements[p] = cur;
        elements[i] = i;
        positions[i] = i;
        swaps += 1;
        snap(i, p, "Swap them: " + i + " goes to index " + i + ", " + cur + " goes to index " + p
          + ". Update both positions and count one swap.", "swap");
      }
    }
    snap(n + 1, 0, "Done. The array is sorted, and it took " + swaps + (swaps === 1 ? " swap." : " swaps."), "done");
    return states;
  }

  var root = el("div", "swaps-ui");
  var rows = el("div", "swaps-rows fig-mono");
  root.appendChild(rows);
  var counter = el("p", "swaps-count");
  root.appendChild(counter);
  var note = el("p", "swaps-note");
  note.setAttribute("aria-live", "polite");
  root.appendChild(note);
  var controls = el("div", "fig-controls");
  function button(text, quiet) {
    var b = el("button", "fig-btn" + (quiet ? " is-quiet" : ""), text);
    b.type = "button";
    controls.appendChild(b);
    return b;
  }
  var back = button("Back", true), step = button("Step"), reset = button("Reset", true), shuffle = button("Shuffle", true);
  var status = el("span", "fig-status");
  controls.appendChild(status);
  root.appendChild(controls);

  var input = parse(fig.getAttribute("data-input") || "7 1 3 2 4 5 6");
  var states = simulate(input);
  var at = 0;

  function line(label, hint, values, s, isPositions) {
    var row = el("div", "swaps-row");
    var head = el("div", "swaps-label");
    head.appendChild(el("b", null, label));
    head.appendChild(el("small", null, hint));
    row.appendChild(head);
    var cells = el("div", "swaps-cells");
    values.forEach(function (v, k) {
      var i = k + 1;
      var c = el("span", "swaps-cell");
      c.appendChild(el("small", null, String(i)));
      c.appendChild(el("span", null, String(v)));
      if (!isPositions) {
        if (i < s.idx || (i === s.idx && (s.kind === "ok" || s.kind === "swap"))) c.classList.add("is-sorted");
        if (i === s.idx) c.classList.add("is-cur");
        if (i === s.other) c.classList.add("is-other");
      } else if (s.other && (i === s.idx || (s.kind === "swap" && i === s.elements[s.other - 1]))) {
        c.classList.add("is-other");
      }
      cells.appendChild(c);
    });
    row.appendChild(cells);
    return row;
  }

  function render() {
    var s = states[at];
    rows.textContent = "";
    rows.appendChild(line("elements", "index above, value below", s.elements, s, false));
    rows.appendChild(line("positions", "value above, its index below", s.positions, s, true));
    counter.textContent = "Swaps so far: " + s.swaps;
    note.textContent = s.note;
    note.classList.toggle("is-done", s.kind === "done");
    status.textContent = "step " + at + " of " + (states.length - 1);
    back.disabled = at === 0;
    step.disabled = at === states.length - 1;
  }

  back.addEventListener("click", function () { at = Math.max(0, at - 1); render(); });
  step.addEventListener("click", function () { at = Math.min(states.length - 1, at + 1); render(); });
  reset.addEventListener("click", function () { at = 0; render(); });
  shuffle.addEventListener("click", function () {
    var a = input.slice().sort(function (x, y) { return x - y; });
    for (var i = a.length - 1; i > 0; i--) {
      var j = Math.floor(Math.random() * (i + 1));
      var t = a[i]; a[i] = a[j]; a[j] = t;
    }
    input = a;
    states = simulate(input);
    at = 0;
    render();
  });

  if (fallback) fallback.hidden = true;
  body.appendChild(root);
  render();
})();
