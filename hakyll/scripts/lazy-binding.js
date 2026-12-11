// "Assembling FizzBuzz": step through lazy symbol binding of printf.
(function () {
  "use strict";
  var fig = document.getElementById("lazy-fig");
  if (!fig) return;
  fig.hidden = false;
  var body = fig.querySelector(".fig-body");

  function h(tag, attrs, parent, text) {
    var el = document.createElement(tag);
    for (var k in attrs) el.setAttribute(k, attrs[k]);
    if (text != null) el.textContent = text;
    if (parent) parent.appendChild(el);
    return el;
  }

  var NODES = [
    { id: "main", addr: "0x1fb6", name: "_main", what: "callq 0x1fde" },
    { id: "stub", addr: "0x1fde", name: "__stubs", what: "jmpq *[0x2010]" },
    { id: "helper", addr: "0x1ff4", name: "__stub_helper", what: "pushq $0, then jmpq *[0x2000]" },
    { id: "binder", addr: "dyld", name: "dyld_stub_binder", what: "checks stack alignment, finds printf, patches 0x2010", check: true },
    { id: "printf", addr: "libc", name: "printf", what: "prints the string" },
  ];
  var BINDER = "0x7fff6b5f5ac4", PRINTF = "0x7fff6b6978ec";
  // nl = value at 0x2000, la = value at 0x2010
  var STEPS = [
    { on: null, nl: "0x0", la: "0x1ff4", out: 0,
      note: "Before the executable is loaded. The lazy pointer at 0x2010 points back into __stub_helper, and the slot for the binder at 0x2000 is still empty." },
    { on: null, nl: BINDER, la: "0x1ff4", write: "nl", out: 0,
      note: "At load time the dynamic linker fills 0x2000 with the address of dyld_stub_binder. Nothing is known about printf yet." },
    { on: "main", nl: BINDER, la: "0x1ff4", out: 0,
      note: "First call. _main does not call printf directly. It calls the stub the linker placed at 0x1fde." },
    { on: "stub", nl: BINDER, la: "0x1ff4", read: "la", out: 0,
      note: "The stub jumps to whatever address is stored at 0x2010. Right now that is 0x1ff4, inside __stub_helper." },
    { on: "helper", nl: BINDER, la: "0x1ff4", read: "nl", out: 0,
      note: "The helper pushes the index of the symbol to bind and jumps to the address stored at 0x2000, which is the binder." },
    { on: "binder", nl: BINDER, la: PRINTF, write: "la", out: 0,
      note: "dyld_stub_binder first checks that the stack is 16-byte aligned. This is where an unaligned first call dies. Then it looks printf up, writes its real address into 0x2010, and jumps there." },
    { on: "printf", nl: BINDER, la: PRINTF, out: 1,
      note: "printf runs and returns to _main." },
    { on: "main", nl: BINDER, la: PRINTF, out: 1,
      note: "Second call. _main calls the same stub as before." },
    { on: "stub", nl: BINDER, la: PRINTF, read: "la", out: 1,
      note: "The stub again jumps to the address stored at 0x2010, but now that is printf itself." },
    { on: "printf", nl: BINDER, la: PRINTF, out: 2,
      note: "Control goes straight to printf. The binder and its alignment check are never reached, which is why the second, unaligned call gets away with it." },
  ];

  var grid = h("div", { class: "lazy" }, body);
  var left = h("div", {}, grid);
  h("h4", {}, left, "Code");
  var list = h("ol", { class: "lazy-nodes" }, left);
  var nodes = {};
  NODES.forEach(function (n) {
    var li = h("li", { class: n.check ? "is-check" : "" }, list);
    h("span", { class: "fig-mono" }, li, n.addr);
    h("b", { class: "fig-mono" }, li, n.name);
    h("small", {}, li, n.what);
    nodes[n.id] = li;
  });
  var right = h("div", {}, grid);
  h("h4", {}, right, "Memory");
  var mem = h("table", { class: "lazy-mem fig-mono" }, right);
  var head = h("tr", {}, mem);
  h("th", {}, head, "Address");
  h("th", {}, head, "Holds");
  var rowNl = h("tr", {}, mem);
  h("td", {}, rowNl).innerHTML = "0x2000<small>__nl_symbol_ptr</small>";
  var valNl = h("td", {}, rowNl);
  var rowLa = h("tr", {}, mem);
  h("td", {}, rowLa).innerHTML = "0x2010<small>__la_symbol_ptr</small>";
  var valLa = h("td", {}, rowLa);
  h("h4", { style: "margin-top:1.4rem" }, right, "Output");
  var out = h("p", { class: "lazy-out fig-mono" }, right);
  var note = h("p", { class: "lazy-note", "aria-live": "polite" }, grid);
  var controls = h("div", { class: "fig-controls" }, grid);
  var back = h("button", { type: "button", class: "fig-btn is-quiet" }, controls, "Back");
  var next = h("button", { type: "button", class: "fig-btn" }, controls, "Step");
  var reset = h("button", { type: "button", class: "fig-btn is-quiet" }, controls, "Reset");
  var status = h("span", { class: "fig-status" }, controls);
  var at = 0;

  function label(v) {
    if (v === BINDER) return v + "<small>dyld_stub_binder</small>";
    if (v === PRINTF) return v + "<small>printf</small>";
    if (v === "0x1ff4") return v + "<small>__stub_helper</small>";
    return v + "<small>empty</small>";
  }

  function show() {
    var st = STEPS[at];
    // Which nodes have been visited since the current call started.
    var callStart = at >= 7 ? 7 : 2;
    NODES.forEach(function (n) {
      var seen = false;
      for (var i = callStart; i < at; i++) if (STEPS[i].on === n.id) seen = true;
      nodes[n.id].classList.toggle("is-seen", seen);
      nodes[n.id].classList.toggle("is-on", st.on === n.id);
    });
    valNl.innerHTML = label(st.nl);
    valLa.innerHTML = label(st.la);
    rowNl.className = st.read === "nl" ? "is-read" : st.write === "nl" ? "is-write" : "";
    rowLa.className = st.read === "la" ? "is-read" : st.write === "la" ? "is-write" : "";
    out.textContent = st.out === 0 ? " " : st.out === 1 ? "Hello, there!" : "Hello, there!\nHello, there!";
    note.textContent = st.note;
    back.disabled = at === 0;
    next.disabled = at === STEPS.length - 1;
    status.textContent = (at < 2 ? "Loading" : at < 7 ? "First call" : "Second call") + " · step " + at + " of " + (STEPS.length - 1);
  }
  back.addEventListener("click", function () { at = Math.max(0, at - 1); show(); });
  next.addEventListener("click", function () { at = Math.min(STEPS.length - 1, at + 1); show(); });
  reset.addEventListener("click", function () { at = 0; show(); });
  show();
})();
