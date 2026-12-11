// "Runtime representation of numbers in OCaml": how an int is tagged.
(function () {
  "use strict";
  var fig = document.getElementById("ocaml-tagged");
  if (!fig || typeof BigInt === "undefined") return;
  fig.hidden = false;
  var body = fig.querySelector(".fig-body");

  function h(tag, attrs, parent, text) {
    var el = document.createElement(tag);
    for (var k in attrs) el.setAttribute(k, attrs[k]);
    if (text != null) el.textContent = text;
    if (parent) parent.appendChild(el);
    return el;
  }

  var MIN = -(BigInt(1) << BigInt(62)), MAX = (BigInt(1) << BigInt(62)) - BigInt(1);
  function parse(input, fallback) {
    try {
      var v = BigInt(input.value.trim());
      return v < MIN ? MIN : v > MAX ? MAX : v;
    } catch (e) {
      return fallback;
    }
  }
  function word(n) { return BigInt.asUintN(64, n * BigInt(2) + BigInt(1)); }
  function hex(w) { return "0x" + w.toString(16); }

  var inputs = h("div", { class: "tag-inputs" }, body);
  var la = h("label", {}, inputs);
  h("span", {}, la, "x =");
  var ia = h("input", { type: "text", inputmode: "numeric", value: "42", "aria-label": "x" }, la);
  var lb = h("label", {}, inputs);
  h("span", {}, lb, "y =");
  var ib = h("input", { type: "text", inputmode: "numeric", value: "7", "aria-label": "y" }, lb);

  var bits = h("div", { class: "tag-bits", "aria-hidden": "true" }, body);
  var key = h("p", { class: "tag-key" }, body);
  var eqs = h("div", { class: "tag-eqs", "aria-live": "polite" }, body);

  function eq(label, code) {
    var row = h("div", {}, eqs);
    h("small", {}, row, label);
    h("code", {}, row, code);
  }

  function render() {
    var x = parse(ia, BigInt(42)), y = parse(ib, BigInt(7));
    var wx = word(x), wy = word(y);
    var str = wx.toString(2);
    while (str.length < 64) str = "0" + str;
    bits.innerHTML = "";
    for (var b = 0; b < 8; b++) {
      var group = h("span", {}, bits);
      for (var i = 0; i < 8; i++) {
        var idx = b * 8 + i, ch = str.charAt(idx);
        var cell = h("i", {}, group, ch);
        if (idx === 63) cell.className = "is-tag";
        else if (ch === "1") cell.className = "is-one";
      }
    }
    key.innerHTML = "The 64-bit word that holds x = " + x + ". The first 63 bits are the value; the last bit is the <b>tag</b>.";
    eqs.innerHTML = "";
    eq("x as a machine word", "2 × " + x + " + 1 = " + (x * BigInt(2) + BigInt(1)) + "  (" + hex(wx) + ")");
    eq("x + 1", "word(x) + 2 = " + (x * BigInt(2) + BigInt(3)) + "  = word(" + (x + BigInt(1)) + ")");
    eq("x + y", "word(x) + word(y) − 1 = " + (x * BigInt(2) + y * BigInt(2) + BigInt(1)) + "  = word(" + (x + y) + ")");
  }
  ia.addEventListener("input", render);
  ib.addEventListener("input", render);
  render();
})();
