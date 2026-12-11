// Figures for "What a Functor is anyway?": composing arrows in the Flower
// category, and linked highlighting in the functor diagram.
(function () {
  "use strict";

  function h(tag, attrs, parent, text) {
    var el = document.createElement(tag);
    for (var k in attrs) el.setAttribute(k, attrs[k]);
    if (text != null) el.textContent = text;
    if (parent) parent.appendChild(el);
    return el;
  }

  // Flower: composition is addition modulo 4.
  (function () {
    var box = document.querySelector("#flower-fig .flower");
    if (!box) return;
    var petals = [].slice.call(box.querySelectorAll(".petal"));
    var side = h("div", { class: "flower-side" }, box);
    var table = h("table", { class: "flower-table" }, side);
    var head = h("tr", {}, table);
    h("th", { class: "op" }, head, "∘");
    for (var c = 0; c < 4; c++) h("th", { scope: "col" }, head, c);
    var cells = [];
    for (var r = 0; r < 4; r++) {
      var row = h("tr", {}, table);
      h("th", { scope: "row" }, row, r);
      for (var c2 = 0; c2 < 4; c2++) {
        var td = h("td", { tabindex: 0 }, row, (r + c2) % 4);
        cells.push({ g: r, f: c2, el: td });
      }
    }
    var readout = h("p", { class: "flower-readout", "aria-live": "polite" }, side);
    var f = 3, g = 2, next = "f";

    function show() {
      var res = (f + g) % 4;
      petals.forEach(function (p) {
        var k = +p.getAttribute("data-k");
        p.classList.toggle("is-arg", (k === f || k === g) && k !== res);
        p.classList.toggle("is-result", k === res);
      });
      cells.forEach(function (c) { c.el.classList.toggle("is-on", c.g === g && c.f === f); });
      readout.innerHTML = "<b>" + g + " <i>∘</i> " + f + " = " + res + "</b><br><small>because (" + g + " + " + f + ") mod 4 = " + res + "</small>";
    }
    cells.forEach(function (c) {
      function pick() { g = c.g; f = c.f; show(); }
      c.el.addEventListener("click", pick);
      c.el.addEventListener("keydown", function (e) {
        if (e.key === "Enter" || e.key === " ") { e.preventDefault(); pick(); }
      });
    });
    petals.forEach(function (p) {
      p.addEventListener("click", function () {
        var k = +p.getAttribute("data-k");
        if (next === "f") { f = k; next = "g"; } else { g = k; next = "f"; }
        show();
      });
    });
    show();
  })();

  // Functor diagram: point at something to see its image.
  (function () {
    var fig = document.querySelector("#functor-fig svg");
    if (!fig) return;
    var parts = [].slice.call(fig.querySelectorAll(".node, .arr:not(.map)"));
    var related = { f: ["A", "B"], g: ["B", "C"], gf: ["A", "C"] };
    function light(k) {
      parts.forEach(function (p) {
        var pk = p.getAttribute("data-k");
        var on = k != null && (pk === k || (related[k] || []).indexOf(pk) >= 0);
        p.classList.toggle("is-on", k != null && pk === k);
        p.classList.toggle("is-dim", k != null && !on);
      });
    }
    parts.forEach(function (p) {
      var k = p.getAttribute("data-k");
      p.addEventListener("pointerenter", function () { light(k); });
      p.addEventListener("pointerdown", function () { light(k); });
      p.addEventListener("pointerleave", function () { light(null); });
    });
  })();
})();
