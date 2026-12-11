// Figures for the "Advantage and disadvantage" post: dice, a 20×20 outcome
// grid, and animated line charts. Plain SVG, no dependencies.
(function () {
  "use strict";

  var NS = "http://www.w3.org/2000/svg";
  var INK = "#1a1a1a";
  var ADV = "#0b8a73";
  var DIS = "#cc4125";
  var reduceMotion = window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  function svg(tag, attrs, parent, text) {
    var el = document.createElementNS(NS, tag);
    for (var k in attrs) el.setAttribute(k, attrs[k]);
    if (text != null) el.textContent = text;
    if (parent) parent.appendChild(el);
    return el;
  }

  function h(tag, attrs, parent, text) {
    var el = document.createElement(tag);
    for (var k in attrs) el.setAttribute(k, attrs[k]);
    if (text != null) el.textContent = text;
    if (parent) parent.appendChild(el);
    return el;
  }

  // Figure content goes before the caption.
  function stage(id) {
    var fig = document.getElementById(id);
    if (!fig) return null;
    var el = h("div", { class: "adv-stage" });
    fig.insertBefore(el, fig.querySelector("figcaption"));
    return el;
  }

  function pct(v) {
    return Math.round(v * 100) + "%";
  }

  function times(v) {
    return (Math.round(v * 100) / 100).toString() + "×";
  }

  function d20() {
    return 1 + Math.floor(Math.random() * 20);
  }

  function verdict(el, ok) {
    el.textContent = ok ? "✓ Success" : "✗ Fail";
    el.className = "adv-verdict " + (ok ? "is-success" : "is-fail");
  }

  // ---------------------------------------------------------------------
  // A d20, seen face-on.

  function makeDie(parent, label) {
    var box = h("div", { class: "adv-die" }, parent);
    var s = svg("svg", { viewBox: "0 0 100 100", "aria-hidden": "true" }, box);
    function at(deg, r) {
      var a = (deg * Math.PI) / 180;
      return [50 + r * Math.cos(a), 50 + r * Math.sin(a)];
    }
    var hex = [-90, -30, 30, 90, 150, 210].map(function (d) { return at(d, 46); });
    var tri = [-90, 30, 150].map(function (d) { return at(d, 27); });
    var edges = [
      [hex[0], tri[0]], [hex[2], tri[1]], [hex[4], tri[2]],
      [hex[1], tri[0]], [hex[1], tri[1]],
      [hex[3], tri[1]], [hex[3], tri[2]],
      [hex[5], tri[2]], [hex[5], tri[0]],
    ];
    var g = svg("g", { class: "adv-die-body" }, s);
    svg("polygon", { points: hex.join(" "), class: "adv-die-shell" }, g);
    edges.forEach(function (e) {
      svg("line", { x1: e[0][0], y1: e[0][1], x2: e[1][0], y2: e[1][1], class: "adv-die-edge" }, g);
    });
    svg("polygon", { points: tri.join(" "), class: "adv-die-face" }, g);
    var num = svg("text", { x: 50, y: 53, class: "adv-die-num" }, s, "20");
    if (label) h("span", { class: "adv-die-label" }, box, label);

    var timer = null;
    return {
      el: box,
      set: function (n) { num.textContent = n; },
      roll: function (final, done) {
        clearInterval(timer);
        if (reduceMotion) { num.textContent = final; if (done) done(); return; }
        var ticks = 0;
        box.classList.remove("is-rolling");
        void box.offsetWidth;
        box.classList.add("is-rolling");
        timer = setInterval(function () {
          ticks += 1;
          if (ticks >= 9) {
            clearInterval(timer);
            num.textContent = final;
            box.classList.remove("is-rolling");
            if (done) done();
          } else {
            num.textContent = d20();
          }
        }, 55);
      },
    };
  }

  // ---------------------------------------------------------------------
  // Figure 1: a single ability check.

  (function () {
    var el = stage("adv-check");
    if (!el) return;
    var DC = 12;
    var row = h("div", { class: "adv-check" }, el);
    var die = makeDie(row);
    var cmp = h("span", { class: "adv-cmp" }, row);
    var dc = h("span", { class: "adv-dc" }, row);
    h("small", {}, dc, "DC");
    h("b", {}, dc, DC);
    var out = h("span", { class: "adv-verdict", "aria-live": "polite" }, row);
    var btn = h("button", { type: "button", class: "adv-btn" }, el, "Roll the die");

    function show(n) {
      die.set(n);
      cmp.textContent = n >= DC ? "≥" : "<";
      verdict(out, n >= DC);
    }
    show(17);
    btn.addEventListener("click", function () {
      var n = d20();
      cmp.textContent = "?";
      out.textContent = "";
      die.roll(n, function () { show(n); });
    });
  })();

  // ---------------------------------------------------------------------
  // Figure 2: two dice, three rules, running tallies.

  (function () {
    var el = stage("adv-roller");
    if (!el) return;
    var dc = 12;
    var wins = [0, 0, 0];
    var total = 0;

    var controls = h("div", { class: "adv-controls" }, el);
    var dcLabel = h("label", { class: "adv-slider" }, controls);
    var dcText = h("span", {}, dcLabel);
    var dcInput = h("input", { type: "range", min: 2, max: 20, step: 1, value: dc }, dcLabel);
    var buttons = h("span", { class: "adv-buttons" }, controls);
    var rollBtn = h("button", { type: "button", class: "adv-btn" }, buttons, "Roll");
    var manyBtn = h("button", { type: "button", class: "adv-btn" }, buttons, "Roll 100×");
    var resetBtn = h("button", { type: "button", class: "adv-btn adv-btn-quiet" }, buttons, "Reset");

    var dice = h("div", { class: "adv-dice" }, el);
    var dieA = makeDie(dice, "first roll");
    var dieB = makeDie(dice, "second roll");

    var rules = [
      { name: "Normal", rule: "first roll only", color: INK, pick: function (a) { return a; }, p: function (p) { return p; } },
      { name: "Advantage", rule: "higher of the two", color: ADV, pick: Math.max, p: function (p) { return 1 - (1 - p) * (1 - p); } },
      { name: "Disadvantage", rule: "lower of the two", color: DIS, pick: Math.min, p: function (p) { return p * p; } },
    ];
    var table = h("div", { class: "adv-rules", "aria-live": "polite" }, el);
    rules.forEach(function (r) {
      var row = h("div", { class: "adv-rule" }, table);
      var name = h("span", { class: "adv-rule-name" }, row);
      h("i", { style: "background:" + r.color }, name);
      h("b", {}, name, r.name);
      h("small", {}, name, r.rule);
      r.value = h("span", { class: "adv-rule-value" }, row, "–");
      r.verdict = h("span", { class: "adv-verdict" }, row);
      var tally = h("span", { class: "adv-tally" }, row);
      var track = h("span", { class: "adv-track" }, tally);
      r.bar = h("i", { style: "background:" + r.color }, track);
      r.tick = h("u", {}, track);
      r.count = h("small", {}, tally);
    });

    function chance() { return (21 - dc) / 20; }

    function refresh(a, b) {
      dcText.innerHTML = "Difficulty class <b>" + dc + "</b> <small>(one-shot chance " + pct(chance()) + ")</small>";
      rules.forEach(function (r, i) {
        var expected = r.p(chance());
        r.tick.style.left = expected * 100 + "%";
        r.bar.style.width = (total ? (wins[i] / total) * 100 : 0) + "%";
        r.count.textContent = total
          ? wins[i] + " of " + total + " passed (" + pct(wins[i] / total) + ") · expected " + pct(expected)
          : "expected " + pct(expected);
        if (a == null) {
          r.value.textContent = "–";
          r.verdict.textContent = "";
        } else {
          var v = r.pick(a, b);
          r.value.textContent = v;
          verdict(r.verdict, v >= dc);
        }
      });
    }

    function throwDice() {
      var a = d20(), b = d20();
      total += 1;
      rules.forEach(function (r, i) { if (r.pick(a, b) >= dc) wins[i] += 1; });
      return [a, b];
    }

    function reset() {
      wins = [0, 0, 0];
      total = 0;
      dieA.set("?");
      dieB.set("?");
      refresh(null, null);
    }

    rollBtn.addEventListener("click", function () {
      var r = throwDice();
      dieA.roll(r[0]);
      dieB.roll(r[1], function () { refresh(r[0], r[1]); });
    });
    manyBtn.addEventListener("click", function () {
      var r;
      for (var i = 0; i < 100; i++) r = throwDice();
      dieA.set(r[0]);
      dieB.set(r[1]);
      refresh(r[0], r[1]);
    });
    resetBtn.addEventListener("click", reset);
    dcInput.addEventListener("input", function () {
      dc = +dcInput.value;
      reset();
    });
    reset();
  })();

  // ---------------------------------------------------------------------
  // Figure 3: every pair of rolls on a 20×20 grid.

  (function () {
    var el = stage("adv-grid");
    if (!el) return;
    var dc = 12;
    var label = h("label", { class: "adv-slider" }, el);
    var text = h("span", {}, label);
    var input = h("input", { type: "range", min: 1, max: 20, step: 1, value: dc }, label);

    var M = 34, C = 19, S = M + C * 20 + 8;
    var s = svg("svg", { viewBox: "0 0 " + S + " " + S, class: "adv-grid-svg", role: "img" }, el);
    var cells = [];
    for (var a = 1; a <= 20; a++) {
      for (var b = 1; b <= 20; b++) {
        cells.push({
          a: a, b: b,
          el: svg("rect", {
            x: M + (a - 1) * C + 1, y: 8 + (20 - b) * C + 1,
            width: C - 2, height: C - 2, rx: 1.5,
          }, s),
        });
      }
    }
    [1, 5, 10, 15, 20].forEach(function (n) {
      svg("text", { x: M + (n - 0.5) * C, y: 8 + 20 * C + 14, class: "adv-tick", "text-anchor": "middle" }, s, n);
      svg("text", { x: M - 6, y: 8 + (20.5 - n) * C + 4, class: "adv-tick", "text-anchor": "end" }, s, n);
    });
    svg("text", { x: M + 10 * C, y: S - 2, class: "adv-axis", "text-anchor": "middle" }, s, "first roll");
    svg("text", { x: 10, y: 8 + 10 * C, class: "adv-axis", "text-anchor": "middle", transform: "rotate(-90 10 " + (8 + 10 * C) + ")" }, s, "second roll");

    var legend = h("div", { class: "adv-legend adv-legend-stack", "aria-live": "polite" }, el);
    var keys = ["both", "one", "none"].map(function (k) {
      var item = h("span", {}, legend);
      h("i", { class: "adv-cell-" + k }, item);
      return h("span", {}, item);
    });

    function update() {
      var n = 21 - dc;
      var both = n * n, none = (dc - 1) * (dc - 1), one = 400 - both - none;
      text.innerHTML = "Difficulty class <b>" + dc + "</b> <small>(one-shot chance " + pct(n / 20) + ")</small>";
      cells.forEach(function (c) {
        var k = (c.a >= dc ? 1 : 0) + (c.b >= dc ? 1 : 0);
        c.el.setAttribute("class", "adv-cell-" + ["none", "one", "both"][k]);
      });
      keys[0].innerHTML = "<b>Both rolls pass</b>: " + both + " of 400 (" + pct(both / 400) + "). You succeed even with disadvantage.";
      keys[1].innerHTML = "<b>One roll passes</b>: " + one + " of 400 (" + pct(one / 400) + "). You succeed only with advantage.";
      keys[2].innerHTML = "<b>Both rolls fail</b>: " + none + " of 400 (" + pct(none / 400) + "). You fail even with advantage.";
      s.setAttribute("aria-label", "A 20 by 20 grid of roll pairs for difficulty class " + dc + ": both rolls pass in " + both +
        " cells, exactly one passes in " + one + ", and both fail in " + none + ".");
    }
    input.addEventListener("input", function () { dc = +input.value; update(); });
    update();
  })();

  // ---------------------------------------------------------------------
  // Line charts.

  function chart(id, cfg) {
    var el = stage(id);
    if (!el) return null;
    var fig = el.parentNode;

    if (cfg.series.length > 1) {
      var legend = h("div", { class: "adv-legend" }, el);
      cfg.series.forEach(function (sr) {
        var item = h("span", {}, legend);
        h("i", { style: "background:" + sr.color }, item);
        h("span", {}, item, sr.name);
      });
    }
    var plot = h("div", { class: "adv-plot" }, el);
    var tip = h("div", { class: "adv-tip" }, plot);
    tip.hidden = true;
    if (cfg.tipBottom) tip.classList.add("is-bottom");
    var x0 = cfg.x[0], x1 = cfg.x[1], y0 = cfg.y[0], y1 = cfg.y[1];
    var lastW = 0, sx, sy, cursor, dots, root, pinned = null;

    function render() {
      var W = Math.round(plot.clientWidth);
      if (!W || W === lastW) return;
      lastW = W;
      if (root) plot.removeChild(root);
      var H = Math.round(W * cfg.aspect);
      var m = { l: 46, r: 18, t: 16, b: 44 };
      sx = function (p) { return m.l + ((p - x0) / (x1 - x0)) * (W - m.l - m.r); };
      sy = function (v) { return H - m.b - ((v - y0) / (y1 - y0)) * (H - m.t - m.b); };
      root = svg("svg", { width: W, height: H, viewBox: "0 0 " + W + " " + H, role: "img", "aria-label": cfg.alt });
      plot.insertBefore(root, tip);

      cfg.yTicks.forEach(function (v) {
        if (v !== y0) svg("line", { x1: m.l, x2: W - m.r, y1: sy(v), y2: sy(v), class: "adv-gridline" }, root);
        svg("text", { x: m.l - 8, y: sy(v) + 4, class: "adv-tick", "text-anchor": "end" }, root, cfg.yFmt(v));
      });
      svg("line", { x1: m.l, x2: W - m.r, y1: sy(y0), y2: sy(y0), class: "adv-base" }, root);
      cfg.xTicks.forEach(function (p) {
        svg("line", { x1: sx(p), x2: sx(p), y1: H - m.b, y2: H - m.b + 5, class: "adv-base" }, root);
        svg("text", { x: sx(p), y: H - m.b + 19, class: "adv-tick", "text-anchor": "middle" }, root, pct(p));
      });
      svg("text", { x: (m.l + W - m.r) / 2, y: H - 6, class: "adv-axis", "text-anchor": "middle" }, root, "one-shot chance of success, p");

      cursor = svg("line", { y1: m.t, y2: H - m.b, class: "adv-cursor", visibility: "hidden" }, root);
      var N = 160;
      function points(f) {
        var out = [];
        for (var i = 0; i <= N; i++) {
          var p = x0 + ((x1 - x0) * i) / N;
          out.push([sx(p).toFixed(1), sy(Math.min(y1, Math.max(y0, f(p)))).toFixed(1)]);
        }
        return out;
      }
      (cfg.fills || []).forEach(function (fl, i) {
        var top = points(fl.a), bottom = points(fl.b).reverse();
        svg("polygon", { points: top.concat(bottom).join(" "), fill: fl.color, class: "adv-fill", style: "transition-delay:" + (0.9 + i * 0.5) + "s" }, root);
      });
      cfg.series.forEach(function (sr, i) {
        var delay = (cfg.stagger ? i * 0.6 : 0) + "s";
        svg("path", {
          d: "M" + points(sr.f).join("L"), stroke: sr.color, pathLength: 1,
          class: "adv-line" + (sr.quiet ? " is-quiet" : ""), style: "transition-delay:" + delay,
        }, root);
        if (sr.label) {
          svg("text", {
            x: sx(sr.label.p) + (sr.label.dx || 0), y: sy(sr.f(sr.label.p)) + (sr.label.dy || 0),
            class: "adv-label", "text-anchor": sr.label.anchor || "start",
            style: "transition-delay:" + (0.8 + (cfg.stagger ? i * 0.6 : 0)) + "s",
          }, root, sr.label.text || sr.name);
        }
      });

      dots = cfg.series.map(function (sr) {
        return svg("circle", { r: 5, fill: sr.color, class: "adv-dot", visibility: "hidden" }, root);
      });
      if (pinned != null) place(pinned);
    }

    function place(p) {
      cursor.setAttribute("x1", sx(p));
      cursor.setAttribute("x2", sx(p));
      cursor.setAttribute("visibility", "visible");
      cfg.series.forEach(function (sr, i) {
        dots[i].setAttribute("cx", sx(p));
        dots[i].setAttribute("cy", sy(Math.min(y1, sr.f(p))));
        dots[i].setAttribute("visibility", "visible");
      });
    }

    function hide() {
      tip.hidden = true;
      if (pinned != null) return place(pinned);
      cursor.setAttribute("visibility", "hidden");
      dots.forEach(function (d) { d.setAttribute("visibility", "hidden"); });
    }

    function pointer(e) {
      var box = plot.getBoundingClientRect();
      var px = e.clientX - box.left;
      var step = cfg.snap || 0.01;
      var p = x0 + ((px - sx(x0)) / (sx(x1) - sx(x0))) * (x1 - x0);
      p = Math.round(Math.min(x1, Math.max(x0, p)) / step) * step;
      if (cfg.onPick) { cfg.onPick(p); return; }
      place(p);
      tip.innerHTML = "";
      h("b", {}, tip, "p = " + pct(p));
      cfg.series.forEach(function (sr) {
        var row = h("span", {}, tip);
        h("i", { style: "background:" + sr.color }, row);
        h("span", {}, row, sr.name);
        h("em", {}, row, cfg.fmt(sr.f(p)));
      });
      tip.hidden = false;
      var w = tip.offsetWidth, right = sx(p) + 14;
      tip.style.left = (right + w <= box.width ? right : Math.max(0, sx(p) - 14 - w)) + "px";
    }

    plot.addEventListener("pointermove", pointer);
    plot.addEventListener("pointerdown", pointer);
    plot.addEventListener("pointerleave", hide);

    render();
    if (window.ResizeObserver) new ResizeObserver(render).observe(plot);
    else window.addEventListener("resize", render);

    // Draw the lines when the figure scrolls into view.
    if (reduceMotion || !window.IntersectionObserver) {
      fig.classList.add("is-drawn");
    } else {
      var io = new IntersectionObserver(function (entries) {
        if (entries[0].isIntersecting) { fig.classList.add("is-drawn"); io.disconnect(); }
      }, { threshold: 0.45 });
      io.observe(plot);
      var replay = h("button", { type: "button", class: "adv-replay" }, el, "Replay");
      replay.addEventListener("click", function () {
        fig.classList.add("is-reset");
        fig.classList.remove("is-drawn");
        void fig.offsetWidth;
        fig.classList.remove("is-reset");
        fig.classList.add("is-drawn");
      });
    }

    return {
      el: el,
      pin: function (p) { pinned = p; if (cursor) place(p); },
    };
  }

  var normal = { name: "Normal", color: INK, f: function (p) { return p; } };
  var adv = { name: "Advantage", color: ADV, f: function (p) { return 1 - (1 - p) * (1 - p); } };
  var dis = { name: "Disadvantage", color: DIS, f: function (p) { return p * p; } };
  function withLabel(sr, label, extra) {
    var out = {};
    for (var k in sr) out[k] = sr[k];
    for (var e in extra) out[e] = extra[e];
    out.label = label;
    return out;
  }

  var prob = {
    x: [0, 1], y: [0, 1], aspect: 0.82,
    xTicks: [0, 0.25, 0.5, 0.75, 1], yTicks: [0, 0.25, 0.5, 0.75, 1],
    yFmt: pct, fmt: pct, stagger: true, tipBottom: true,
  };
  function probChart(id, alt, series, fills) {
    var cfg = {};
    for (var k in prob) cfg[k] = prob[k];
    cfg.alt = alt;
    cfg.series = series;
    cfg.fills = fills;
    return chart(id, cfg);
  }

  var nLabel = { p: 0.45, dx: 8, dy: 15, text: "normal" };
  var aLabel = { p: 0.3, dx: -10, dy: -8, anchor: "end", text: "advantage" };
  var dLabel = { p: 0.62, dx: 12, dy: 10, text: "disadvantage" };

  probChart("adv-prob-1", "Chance of success against the one-shot chance p: a straight diagonal line.",
    [withLabel(normal, { p: 0.5, dx: 10, dy: 16, text: "normal" })]);
  probChart("adv-prob-2", "Chance of success with advantage, 2p minus p squared, bows above the diagonal.",
    [withLabel(normal, nLabel, { quiet: true }), withLabel(adv, aLabel)],
    [{ a: adv.f, b: normal.f, color: ADV }]);
  probChart("adv-prob-3", "Chance of success with disadvantage, p squared, bows below the diagonal; advantage bows above it.",
    [withLabel(normal, nLabel, { quiet: true }), withLabel(adv, aLabel), withLabel(dis, dLabel)],
    [{ a: adv.f, b: normal.f, color: ADV }, { a: normal.f, b: dis.f, color: DIS }]);

  // Relative effects. p starts at 1 in 20, the worst odds a d20 offers.
  var upside = { name: "Advantage", color: ADV, f: function (p) { return 2 - p; } };
  var downside = { name: "Disadvantage", color: DIS, f: function (p) { return 1 / p; } };
  var relTicks = [0.05, 0.25, 0.5, 0.75, 1];

  chart("adv-upside", {
    alt: "How many times likelier success is with advantage: a straight line falling from just under 2 at p = 5% to 1 at p = 100%.",
    x: [0.05, 1], y: [1, 2], aspect: 0.6, xTicks: relTicks, yTicks: [1, 1.25, 1.5, 1.75, 2],
    yFmt: times, fmt: times,
    series: [withLabel(upside, { p: 0.5, dx: 8, dy: -10, text: "2 − p" })],
  });
  chart("adv-downside", {
    alt: "How many times less likely success is with disadvantage: one over p, falling steeply from 20 at p = 5% to 1 at p = 100%.",
    x: [0.05, 1], y: [0, 20], aspect: 0.82, xTicks: relTicks, yTicks: [1, 5, 10, 15, 20],
    yFmt: times, fmt: times,
    series: [withLabel(downside, { p: 0.15, dx: 12, dy: 0, text: "1 / p" })],
  });

  (function () {
    var slider, readout;
    var both = chart("adv-both", {
      alt: "Both relative effects on one scale: the advantage boost stays between 1 and 2 while the disadvantage penalty climbs to 20.",
      x: [0.05, 1], y: [0, 20], aspect: 0.82, xTicks: relTicks, yTicks: [1, 2, 5, 10, 15, 20],
      yFmt: times, fmt: times, stagger: true, snap: 0.05,
      series: [
        withLabel(upside, { p: 0.6, dx: 0, dy: 19, anchor: "middle", text: "advantage boost" }),
        withLabel(downside, { p: 0.15, dx: 12, dy: 0, text: "disadvantage penalty" }),
      ],
      onPick: function (p) { set(p); },
    });
    if (!both) return;
    var label = h("label", { class: "adv-slider" }, both.el);
    var text = h("span", {}, label);
    slider = h("input", { type: "range", min: 1, max: 20, step: 1, value: 5 }, label);
    readout = h("p", { class: "adv-readout", "aria-live": "polite" }, both.el);

    function set(p) {
      var n = Math.round(p * 20);
      p = n / 20;
      slider.value = n;
      var need = 21 - n;
      text.innerHTML = "One-shot chance <b>" + pct(p) + "</b> <small>(" +
        (need === 1 ? "any roll passes" : need === 20 ? "only a natural 20 passes" : "you need " + need + " or higher") + ")</small>";
      readout.innerHTML =
        n === 20
          ? "<span>Success is certain, so neither rule changes anything.</span>"
          : "<span><i style=\"background:" + ADV + "\"></i><span>Advantage makes success <b>" + times(2 - p) + "</b> as likely.</span></span>" +
            "<span><i style=\"background:" + DIS + "\"></i><span>Disadvantage makes it <b>" + times(1 / p) + "</b> less likely.</span></span>";
      both.pin(p);
    }
    slider.addEventListener("input", function () { set(slider.value / 20); });
    set(0.25);
  })();
})();
