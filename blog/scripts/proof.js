// Step-through Coq proofs for the Law of Excluded Middle post. Each figure
// replaces the annotated code block that precedes it; without JavaScript the
// original block stays and the figure remains hidden.
(function () {
  "use strict";

  var PROOFS = {
    or_impl: {
      head: ["Lemma or_impl: forall A B C: Prop,", "    ((A \\/ B) -> C) -> (A -> C).", "Proof."],
      start: {
        hyps: [],
        goal: "forall A B C : Prop, (A \\/ B -> C) -> A -> C",
        note: "This is the default state of the proof. To actually get anything done we need to introduce the propositions and premises into the scope using the intros command.",
      },
      steps: [
        {
          tactic: "intros A B C H_or H_A.",
          hyps: ["A, B, C : Prop", "H_or : A \\/ B -> C", "H_A : A"],
          goal: "C",
          note: "The goal has changed: now we need to prove C using the hypotheses in scope. There is a single way to prove C, and it is by proving A \\/ B and using H_or. Since we have a proof of A in the form of H_A, we can prove A \\/ B with the or_introl constructor.",
        },
        {
          tactic: "pose (Pf_or := or_introl H_A: A \\/ B).",
          hyps: ["A, B, C : Prop", "H_or : A \\/ B -> C", "H_A : A", "Pf_or := (or_introl H_A : A \\/ B) : A \\/ B"],
          goal: "C",
          note: "The resulting term is named Pf_or. Now we can prove C from Pf_or and H_or by modus ponens.",
        },
        {
          tactic: "apply H_or in Pf_or as Pf.",
          hyps: ["A, B, C : Prop", "H_or : A \\/ B -> C", "H_A : A", "Pf_or := (or_introl H_A : A \\/ B) : A \\/ B", "Pf : C"],
          goal: "C",
          note: "A proof of C is now in scope, and it is exactly what the goal asks for.",
        },
        { tactic: "exact Pf.", hyps: [], goal: null, note: "No more goals. The lemma is proved." },
      ],
    },
    lem: {
      head: ["Theorem not_refuting_LEM: forall (A: Prop), ~~(A \\/ ~A).", "Proof."],
      start: {
        hyps: [],
        goal: "forall A : Prop, ~ ~ (A \\/ ~ A)",
        note: "The theorem as stated. First, bring A into scope.",
      },
      steps: [
        {
          tactic: "intro A.",
          hyps: ["A : Prop"],
          goal: "~ ~ (A \\/ ~ A)",
          note: "We cannot do anything with negation as it is. To proceed we need to unfold it, according to the definition.",
        },
        {
          tactic: "unfold not.",
          hyps: ["A : Prop"],
          goal: "(A \\/ (A -> False) -> False) -> False",
          note: "Now we can bring the left-hand side of the implication into scope.",
        },
        {
          tactic: "intro H_refuteLEM.",
          hyps: ["A : Prop", "H_refuteLEM : A \\/ (A -> False) -> False"],
          goal: "False",
          note: "We can further break H_refuteLEM down into two pieces using the or_implr lemma and the destruct tactic.",
        },
        {
          tactic: "apply or_implr in H_refuteLEM.",
          hyps: ["A : Prop", "H_refuteLEM : (A -> False) /\\ ((A -> False) -> False)"],
          goal: "False",
          note: "The hypothesis is now a conjunction, which destruct can split into its two sides.",
        },
        {
          tactic: "destruct H_refuteLEM as [H_refuteA H_refuteNotA].",
          hyps: ["A : Prop", "H_refuteA : A -> False", "H_refuteNotA : (A -> False) -> False"],
          goal: "False",
          note: "Here we can use H_refuteA to prove the right-hand side of H_refuteNotA.",
        },
        {
          tactic: "apply H_refuteNotA in H_refuteA as Pf_False.",
          hyps: ["A : Prop", "H_refuteA : A -> False", "Pf_False : False", "H_refuteNotA : (A -> False) -> False"],
          goal: "False",
          note: "We have a proof of False in scope, which is the goal.",
        },
        { tactic: "exact Pf_False.", hyps: [], goal: null, note: "No more goals. Intuitionistic logic does not refute the Law of Excluded Middle." },
      ],
    },
  };

  function h(tag, attrs, parent, text) {
    var el = document.createElement(tag);
    for (var k in attrs) el.setAttribute(k, attrs[k]);
    if (text != null) el.textContent = text;
    if (parent) parent.appendChild(el);
    return el;
  }

  [].forEach.call(document.querySelectorAll(".proof-fig"), function (fig) {
    var proof = PROOFS[fig.getAttribute("data-proof")];
    if (!proof) return;
    var prev = fig.previousElementSibling;
    if (prev && prev.classList.contains("sourceCode")) prev.hidden = true;
    fig.hidden = false;

    var body = fig.querySelector(".fig-body");
    var grid = h("div", { class: "proof" }, body);
    var left = h("div", {}, grid);
    h("h4", {}, left, "Proof script");
    var script = h("ol", { class: "proof-script fig-mono" }, left);
    proof.head.forEach(function (line) { h("li", { class: "is-fixed" }, script, line); });
    var lines = proof.steps.map(function (st, i) {
      var li = h("li", {}, script, "  " + st.tactic);
      li.addEventListener("click", function () { go(i + 1); });
      return li;
    });
    var qed = h("li", { class: "is-fixed" }, script, "Qed.");

    var right = h("div", {}, grid);
    h("h4", {}, right, "Proof state");
    var state = h("div", { class: "proof-state fig-mono", "aria-live": "polite" }, right);
    var note = h("p", { class: "proof-note" }, grid);
    var controls = h("div", { class: "fig-controls" }, grid);
    var back = h("button", { type: "button", class: "fig-btn is-quiet" }, controls, "Back");
    var next = h("button", { type: "button", class: "fig-btn" }, controls, "Step");
    var reset = h("button", { type: "button", class: "fig-btn is-quiet" }, controls, "Reset");
    var status = h("span", { class: "fig-status" }, controls);
    var at = 0;

    function go(n) {
      at = Math.max(0, Math.min(proof.steps.length, n));
      var cur = at === 0 ? proof.start : proof.steps[at - 1];
      var before = at === 0 ? null : at === 1 ? proof.start : proof.steps[at - 2];
      lines.forEach(function (li, i) {
        li.classList.toggle("is-done", i < at - 1);
        li.classList.toggle("is-current", i === at - 1);
      });
      qed.style.color = cur.goal == null ? "" : "var(--muted)";
      state.innerHTML = "";
      if (cur.goal == null) {
        h("div", { class: "proof-goal is-qed" }, state, "No more goals.");
      } else {
        var list = h("ol", {}, state);
        cur.hyps.forEach(function (hyp) {
          var li = h("li", {}, list, hyp);
          if (before && before.hyps.indexOf(hyp) < 0) li.classList.add("is-new");
        });
        h("div", { class: "proof-rule" }, state);
        var goal = h("div", { class: "proof-goal" }, state, cur.goal);
        if (before && before.goal !== cur.goal) goal.classList.add("is-new");
      }
      note.textContent = cur.note;
      back.disabled = at === 0;
      next.disabled = at === proof.steps.length;
      status.textContent = "Step " + at + " of " + proof.steps.length;
    }
    back.addEventListener("click", function () { go(at - 1); });
    next.addEventListener("click", function () { go(at + 1); });
    reset.addEventListener("click", function () { go(0); });
    go(0);
  });
})();
