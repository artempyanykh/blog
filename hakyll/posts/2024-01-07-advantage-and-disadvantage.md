---
title: Advantage and disadvantage
category: probability
---

<style>
.adv-fig { --ink: #1a1a1a; --muted: #6b6b6b; --rule: #d9d9d9; --adv: #0b8a73; --dis: #cc4125;
  margin: 3.2rem auto 3.6rem; max-width: 54rem; padding: 0; text-align: left; hyphens: none; -webkit-hyphens: none;
  font-family: "Source Sans Pro", "Source Sans 3", -apple-system, "Helvetica Neue", Arial, sans-serif; font-size: 1.5rem; line-height: 1.35; color: var(--ink); }
.adv-fig.adv-wide { max-width: none; }
.adv-fig figcaption { margin-top: 1.4rem; padding-top: 0.9rem; border-top: 0.1rem solid var(--rule); text-align: center; font: italic 1.4rem/1.45 "Droid Serif", Georgia, serif; color: #444; }
.adv-stage { position: relative; border-top: 0.2rem solid var(--ink); padding-top: 1.6rem; }
.adv-fig small { color: var(--muted); font-size: 1.3rem; }
.adv-fig b { font-weight: 600; }

.adv-btn { font: inherit; font-size: 1.3rem; font-weight: 600; letter-spacing: 0.08em; text-transform: uppercase; padding: 0.6rem 1.4rem; border: 0.1rem solid var(--ink); border-radius: 0; background: var(--ink); color: #fff; cursor: pointer; }
.adv-btn:hover { background: #fff; color: var(--ink); }
.adv-btn-quiet { background: #fff; color: var(--ink); border-color: #999; }
.adv-btn-quiet:hover { border-color: var(--ink); }
.adv-btn:focus-visible, .adv-replay:focus-visible { outline: 0.2rem solid var(--adv); outline-offset: 0.2rem; }

.adv-die { display: inline-flex; flex-direction: column; align-items: center; gap: 0.4rem; }
.adv-die svg { width: 9.6rem; height: 9.6rem; overflow: visible; }
.adv-die-shell { fill: #fff; stroke: var(--ink); stroke-width: 2.4; stroke-linejoin: round; }
.adv-die-edge { stroke: var(--ink); stroke-width: 1.1; stroke-linecap: round; }
.adv-die-face { fill: #f3f1ec; stroke: var(--ink); stroke-width: 1.6; stroke-linejoin: round; }
.adv-die-num { font: 700 20px "Droid Serif", Georgia, serif; text-anchor: middle; dominant-baseline: middle; fill: var(--ink); font-variant-numeric: tabular-nums; }
.adv-die-label { font-size: 1.2rem; letter-spacing: 0.08em; text-transform: uppercase; color: var(--muted); }
.adv-die-body { transform-origin: 50px 50px; }
.adv-die.is-rolling .adv-die-body { animation: adv-tumble 0.5s cubic-bezier(.3,.6,.4,1); }
@keyframes adv-tumble { from { transform: rotate(-200deg) scale(0.86); } to { transform: rotate(0) scale(1); } }

.adv-check { display: flex; align-items: center; justify-content: center; gap: 2.4rem; margin-bottom: 1.6rem; }
.adv-cmp { font: 3rem "Droid Serif", Georgia, serif; color: var(--muted); min-width: 2rem; text-align: center; }
.adv-dc { display: flex; flex-direction: column; align-items: center; line-height: 1; }
.adv-dc small { letter-spacing: 0.1em; }
.adv-dc b { font: 700 3.6rem "Droid Serif", Georgia, serif; }
.adv-verdict { font-weight: 600; white-space: nowrap; min-width: 9rem; }
.adv-verdict.is-fail { color: var(--muted); font-weight: 400; }
.adv-check .adv-verdict { font-size: 2rem; }
#adv-check .adv-stage { text-align: center; }

.adv-controls { display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 1.2rem 2.4rem; }
.adv-buttons { display: flex; flex-wrap: wrap; gap: 0.8rem; }
.adv-slider { display: flex; flex-direction: column; gap: 0.4rem; flex: 1 1 22rem; max-width: 34rem; }
.adv-slider input { width: 100%; margin: 0; accent-color: var(--ink); }
.adv-dice { display: flex; justify-content: center; gap: 4rem; margin: 2rem 0 1.2rem; }
.adv-rule { display: grid; grid-template-columns: 17rem 3.2rem 9.5rem 1fr; align-items: center; gap: 1.2rem; padding: 0.9rem 0; border-top: 0.1rem solid var(--rule); }
.adv-rule-name { display: grid; grid-template-columns: auto 1fr; column-gap: 0.8rem; align-items: center; }
.adv-rule-name i, .adv-legend i, .adv-tip i, .adv-readout i { display: inline-block; width: 1rem; height: 1rem; border-radius: 50%; flex: none; }
.adv-rule-name small { grid-column: 2; }
.adv-rule-value { font: 700 2.2rem "Droid Serif", Georgia, serif; text-align: right; font-variant-numeric: tabular-nums; }
.adv-tally { display: flex; flex-direction: column; gap: 0.5rem; min-width: 0; }
.adv-track { position: relative; display: block; height: 1rem; background: #efefef; }
.adv-track i { position: absolute; left: 0; top: 0; bottom: 0; width: 0; border-radius: 0 0.4rem 0.4rem 0; transition: width 0.35s ease; }
.adv-track u { position: absolute; top: -0.4rem; bottom: -0.4rem; width: 0.2rem; margin-left: -0.1rem; background: var(--ink); box-shadow: 0 0 0 0.2rem #fff; transition: left 0.3s ease; }
.adv-tally small { font-variant-numeric: tabular-nums; }

.adv-grid-svg { display: block; width: 100%; max-width: 44rem; margin: 1.4rem auto 0.8rem; }
#adv-grid .adv-slider { margin: 0 auto; }
.adv-grid-svg rect { transition: fill 0.25s ease; }
rect.adv-cell-none { fill: #ececec; }
rect.adv-cell-one { fill: #8fd0c2; }
rect.adv-cell-both { fill: #0b6f5d; }
i.adv-cell-none { background: #ececec; }
i.adv-cell-one { background: #8fd0c2; }
i.adv-cell-both { background: #0b6f5d; }

.adv-legend { display: flex; flex-wrap: wrap; gap: 0.4rem 2rem; margin-bottom: 0.8rem; font-size: 1.4rem; }
.adv-legend > span { display: flex; align-items: baseline; gap: 0.7rem; }
.adv-legend-stack { flex-direction: column; margin: 0.6rem auto 0; max-width: 44rem; }
.adv-legend-stack i { border-radius: 0.2rem; position: relative; top: 0.1rem; }

.adv-plot { position: relative; touch-action: pan-y; cursor: crosshair; }
.adv-plot svg { display: block; overflow: visible; }
.adv-gridline { stroke: #e6e6e6; stroke-width: 1; }
.adv-base { stroke: #8a8a8a; stroke-width: 1; }
.adv-tick { font-size: 12.5px; fill: var(--muted); font-variant-numeric: tabular-nums; }
.adv-axis { font-size: 13px; fill: #444; font-style: italic; font-family: "Droid Serif", Georgia, serif; }
.adv-label { font-size: 14px; fill: var(--ink); font-style: italic; font-family: "Droid Serif", Georgia, serif; opacity: 0; transition: opacity 0.5s ease; paint-order: stroke; stroke: #fff; stroke-width: 4px; stroke-linejoin: round; }
.adv-line { fill: none; stroke-width: 2.4; stroke-linecap: round; stroke-linejoin: round; stroke-dasharray: 1; stroke-dashoffset: 1; transition: stroke-dashoffset 1.1s cubic-bezier(.45,.05,.3,1); }
.adv-line.is-quiet { stroke-width: 1.4; }
.adv-fill { opacity: 0; transition: opacity 0.7s ease; }
.is-drawn .adv-line { stroke-dashoffset: 0; }
.is-drawn .adv-label { opacity: 1; }
.is-drawn .adv-fill { opacity: 0.12; }
.is-reset .adv-line, .is-reset .adv-label, .is-reset .adv-fill { transition: none !important; }
.adv-cursor { stroke: #8a8a8a; stroke-width: 1; }
.adv-dot { stroke: #fff; stroke-width: 2; }
.adv-tip { position: absolute; top: 0.4rem; display: grid; gap: 0.2rem; padding: 0.7rem 1rem; background: #fff; border: 0.1rem solid var(--ink); font-size: 1.3rem; white-space: nowrap; pointer-events: none; z-index: 2; }
.adv-tip[hidden] { display: none; }
.adv-tip.is-bottom { top: auto; bottom: 5.6rem; }
.adv-tip > span { display: flex; align-items: center; gap: 0.6rem; }
.adv-tip em { margin-left: auto; padding-left: 1.4rem; font-style: normal; font-weight: 600; font-variant-numeric: tabular-nums; }
.adv-replay { position: absolute; top: 0.5rem; right: 0; font: inherit; font-size: 1.1rem; letter-spacing: 0.1em; text-transform: uppercase; color: var(--muted); background: none; border: 0; padding: 0.2rem 0; cursor: pointer; }
.adv-replay:hover { color: var(--ink); }
#adv-both .adv-slider { margin: 1.2rem auto 0; }
.adv-readout { display: grid; gap: 0.3rem; max-width: 34rem; margin: 1rem auto 0 !important; font-size: 1.6rem; }
.adv-readout span { display: flex; align-items: baseline; gap: 0.7rem; }
.adv-readout b { font-variant-numeric: tabular-nums; }

@media (max-width: 600px) {
  .adv-die svg { width: 7.6rem; height: 7.6rem; }
  .adv-check { gap: 1.2rem; }
  .adv-check .adv-verdict { font-size: 1.7rem; min-width: 0; }
  .adv-dice { gap: 2.4rem; }
  .adv-rule { grid-template-columns: 1fr auto auto; }
  .adv-tally { grid-column: 1 / -1; }
  .adv-label { font-size: 12.5px; }
}
@media (prefers-reduced-motion: reduce) {
  .adv-line, .adv-label, .adv-fill, .adv-track i, .adv-track u, .adv-grid-svg rect { transition: none; }
}
@media print { .adv-btn, .adv-replay, .adv-slider input { display: none; } }
</style>

Let's talk Dungeons & Dragons!
I've been spending a bit of time with Baldur's Gate 3, rolling dice, passing and failing checks.
Usually, to do an **ability check** you roll a 20-sided die (`d20`), compare what you rolled with a _difficulty class_ (DC) of the check, and if it's greater than or equal to the DC --- you succeed the check, otherwise you fail.

<figure class="adv-fig" id="adv-check">
<figcaption>An ability check against a difficulty class of 12. Roll the die to try your luck.</figcaption>
</figure>

But what if you roll the die **two** times and then pick either the higher or the lower number?
This is called respectively an **advantage** and **disadvantage** in D&D.
It feels that the effects of advantage and disadvantage on the chance of success should be similar.
Yet, it couldn't be further from the truth!

<script src="/scripts/advantage.js" defer></script>

<!--more-->

<figure class="adv-fig adv-wide" id="adv-roller">
<figcaption>Two dice, three rules. Advantage keeps the higher roll and disadvantage the lower. The tick on each bar marks the expected share of passed checks.</figcaption>
</figure>

## Probabilities

Let's abstract from a physical die and imagine that a one-shot chance of succeeding a check is $p \in [0,1]$. In other words, $\mathbb{P}(\mathrm{success})_\mathrm{default}=p$ which gives us a nice straight-line chart.

<figure class="adv-fig" id="adv-prob-1">
<figcaption>A plain roll: the chance of success is the one-shot chance itself.</figcaption>
</figure>

Now, let's consider what happens when we add the **advantage**. You fail a check _with advantage_ when you fail your one-shot checks both times. Success is a complementary event, which means that

$$
\mathbb{P}(\mathrm{success})_\mathrm{adv} = 1 - (1 - p)^2 = 2p - p^2
$$

Since $p \geq p^2$ when $p \in [0,1]$, you get a nice boost to your chance of success compared to the one-shot probability $p$.
This can be illustrated with the following chart:

<figure class="adv-fig" id="adv-prob-2">
<figcaption>With advantage. The shaded band is the boost over a plain roll.</figcaption>
</figure>

Finally, when it comes to **disadvantage**, you succeed only when you succeed both your one-shot checks which gives us:

$$
\mathbb{P}(\mathrm{success})_\mathrm{dis} = p^2
$$

Both formulas can be read off a picture. Lay out every pair of rolls as a cell in a $20 \times 20$ grid:

<figure class="adv-fig" id="adv-grid">
<figcaption>All 400 equally likely pairs of rolls. Advantage succeeds everywhere except the bottom-left square; disadvantage succeeds only in the top-right one.</figcaption>
</figure>

<figure class="adv-fig" id="adv-prob-3">
<figcaption>With disadvantage added. Point at the chart to read the three values for any <em>p</em>.</figcaption>
</figure>

The charts for **advantage** and **disadvantage** look _somewhat_ symmetrical.
What the fuss is about?

## Relative effect

Things start to get interesting when we look at the *relative* effects of advantage and disadvantage[^p0].

First, let's look at the change in the chance of success relative to the *one-shot* chance of success:

$$
\mathbb{P}(\mathrm{success})_\mathrm{adv} / p = 2 - p
$$

The improvement that comes from the *advantage* is clamped between $1$ and $2$, which is a nice bump but nothing extraodinary.
Exactly, as you would expect from a mature game system.

<figure class="adv-fig" id="adv-upside">
<figcaption>How many times likelier you are to succeed with advantage than with a plain roll.</figcaption>
</figure>

Now, let's look at the effect of the disadvantage, in particular at *how much worse things get with disadvantage compared to the one-shot probability*.

$$
p / \mathbb{P}(\mathrm{success})_\mathrm{dis} = p / p^2 = 1/p
$$

Just by looking at this formula, it's clear that things are not looking good. And even more so the smaller $p$ is!

<figure class="adv-fig" id="adv-downside">
<figcaption>How many times less likely you are to succeed with disadvantage than with a plain roll.</figcaption>
</figure>

Plotting these charts side-by-side, there's much less symmetry than originally anticipated:

<figure class="adv-fig" id="adv-both">
<figcaption>Both effects on the same scale. Drag the slider, or point at the chart, to pick a one-shot chance.</figcaption>
</figure>

## Conclusion

In the best/worst-case scenario, when a one-shot chance of success is $1$ out of $20$, having **advantage** would *almost* double your chances, but with **disadvantage** you'd be $20$ times less likely to succeed!
Overall, **disadvantage** has a disproportionally large impact on the odds of success compared to the effect of **advantage**.
This is true for the whole range of one-shot probabilities $p \in (0, 1)$, with the gap becoming visible at $p$ around $\frac{3}{4}$ and apparent at $p \leq \frac{1}{2}$.

This is an interesting asymmetry in what --- at first glance --- supposed to be a symmetric game mechanics.
I'm not sure if it's particularly useful outside of the world of Dungeons & Dragons, but the next time I play Baldur's Gate 3, I'll be more serious about picking *disadvantage*-inducing spells to debuff enemies rather than just throwing fireballs at them.

---
---

[^p0]: Just don't mind the case when $p = 0$ which is not particularly interesting but would complicate the formulas.
