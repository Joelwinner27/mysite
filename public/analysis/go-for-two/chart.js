// Interactive chart for /analysis/go-for-two/. Same formulas as analysis/quick-hits/go-for-two.R.
// p = two-point rate, k = extra point rate, o = overtime win chance. Mounts into <div id="g2-sim">.
(function () {
  const root = document.getElementById("g2-sim");
  if (!root) return;

  const A = (p, k, o) => k * k * o + (1 - k) * p * o;                 // kick both
  const B = (p, k, o) => k * p + (1 - k) * p * o;                     // 2 on the second TD
  const C = (p, k, o) => p * (k + (1 - k) * o) + (1 - p) * p * o;     // 2 on the first TD
  const plans = [
    { key: "A", name: "A · Kick both", f: A, color: "#6e604c" },
    { key: "B", name: "B · 2 on the second TD", f: B, color: "#231c14" },
    { key: "C", name: "C · 2 on the first TD", f: C, color: "#a3322a" },
  ];

  const style = document.createElement("style");
  style.textContent = `
  #g2-sim { border: 1px solid var(--color-ink, #231c14); background: var(--color-paper-light, #f8f2e6); padding: 1.25rem; margin: 2rem 0;
    color: var(--color-ink, #231c14); font-family: var(--font-serif, Georgia, serif); }
  #g2-sim .k { font-family: var(--font-mono, ui-monospace, monospace); font-size: .72rem; letter-spacing: .08em; text-transform: uppercase; color: var(--color-muted, #6e604c); }
  #g2-sim .h { font-family: var(--font-headline, "Arial Narrow", sans-serif); font-weight: 600; text-transform: uppercase; font-size: 1.05rem; margin: 0 0 .75rem; }
  #g2-sim .controls { display: grid; grid-template-columns: repeat(auto-fit, minmax(180px, 1fr)); gap: .75rem 1.25rem; }
  #g2-sim label { display: block; }
  #g2-sim input[type=range] { width: 100%; accent-color: #a3322a; }
  #g2-sim .v { font-family: var(--font-mono, monospace); font-size: .95rem; color: var(--color-ink, #231c14); }
  #g2-sim .row { display: flex; flex-wrap: wrap; gap: .5rem; margin-top: .75rem; }
  #g2-sim button { font-family: var(--font-mono, monospace); font-size: .72rem; letter-spacing: .06em; text-transform: uppercase; padding: .4rem .7rem;
    border: 1px solid var(--color-ink, #231c14); background: transparent; color: var(--color-ink, #231c14); cursor: pointer; }
  #g2-sim button:hover { background: var(--color-ink, #231c14); color: var(--color-paper, #f3ebdc); }
  #g2-sim svg { display: block; margin-top: .75rem; touch-action: none; cursor: crosshair; }
  #g2-sim svg text { font-family: var(--font-mono, monospace); }
  #g2-sim .board { display: grid; grid-template-columns: repeat(3, 1fr); gap: .5rem; margin-top: .5rem; }
  #g2-sim .board div { border: 1px solid var(--color-rule-light, #cfc3ad); padding: .45rem .55rem; }
  #g2-sim .board div.best { border: 2px solid currentColor; }
  #g2-sim .board b { display: block; font-family: var(--font-mono, monospace); font-size: 1.25rem; font-weight: 500; }
  #g2-sim .note { font-size: .92rem; color: var(--color-ink-soft, #4a3f31); margin: .75rem 0 0; }
  @media (max-width: 560px) { #g2-sim .board { grid-template-columns: 1fr; } }`;
  document.head.appendChild(style);

  root.innerHTML = `
    <p class="k">Interactive · change the assumptions</p>
    <h3 class="h">Which plan wins?</h3>
    <div class="controls">
      <label><span class="k">Extra point success</span> <span class="v" data-out="k"></span>
        <input type="range" data-in="k" min="0.80" max="1" step="0.01" value="1"></label>
      <label><span class="k">Chance to win in overtime</span> <span class="v" data-out="o"></span>
        <input type="range" data-in="o" min="0.30" max="0.70" step="0.01" value="0.5"></label>
      <label><span class="k">Your two-point rate</span> <span class="v" data-out="p"></span>
        <input type="range" data-in="p" min="0.20" max="0.80" step="0.01" value="0.48"></label>
    </div>
    <div class="row">
      <button data-preset="simple">Simple assumptions</button>
      <button data-preset="nfl">NFL-ish (94% kicks)</button>
    </div>
    <div data-chart></div>
    <div class="board" data-board></div>
    <p class="note" data-out="note"></p>`;

  const $ = (s) => root.querySelector(s);
  const pct = (x, d = 1) => (100 * x).toFixed(d) + "%";
  const X0 = 0.2, X1 = 0.8;

  // Smallest p in [X0, X1] where f(p) - g(p) turns positive, or null.
  function crossing(f, g, k, o) {
    let prev = f(X0, k, o) - g(X0, k, o);
    if (prev > 0) return X0;
    for (let i = 1; i <= 600; i++) {
      const p = X0 + ((X1 - X0) * i) / 600, d = f(p, k, o) - g(p, k, o);
      if (d > 0) return p - ((X1 - X0) / 600) * (d / (d - prev));
      prev = d;
    }
    return null;
  }

  function render() {
    const k = +$('[data-in="k"]').value, o = +$('[data-in="o"]').value, p = +$('[data-in="p"]').value;
    $('[data-out="k"]').textContent = pct(k, 0);
    $('[data-out="o"]').textContent = pct(o, 0);
    $('[data-out="p"]').textContent = pct(p, 0);

    const W = 640, H = 330, m = { l: 62, r: 178, t: 14, b: 38 };
    const x = (v) => m.l + ((v - X0) / (X1 - X0)) * (W - m.l - m.r);
    const y = (v) => m.t + ((1 - v) / 0.9) * (H - m.t - m.b); // y axis 10% to 100%
    let g = "";
    for (let t = 0.1; t <= 1.0001; t += 0.1)
      g += `<line x1="${m.l}" x2="${W - m.r}" y1="${y(t)}" y2="${y(t)}" stroke="#cfc3ad" stroke-width=".6"/><text x="${m.l - 6}" y="${y(t) + 4}" font-size="11" text-anchor="end" fill="#6e604c">${Math.round(t * 100)}%</text>`;
    for (let t = 0.2; t <= 0.8001; t += 0.1)
      g += `<text x="${x(t)}" y="${H - 20}" font-size="11" text-anchor="middle" fill="#6e604c">${Math.round(t * 100)}%</text>`;
    g += `<text x="${(m.l + W - m.r) / 2}" y="${H - 3}" font-size="11" text-anchor="middle" fill="#6e604c">two-point conversion rate</text>`;
    g += `<text transform="translate(13 ${(m.t + H - m.b) / 2}) rotate(-90)" font-size="11" text-anchor="middle" fill="#6e604c">win probability</text>`;

    const be = crossing(C, A, k, o);
    if (be !== null && be > X0)
      g += `<line x1="${x(be)}" x2="${x(be)}" y1="${m.t}" y2="${H - m.b}" stroke="#6e604c" stroke-dasharray="4 4"/><text x="${x(be) - 5}" y="${y(0.13)}" font-size="11" text-anchor="end" fill="#6e604c">break-even ${pct(be)}</text>`;

    // Lines, with end labels pushed apart so they don't overlap.
    const ends = plans.map((pl) => ({ ...pl, yv: y(pl.f(X1, k, o)) })).sort((a, b) => a.yv - b.yv);
    for (let i = 1; i < ends.length; i++) if (ends[i].yv - ends[i - 1].yv < 16) ends[i].yv = ends[i - 1].yv + 16;
    plans.forEach((pl) => {
      let d = "";
      for (let i = 0; i <= 120; i++) { const v = X0 + ((X1 - X0) * i) / 120; d += `${i ? "L" : "M"}${x(v).toFixed(1)},${y(pl.f(v, k, o)).toFixed(1)}`; }
      g += `<path d="${d}" fill="none" stroke="${pl.color}" stroke-width="${pl.key === "C" ? 3 : 2.2}"/>`;
      const e = ends.find((q) => q.key === pl.key);
      g += `<text x="${x(X1) + 8}" y="${e.yv + 4}" font-size="12" font-weight="600" fill="${pl.color}">${pl.name}</text>`;
    });

    // Marker at your two-point rate.
    g += `<line x1="${x(p)}" x2="${x(p)}" y1="${m.t}" y2="${H - m.b}" stroke="#231c14" stroke-width="1"/>`;
    plans.forEach((pl) => { g += `<circle cx="${x(p)}" cy="${y(pl.f(p, k, o))}" r="5" fill="#f8f2e6" stroke="${pl.color}" stroke-width="2.5"/>`; });
    g += `<rect data-hit x="${m.l}" y="${m.t}" width="${W - m.l - m.r}" height="${H - m.t - m.b}" fill="transparent"/>`;
    $("[data-chart]").innerHTML = `<svg viewBox="0 0 ${W} ${H}" width="100%" role="img" aria-label="Win probability of three plans by two-point rate">${g}</svg>`;

    const vals = plans.map((pl) => ({ ...pl, v: pl.f(p, k, o) }));
    const best = vals.reduce((a, b) => (b.v > a.v ? b : a));
    $("[data-board]").innerHTML = vals.map((r) =>
      `<div class="${r.key === best.key ? "best" : ""}" style="color:${r.color}"><span class="k">${r.name}${r.key === best.key ? " · best" : ""}</span><b>${pct(r.v)}</b></div>`).join("");

    const ca = crossing(B, A, k, o);
    $('[data-out="note"]').innerHTML =
      `C (2 on the first touchdown) beats A (kicking twice) when your two-point rate is above <b>${be === null ? "80%" : pct(be)}</b>. ` +
      `B (waiting until the second touchdown) needs <b>${ca === null ? "more than 80%" : pct(ca)}</b>. ` +
      `C beats B by o·p(1 − p) = <b>${pct(o * p * (1 - p))}</b> here, and it's never worse.`;
  }

  // Drag or tap on the chart to move the marker.
  function pointer(e) {
    const svg = $("[data-chart] svg");
    if (!svg) return;
    const r = svg.getBoundingClientRect(), W = 640, l = 62, rr = 178;
    const vx = ((e.clientX - r.left) / r.width) * W;
    const v = Math.min(X1, Math.max(X0, X0 + ((vx - l) / (W - l - rr)) * (X1 - X0)));
    $('[data-in="p"]').value = v.toFixed(2);
    render();
  }
  let dragging = false;
  root.addEventListener("pointerdown", (e) => { if (e.target.closest("[data-chart] svg")) { dragging = true; pointer(e); } });
  window.addEventListener("pointermove", (e) => { if (dragging) pointer(e); });
  window.addEventListener("pointerup", () => { dragging = false; });

  root.addEventListener("input", render);
  root.addEventListener("click", (e) => {
    const pr = e.target.closest("button")?.dataset.preset;
    if (!pr) return;
    $('[data-in="k"]').value = pr === "nfl" ? 0.94 : 1;
    $('[data-in="o"]').value = 0.5;
    render();
  });
  render();
})();
