// Football states playground for /analysis/football-states/.
// Same model as analysis/deep-dives/football-states.R: n states, advance with probability p,
// a turnover hands the other team the mirror spot (state i -> n + 1 - i), a score is worth `pts`
// and the other team restarts at its own state 1. Mounts into <div id="fs-sim">.
(function () {
  const root = document.getElementById("fs-sim");
  if (!root) return;

  const css = `
  #fs-sim { --fs-you: var(--color-press, #a3322a); --fs-them: var(--color-ink, #231c14);
    border: 1px solid var(--color-ink, #231c14); background: var(--color-paper-light, #f8f2e6);
    padding: 1.25rem; margin: 2rem 0; font-family: var(--font-serif, Georgia, serif); color: var(--color-ink, #231c14); }
  #fs-sim * { box-sizing: border-box; }
  #fs-sim .fs-k { font-family: var(--font-mono, ui-monospace, monospace); font-size: .72rem; letter-spacing: .08em; text-transform: uppercase; color: var(--color-muted, #6e604c); }
  #fs-sim .fs-h { font-family: var(--font-headline, "Arial Narrow", sans-serif); font-weight: 600; text-transform: uppercase; font-size: 1.05rem; margin: 0 0 .5rem; }
  #fs-sim .fs-sec { border-top: 1px solid var(--color-rule-light, #cfc3ad); padding-top: 1rem; margin-top: 1rem; }
  #fs-sim .fs-controls { display: grid; grid-template-columns: repeat(auto-fit, minmax(170px, 1fr)); gap: .75rem 1.25rem; }
  #fs-sim label { display: block; }
  #fs-sim input[type=range] { width: 100%; accent-color: var(--fs-you); }
  #fs-sim .fs-val { font-family: var(--font-mono, monospace); font-size: .95rem; color: var(--color-ink, #231c14); }
  #fs-sim .fs-field { display: flex; height: 74px; border: 2px solid var(--color-ink, #231c14); margin-top: .5rem; position: relative; background: #e4dcc4; }
  #fs-sim .fs-ez { flex: 0 0 13%; display: flex; align-items: center; justify-content: center; color: var(--color-paper-light, #f8f2e6);
    font-family: var(--font-headline, sans-serif); font-weight: 600; letter-spacing: .12em; writing-mode: vertical-rl; font-size: .8rem; transition: filter .3s; }
  #fs-sim .fs-ez.them { background: var(--fs-them); transform: rotate(180deg); }
  #fs-sim .fs-ez.you { background: var(--fs-you); }
  #fs-sim .fs-ez.flash { filter: brightness(1.6); }
  #fs-sim .fs-cell { flex: 1; border-left: 1px solid rgba(35,28,20,.35); position: relative; }
  #fs-sim .fs-cell:first-of-type { border-left: none; }
  #fs-sim .fs-cell span { position: absolute; bottom: 3px; left: 0; right: 0; text-align: center; font-family: var(--font-mono, monospace); font-size: .65rem; color: var(--color-muted, #6e604c); }
  #fs-sim .fs-ball { position: absolute; top: 50%; width: 30px; height: 19px; margin: -13px 0 0 -15px; border-radius: 50%;
    background: #7a4a24; border: 2px solid var(--fs-you); transition: left .35s cubic-bezier(.22,1,.36,1), border-color .2s; }
  #fs-sim .fs-ball::after { content: ""; position: absolute; left: 7px; right: 7px; top: 6px; border-top: 2px solid #f8f2e6; }
  #fs-sim .fs-arrow { font-family: var(--font-mono, monospace); font-size: .75rem; font-weight: 600; margin-top: .35rem; min-height: 1.1em; }
  #fs-sim .fs-row { display: flex; flex-wrap: wrap; gap: .5rem; align-items: center; margin-top: .75rem; }
  #fs-sim button { font-family: var(--font-mono, monospace); font-size: .75rem; letter-spacing: .06em; text-transform: uppercase; padding: .45rem .8rem;
    border: 1px solid var(--color-ink, #231c14); background: transparent; color: var(--color-ink, #231c14); cursor: pointer; }
  #fs-sim button.fs-primary { background: var(--color-ink, #231c14); color: var(--color-paper, #f3ebdc); }
  #fs-sim button:hover { background: var(--color-ink, #231c14); color: var(--color-paper, #f3ebdc); }
  #fs-sim .fs-board { display: grid; grid-template-columns: repeat(4, 1fr); gap: .5rem; margin-top: .75rem; }
  #fs-sim .fs-board div { border: 1px solid var(--color-rule-light, #cfc3ad); padding: .4rem .5rem; }
  #fs-sim .fs-board b { display: block; font-family: var(--font-mono, monospace); font-size: 1.15rem; font-weight: 500; }
  #fs-sim table { width: 100% !important; display: table !important; table-layout: auto; border-collapse: collapse; font-family: var(--font-mono, monospace); font-size: .78rem; margin-top: .5rem; }
  #fs-sim th { text-align: left; font-weight: 500; color: var(--color-muted, #6e604c); border-bottom: 1px solid var(--color-ink, #231c14); padding: .2rem .3rem; }
  #fs-sim td { padding: .2rem .3rem; border-bottom: 1px solid var(--color-rule-light, #cfc3ad); }
  #fs-sim td.n { text-align: right; } #fs-sim th.n { text-align: right; }
  #fs-sim .pos { color: var(--fs-you); } #fs-sim .neg { color: var(--fs-them); }
  #fs-sim svg text { font-family: var(--font-mono, monospace); }
  #fs-sim .fs-note { font-size: .9rem; color: var(--color-ink-soft, #4a3f31); margin: .5rem 0 0; }
  @media (max-width: 560px) { #fs-sim .fs-board { grid-template-columns: repeat(2, 1fr); } }
  @media (prefers-reduced-motion: reduce) { #fs-sim .fs-ball, #fs-sim .fs-arrow { transition: none; } }`;
  const style = document.createElement("style");
  style.textContent = css;
  document.head.appendChild(style);

  root.innerHTML = `
    <p class="fs-k">Interactive · try it</p>
    <h3 class="fs-h">Football states playground</h3>
    <div class="fs-controls">
      <label><span class="fs-k">Chance to advance, p</span> <span class="fs-val" data-out="p"></span>
        <input type="range" data-in="p" min="0.3" max="0.8" step="0.05" value="0.5"></label>
      <label><span class="fs-k">States on the field, n</span> <span class="fs-val" data-out="n"></span>
        <input type="range" data-in="n" min="3" max="10" step="1" value="5"></label>
      <label><span class="fs-k">Points per score</span> <span class="fs-val" data-out="pts"></span>
        <input type="range" data-in="pts" min="1" max="10" step="1" value="7"></label>
    </div>

    <div class="fs-sec">
      <p class="fs-k">1 · Play it a snap at a time. You drive right, they drive left.</p>
      <div class="fs-field" data-field></div>
      <div class="fs-arrow" data-arrow></div>
      <div class="fs-row">
        <button class="fs-primary" data-act="snap">Snap</button>
        <button data-act="auto">Auto play</button>
        <button data-act="reset">Reset game</button>
      </div>
      <div class="fs-board">
        <div><span class="fs-k">Score</span><b data-out="score">0–0</b></div>
        <div><span class="fs-k">Snaps</span><b data-out="snaps">0</b></div>
        <div><span class="fs-k">Your value now</span><b data-out="now">0</b></div>
        <div><span class="fs-k">Your avg EPA</span><b data-out="avgepa">–</b></div>
      </div>
      <table><thead><tr><th>#</th><th>Ball</th><th>Play</th><th class="n">EPA (offense)</th></tr></thead><tbody data-log></tbody></table>
    </div>

    <div class="fs-sec">
      <p class="fs-k">2 · Exact values vs. simulation</p>
      <div data-chart></div>
      <div class="fs-row">
        <button class="fs-primary" data-act="sim">Simulate 50,000 games per state</button>
        <span class="fs-k" data-out="simstatus">Each game is 300 or 301 snaps, starting with your ball at that state.</span>
      </div>
      <p class="fs-note" data-out="formula"></p>
    </div>`;

  const $ = (sel) => root.querySelector(sel);
  const out = (k) => root.querySelector(`[data-out="${k}"]`);
  const fmt = (x, d = 2) => (x > 0 ? "+" : x < 0 ? "−" : "") + Math.abs(x).toFixed(d);

  let P = { p: 0.5, n: 5, pts: 7 };
  // Closed form, checked against solve() in the R script: V(i) = pts/2 * ((1-p)(2i-n-1) + p).
  const values = ({ p, n, pts }) => Array.from({ length: n }, (_, k) => (pts / 2) * ((1 - p) * (2 * (k + 1) - n - 1) + p));
  let V = values(P);

  // ---- Game state: who has the ball (+1 you, -1 them) and where, in the offense's own states.
  let G, autoTimer = null;
  function resetGame() {
    G = { s: Math.ceil(P.n / 2), own: 1, you: 0, them: 0, snaps: 0, epaSum: 0, yourSnaps: 0, log: [] };
    renderField(); renderBoard(); $("[data-log]").innerHTML = "";
  }

  function snap() {
    const { p, n, pts } = P;
    const offense = G.own, s0 = G.s;
    const adv = Math.random() < p;
    let play, epa;
    if (adv && G.s === n) {
      if (G.own === 1) G.you += pts; else G.them += pts;
      epa = pts - V[0] - V[n - 1];
      play = `TOUCHDOWN (+${pts})`;
      flash(G.own === 1 ? "you" : "them");
      G.own = -G.own; G.s = 1;
    } else if (adv) {
      epa = V[G.s] - V[G.s - 1];
      play = "Advance"; G.s += 1;
    } else {
      epa = -V[n - G.s] - V[G.s - 1];
      play = "Turnover"; G.own = -G.own; G.s = n + 1 - G.s;
    }
    G.snaps += 1;
    if (offense === 1) { G.epaSum += epa; G.yourSnaps += 1; }
    G.log.unshift({ k: G.snaps, who: offense === 1 ? "You" : "Them", s: s0, play, epa });
    G.log.length = Math.min(G.log.length, 8);
    renderField(); renderBoard(); renderLog();
  }

  function flash(side) {
    const el = $(`.fs-ez.${side}`);
    el.classList.add("flash"); setTimeout(() => el.classList.remove("flash"), 450);
  }

  // Absolute cell: you drive left to right, so your state s is cell s; theirs is cell n + 1 - s.
  const cellOf = () => (G.own === 1 ? G.s : P.n + 1 - G.s);

  function buildField() {
    const cells = Array.from({ length: P.n }, (_, k) => `<div class="fs-cell"><span title="your state · their state">${k + 1} · ${P.n - k}</span></div>`).join("");
    $("[data-field]").innerHTML = `<div class="fs-ez them">THEM</div>${cells}<div class="fs-ez you">YOU</div>
      <div class="fs-ball" data-ball></div>`;
  }
  function renderField() {
    // End zones are 13% each; cells share the middle 74%.
    const x = 13 + (74 * (cellOf() - 0.5)) / P.n;
    const ball = $("[data-ball]"), arrow = $("[data-arrow]");
    ball.style.left = `${x}%`;
    ball.style.borderColor = G.own === 1 ? "var(--fs-you)" : "var(--fs-them)";
    arrow.style.color = G.own === 1 ? "var(--fs-you)" : "var(--fs-them)";
    arrow.textContent = G.own === 1 ? `Your ball at your state ${G.s} →` : `← Their ball at their state ${G.s}`;
  }
  function renderBoard() {
    out("score").textContent = `${G.you}–${G.them}`;
    out("snaps").textContent = G.snaps;
    const now = G.own * V[G.s - 1];
    out("now").innerHTML = `<span class="${now >= 0 ? "pos" : "neg"}">${fmt(now)}</span>`;
    out("avgepa").textContent = G.yourSnaps ? fmt(G.epaSum / G.yourSnaps, 3) : "–";
  }
  function renderLog() {
    $("[data-log]").innerHTML = G.log.map((r) =>
      `<tr><td>${r.k}</td><td>${r.who} at ${r.s}</td><td>${r.play}</td><td class="n ${r.epa >= 0 ? "pos" : "neg"}">${fmt(r.epa)}</td></tr>`).join("");
  }

  // ---- Chart: exact bars, simulated dots with ±2 SE whiskers.
  let sim = null; // { sum[], sumsq[], games }
  function renderChart() {
    const W = 640, H = 260, m = { l: 44, r: 12, t: 16, b: 34 };
    const n = P.n;
    const simMean = sim ? sim.sum.map((s) => s / sim.games) : null;
    const simSE = sim ? sim.sumsq.map((q, i) => Math.sqrt(Math.max(q / sim.games - simMean[i] ** 2, 0) / sim.games)) : null;
    const all = V.concat(sim ? simMean.map((x, i) => x + 2 * simSE[i]).concat(simMean.map((x, i) => x - 2 * simSE[i])) : []);
    let lo = Math.min(0, ...all), hi = Math.max(0, ...all);
    const pad = (hi - lo) * 0.12 || 1; lo -= pad; hi += pad;
    const y = (v) => m.t + ((hi - v) / (hi - lo)) * (H - m.t - m.b);
    const bw = (W - m.l - m.r) / n;
    const step = Math.max(1, Math.round((hi - lo) / 6));
    let g = "";
    for (let t = Math.ceil(lo / step) * step; t <= hi; t += step)
      g += `<line x1="${m.l}" x2="${W - m.r}" y1="${y(t)}" y2="${y(t)}" stroke="#cfc3ad" stroke-width="${t === 0 ? 0 : 0.6}"/><text x="${m.l - 6}" y="${y(t) + 4}" font-size="11" text-anchor="end" fill="#6e604c">${t}</text>`;
    g += `<line x1="${m.l}" x2="${W - m.r}" y1="${y(0)}" y2="${y(0)}" stroke="#231c14" stroke-width="1"/>`;
    V.forEach((v, i) => {
      const x = m.l + i * bw, w = bw * 0.6, cx = x + bw / 2;
      g += `<rect x="${cx - w / 2}" y="${Math.min(y(v), y(0))}" width="${w}" height="${Math.abs(y(v) - y(0))}" fill="${v > 0 ? "#a3322a" : "#6e604c"}" opacity="${sim ? 0.55 : 0.9}"/>`;
      g += `<text x="${cx}" y="${v >= 0 ? y(v) - 6 : y(v) + 15}" font-size="12" font-weight="600" text-anchor="middle" fill="#231c14">${fmt(v)}</text>`;
      g += `<text x="${cx}" y="${H - 12}" font-size="11" text-anchor="middle" fill="#6e604c">${i + 1}</text>`;
      if (sim) {
        const mu = simMean[i], se = simSE[i], sx = cx + w / 2 + 9;
        g += `<line x1="${sx}" x2="${sx}" y1="${y(mu + 2 * se)}" y2="${y(mu - 2 * se)}" stroke="#231c14" stroke-width="1.5"/>`;
        g += `<circle cx="${sx}" cy="${y(mu)}" r="4.5" fill="#f8f2e6" stroke="#231c14" stroke-width="2"/>`;
      }
    });
    g += `<text x="${(W + m.l) / 2}" y="${H}" font-size="11" text-anchor="middle" fill="#6e604c">state (bars = exact V(i)${sim ? ", dots = simulated mean ±2 SE" : ""})</text>`;
    $("[data-chart]").innerHTML = `<svg viewBox="0 0 ${W} ${H}" width="100%" role="img" aria-label="Exact state values${sim ? " and simulated averages" : ""}">${g}</svg>`;
    const d = P.pts * (1 - P.p);
    out("formula").innerHTML = `With p = ${P.p.toFixed(2)}, n = ${P.n} and ${P.pts}-point scores, every step is worth ${P.pts}(1 − p) = <b>${d.toFixed(2)}</b> points. ` +
      `An advance gains ${fmt(d)}, a turnover costs ${(P.pts * P.p).toFixed(2)}, and on average a snap is worth p(${d.toFixed(2)}) − (1 − p)(${(P.pts * P.p).toFixed(2)}) = <b>0</b>.`;
  }

  // Many games for every start state at once, in batches so the dots visibly settle.
  let simRun = 0;
  function runSim() {
    const run = ++simRun, { p, n, pts } = P, total = 50000, batch = 2000, snaps = 300;
    sim = { sum: new Array(n).fill(0), sumsq: new Array(n).fill(0), games: 0 };
    const tick = () => {
      if (run !== simRun) return;
      for (let start = 1; start <= n; start++) {
        for (let g = 0; g < batch; g++) {
          let s = start, own = 1, mg = 0;
          const len = snaps + (Math.random() < 0.5 ? 1 : 0); // 300 or 301: cancels the periodic bias
          for (let k = 0; k < len; k++) {
            if (Math.random() < p) {
              if (s === n) { mg += own * pts; own = -own; s = 1; } else s++;
            } else { own = -own; s = n + 1 - s; }
          }
          sim.sum[start - 1] += mg; sim.sumsq[start - 1] += mg * mg;
        }
      }
      sim.games += batch;
      out("simstatus").textContent = `${sim.games.toLocaleString()} games per state${sim.games < total ? "…" : ". Done."}`;
      renderChart();
      if (sim.games < total) setTimeout(tick, 0);
    };
    setTimeout(tick, 0);
  }

  function setParams() {
    P = { p: +$('[data-in="p"]').value, n: +$('[data-in="n"]').value, pts: +$('[data-in="pts"]').value };
    out("p").textContent = P.p.toFixed(2); out("n").textContent = P.n; out("pts").textContent = P.pts;
    V = values(P); sim = null; simRun++;
    out("simstatus").textContent = "Each game is 300 or 301 snaps, starting with your ball at that state.";
    buildField(); resetGame(); renderChart();
  }

  function toggleAuto() {
    const btn = $('[data-act="auto"]');
    if (autoTimer) { clearInterval(autoTimer); autoTimer = null; btn.textContent = "Auto play"; }
    else { autoTimer = setInterval(snap, 450); btn.textContent = "Pause"; }
  }

  root.addEventListener("input", (e) => { if (e.target.dataset.in) setParams(); });
  root.addEventListener("click", (e) => {
    const act = e.target.closest("button")?.dataset.act;
    if (act === "snap") snap();
    else if (act === "auto") toggleAuto();
    else if (act === "reset") resetGame();
    else if (act === "sim") runSim();
  });

  setParams();
})();
