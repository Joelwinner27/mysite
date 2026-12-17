// Draws the by-season chart in the go-for-two post from the SQL cell #g2-trend-sql.
// The query must return season, went_for_2 and kicked.
import { engine } from "/sql/engine.js";

const root = document.getElementById("g2-trend");
const sqlBox = document.getElementById("g2-trend-sql");

const css = `
#g2-trend { margin: 1.5rem 0 0.5rem; position: relative; }
#g2-trend .legend { display: flex; gap: 16px; font-family: var(--font-mono); font-size: .75rem; line-height: 1rem; text-transform: uppercase; color: var(--color-ink-soft); margin-bottom: 8px; }
#g2-trend .legend i { display: inline-block; width: 10px; height: 10px; margin-right: 6px; vertical-align: -1px; }
#g2-trend svg { display: block; width: 100%; height: auto; overflow: visible; }
#g2-trend svg text { font-family: var(--font-mono); font-size: 11px; fill: var(--color-muted); }
#g2-trend .note { fill: var(--color-ink); }
#g2-trend .grid { stroke: var(--color-rule-light); stroke-width: 1; }
#g2-trend .hit { fill: transparent; cursor: default; }
#g2-trend .hit:hover + g rect, #g2-trend g.on rect { opacity: .75; }
#g2-trend .tip { position: absolute; pointer-events: none; background: var(--color-ink); color: var(--color-paper); font-family: var(--font-mono); font-size: .75rem; line-height: 1rem; padding: 4px 8px; white-space: nowrap; transform: translate(-50%, -100%); opacity: 0; transition: opacity 200ms var(--ease-base); }
#g2-trend .sk { height: 220px; background: var(--color-paper-dark); animation: g2pulse 1.4s var(--ease-base) infinite; }
#g2-trend .err { color: var(--color-press); font-family: var(--font-mono); font-size: .75rem; }
@keyframes g2pulse { 50% { opacity: .5; } }
@media (prefers-reduced-motion: reduce) { #g2-trend .sk { animation: none; } }
`;
document.head.append(Object.assign(document.createElement("style"), { textContent: css }));

const RED = "var(--color-press)";
const KICK = "var(--color-rule)";

function draw(rows) {
  const W = 680, H = 220, L = 28, B = 24, T = 18;
  const n = rows.length;
  const max = Math.max(5, ...rows.map((r) => r.went_for_2 + r.kicked));
  const top = Math.ceil(max / 5) * 5;
  const step = (W - L) / n;
  const bw = Math.max(4, step - 2); // 2px gap between bars
  const y = (v) => H - B - (v / top) * (H - B - T);
  const svg = [`<svg viewBox="0 0 ${W} ${H}" role="img" aria-label="Times teams went for 2 or kicked, by season">`];
  for (let v = 0; v <= top; v += 5) {
    svg.push(`<line class="grid" x1="${L}" x2="${W}" y1="${y(v)}" y2="${y(v)}"/><text x="${L - 6}" y="${y(v) + 4}" text-anchor="end">${v}</text>`);
  }
  rows.forEach((r, i) => {
    const x = L + i * step + 1;
    const g2top = y(r.went_for_2), alltop = y(r.went_for_2 + r.kicked);
    const tip = `${r.season}: went for 2 in ${r.went_for_2} of ${r.went_for_2 + r.kicked}`;
    svg.push(`<rect class="hit" x="${x - 1}" y="${T}" width="${step}" height="${H - B - T}" data-tip="${tip}" data-x="${x + bw / 2}" data-y="${alltop}"/>`);
    svg.push(`<g>`);
    if (r.kicked) svg.push(`<rect x="${x}" y="${alltop}" width="${bw}" height="${Math.max(0, g2top - alltop - (r.went_for_2 ? 2 : 0))}" fill="${KICK}"/>`);
    if (r.went_for_2) svg.push(`<rect x="${x}" y="${g2top}" width="${bw}" height="${H - B - g2top}" fill="${RED}"/>`);
    svg.push(`</g>`);
    // Every fifth season, plus the last one when it isn't crowded by a fifth
    if (r.season % 5 === 0 || (i === n - 1 && r.season % 5 >= 2)) {
      svg.push(`<text x="${x + bw / 2}" y="${H - 6}" text-anchor="middle">${r.season}</text>`);
    }
  });
  // Label the season from which every season has at least one try
  const first = rows.findIndex((r, i) => rows.slice(i).every((z) => z.went_for_2 > 0));
  if (first > 0) {
    const x = L + first * step + bw / 2;
    svg.push(`<text class="note" x="${x - 4}" y="${T - 6}" text-anchor="end">${rows[first].season}: teams start going for 2</text>`);
    svg.push(`<line class="grid" style="stroke: var(--color-ink)" x1="${x}" x2="${x}" y1="${T - 14}" y2="${y(rows[first].went_for_2 + rows[first].kicked) - 3}"/>`);
  }
  svg.push(`</svg>`);
  root.innerHTML = `<div class="legend"><span><i style="background:${RED}"></i>Went for 2</span><span><i style="background:${KICK}"></i>Kicked</span></div>${svg.join("")}<div class="tip"></div>`;

  const tipEl = root.querySelector(".tip");
  root.querySelectorAll(".hit").forEach((h) => {
    h.addEventListener("mouseenter", () => {
      const box = root.querySelector("svg").getBoundingClientRect();
      const k = box.width / W;
      tipEl.textContent = h.dataset.tip;
      tipEl.style.left = `${h.dataset.x * k}px`;
      tipEl.style.top = `${root.querySelector("svg").offsetTop + h.dataset.y * k - 6}px`;
      tipEl.style.opacity = 1;
    });
    h.addEventListener("mouseleave", () => (tipEl.style.opacity = 0));
  });
}

async function load() {
  root.innerHTML = '<div class="sk"></div>';
  try {
    const { run } = await engine();
    const r = await run(sqlBox.value, { maxRows: 200 });
    const idx = Object.fromEntries(r.cols.map((c, i) => [c, i]));
    for (const c of ["season", "went_for_2", "kicked"]) if (!(c in idx)) throw new Error(`The query needs a column named ${c}.`);
    draw(r.rows.map((x) => ({ season: x[idx.season], went_for_2: x[idx.went_for_2] ?? 0, kicked: x[idx.kicked] ?? 0 })));
  } catch (err) {
    root.innerHTML = '<p class="err"></p>';
    root.firstChild.textContent = `The chart didn't load: ${String(err?.message ?? err)}`;
  }
}

load();
