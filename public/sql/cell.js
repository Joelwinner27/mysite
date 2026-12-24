// SQL cells for analysis posts. In the Markdown, write:
//
//   <textarea class="sql-cell" data-autorun rows="8">select ... from nfl.games</textarea>
//
// and load this file with <script type="module" src="/sql/cell.js"></script>.
// Each cell gets a Run button, a results table and an "Open in the Data Room" link.
// data-autorun runs the cell when the page loads, so readers see real numbers right away.
import { engine, dataRoomLink } from "/sql/engine.js";

const css = `
.sqlc { margin: 1.5rem 0 2rem; border: 1px solid var(--color-ink); background: var(--color-paper-light); }
.sqlc textarea { display: block; width: 100%; resize: vertical; border: 0; border-bottom: 1px solid var(--color-rule-light);
  background: transparent; color: var(--color-ink); padding: .75rem; font-family: var(--font-mono); font-size: .75rem;
  line-height: 1.25rem; white-space: pre; overflow-x: auto; tab-size: 2; }
.sqlc textarea:focus-visible { outline: 2px solid var(--color-press); outline-offset: -2px; }
.sqlc-bar { display: flex; flex-wrap: wrap; align-items: center; gap: .75rem; padding: .5rem .75rem; }
.sqlc-bar button { font-family: var(--font-headline); font-weight: 600; text-transform: uppercase; letter-spacing: .04em;
  font-size: .875rem; line-height: 1.25rem; background: var(--color-ink); color: var(--color-paper); border: 1px solid var(--color-ink);
  padding: .25rem .75rem; cursor: pointer; transition: background-color 300ms var(--ease-base), transform 300ms var(--ease-base); }
.sqlc-bar button:hover:not(:disabled) { background: var(--color-press); border-color: var(--color-press); }
.sqlc-bar button:active:not(:disabled) { transform: translateY(1px); }
.sqlc-bar button:disabled { opacity: .45; cursor: progress; }
.sqlc-bar button:focus-visible, .sqlc-bar a:focus-visible { outline: 2px solid var(--color-press); outline-offset: 2px; }
.sqlc-meta { font-family: var(--font-mono); font-size: .75rem; line-height: 1rem; letter-spacing: .06em; text-transform: uppercase; color: var(--color-muted); flex: 1; }
.sqlc-bar a { font-family: var(--font-mono); font-size: .75rem; line-height: 1rem; letter-spacing: .06em; text-transform: uppercase;
  color: var(--color-ink); text-decoration: underline; text-underline-offset: 2px; transition: color 300ms var(--ease-base); }
.sqlc-bar a:hover { color: var(--color-press); }
.sqlc-out { overflow: auto; max-height: 24rem; border-top: 1px solid var(--color-rule-light); }
.sqlc-out:empty { display: none; }
.sqlc-out table { width: 100%; border-collapse: collapse; font-size: .875rem; line-height: 1.25rem; margin: 0; }
.sqlc-out th { position: sticky; top: 0; background: var(--color-paper-light); font-family: var(--font-mono); font-weight: 500;
  font-size: .75rem; letter-spacing: .06em; color: var(--color-muted); text-align: left; padding: .5rem; border-bottom: 1px solid var(--color-ink); white-space: nowrap; }
.sqlc-out td { padding: .25rem .5rem; border-bottom: 1px dotted var(--color-rule-light); white-space: nowrap; }
.sqlc-out .r { text-align: right; }
.sqlc-out td.r { font-family: var(--font-headline); font-weight: 500; font-variant-numeric: tabular-nums; }
.sqlc-out .nil { color: var(--color-rule); font-family: var(--font-mono); font-size: .75rem; }
.sqlc-sk { height: 1.25rem; margin: .5rem; background: var(--color-paper-dark); animation: sqlc-pulse 1.4s var(--ease-base) infinite; }
.sqlc-err { padding: .75rem; color: var(--color-press); font-family: var(--font-mono); font-size: .75rem; line-height: 1rem; white-space: pre-wrap; }
@keyframes sqlc-pulse { 50% { opacity: .35; } }
@media (prefers-reduced-motion: reduce) { .sqlc-sk { animation: none; } }
`;
document.head.append(Object.assign(document.createElement("style"), { textContent: css }));

export function fmt(v) {
  if (v === null) return null;
  if (typeof v === "number" && !Number.isInteger(v)) return String(Number(v.toFixed(4)));
  return String(v);
}

export function table(cols, types, rows) {
  const t = document.createElement("table");
  const num = types.map((x) => /Int|Float|Decimal|Double/.test(x));
  const h = t.createTHead().insertRow();
  cols.forEach((c, j) => h.append(Object.assign(document.createElement("th"), { textContent: c, className: num[j] ? "r" : "" })));
  const b = t.createTBody();
  for (const r of rows) {
    const tr = b.insertRow();
    r.forEach((v, j) => {
      const td = tr.insertCell();
      const s = fmt(v);
      td.textContent = s ?? "null";
      td.className = (s === null ? "nil " : "") + (num[j] ? "r" : "");
    });
  }
  return t;
}

function setup(area) {
  const box = document.createElement("div");
  box.className = "sqlc";
  area.replaceWith(box);
  area.spellcheck = false;
  area.setAttribute("aria-label", "SQL query");
  area.value = area.value.replace(/^\n+|\s+$/g, "");
  const bar = document.createElement("div");
  bar.className = "sqlc-bar";
  const btn = Object.assign(document.createElement("button"), { type: "button", textContent: "Run" });
  const meta = Object.assign(document.createElement("span"), { className: "sqlc-meta", textContent: "SQL · edit me" });
  const link = Object.assign(document.createElement("a"), { textContent: "Open in the Data Room", href: dataRoomLink(area.value) });
  bar.append(btn, meta, link);
  const out = Object.assign(document.createElement("div"), { className: "sqlc-out" });
  out.setAttribute("aria-live", "polite");
  box.append(area, bar, out);

  // Grow the box to fit the query, so it never scrolls
  const fit = () => (area.rows = Math.max(3, area.value.split("\n").length));
  fit();
  area.addEventListener("input", () => { link.href = dataRoomLink(area.value); fit(); });
  area.addEventListener("keydown", (e) => {
    if (e.key === "Enter" && (e.ctrlKey || e.metaKey)) { e.preventDefault(); go(); }
  });
  btn.addEventListener("click", go);

  async function go() {
    btn.disabled = true;
    btn.textContent = "Running";
    out.innerHTML = '<div class="sqlc-sk"></div><div class="sqlc-sk"></div><div class="sqlc-sk"></div>';
    try {
      const { run } = await engine();
      const r = await run(area.value, { maxRows: 200 });
      out.replaceChildren(table(r.cols, r.types, r.rows));
      meta.textContent = `${r.total.toLocaleString()} row${r.total === 1 ? "" : "s"}${r.total > 200 ? ", first 200 shown" : ""} · ${r.secs.toFixed(2)}s`;
    } catch (err) {
      out.innerHTML = '<p class="sqlc-err"></p>';
      out.firstChild.textContent = String(err?.message ?? err).replace(/^Error:\s*/, "");
      meta.textContent = "That query didn't run";
    } finally {
      btn.disabled = false;
      btn.textContent = "Run";
    }
  }
  if (area.hasAttribute("data-autorun")) go();
}

document.querySelectorAll("textarea.sql-cell").forEach((area) => { if (!area.closest(".sqlc")) setup(area); }); // (once each, even if this file runs again)
