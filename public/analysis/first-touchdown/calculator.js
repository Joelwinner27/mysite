// First and anytime touchdown calculator for the next week of games.
// Runs the query in the post's "the whole query" cell (#ftd-sql) once, then lets readers flip
// between games. Everything is computed by SQL in the browser from the site's database.
import { engine, dataRoomLink } from "/sql/engine.js";

const root = document.getElementById("ftd-calc");
const sqlBox = document.getElementById("ftd-sql");

const css = `
#ftd-calc { margin: 2rem 0; border-top: 3px double var(--color-ink); border-bottom: 1px solid var(--color-ink); padding: 1rem 0; }
#ftd-calc .k { font-family: var(--font-mono); font-size: .75rem; line-height: 1rem; letter-spacing: .06em; text-transform: uppercase; color: var(--color-muted); }
#ftd-calc .games { display: flex; flex-wrap: wrap; gap: .5rem; margin: .75rem 0 1rem; }
#ftd-calc .games button { font-family: var(--font-mono); font-size: .75rem; line-height: 1rem; letter-spacing: .04em; border: 1px solid var(--color-ink);
  background: none; color: var(--color-ink); padding: .25rem .5rem; cursor: pointer;
  transition: background-color 300ms var(--ease-base), color 300ms var(--ease-base), transform 300ms var(--ease-base); }
#ftd-calc .games button:hover, #ftd-calc .games button[aria-pressed="true"] { background: var(--color-ink); color: var(--color-paper); }
#ftd-calc .games button:active { transform: translateY(1px); }
#ftd-calc .games button:focus-visible { outline: 2px solid var(--color-press); outline-offset: 2px; }
#ftd-calc .line { font-size: 1rem; line-height: 1.5rem; color: var(--color-ink-soft); margin: 0 0 .75rem; }
#ftd-calc .line b { font-family: var(--font-headline); font-weight: 600; color: var(--color-ink); }
#ftd-calc .wrap { overflow-x: auto; }
#ftd-calc table { width: 100%; border-collapse: collapse; font-size: .875rem; line-height: 1.25rem; margin: 0; }
#ftd-calc th { font-family: var(--font-mono); font-weight: 500; font-size: .75rem; letter-spacing: .06em; color: var(--color-muted);
  text-align: right; padding: .5rem; border-bottom: 1px solid var(--color-ink); white-space: nowrap; }
#ftd-calc th:first-child, #ftd-calc td:first-child { text-align: left; }
#ftd-calc td { padding: .25rem .5rem; border-bottom: 1px dotted var(--color-rule-light); text-align: right; white-space: nowrap; }
#ftd-calc td.n { font-family: var(--font-headline); font-weight: 500; font-variant-numeric: tabular-nums; }
#ftd-calc td.big { font-weight: 600; color: var(--color-ink); }
#ftd-calc td .pos { font-family: var(--font-mono); font-size: .75rem; color: var(--color-muted); margin-left: .375rem; }
#ftd-calc tr.team td { font-family: var(--font-headline); font-weight: 600; text-transform: uppercase; letter-spacing: .04em; padding-top: 1rem; border-bottom: 1px solid var(--color-ink); text-align: left; }
#ftd-calc tr.dst td:first-child { color: var(--color-muted); font-style: italic; }
#ftd-calc .foot { display: flex; flex-wrap: wrap; justify-content: space-between; gap: .75rem; margin-top: .75rem; }
#ftd-calc .foot a { color: var(--color-ink); text-decoration: underline; text-underline-offset: 2px; transition: color 300ms var(--ease-base); }
#ftd-calc .foot a:hover { color: var(--color-press); }
#ftd-calc .sk { height: 1.5rem; margin-bottom: .375rem; background: var(--color-paper-dark); animation: ftd-pulse 1.4s var(--ease-base) infinite; }
#ftd-calc .err { color: var(--color-press); font-family: var(--font-mono); font-size: .75rem; }
@keyframes ftd-pulse { 50% { opacity: .35; } }
@media (prefers-reduced-motion: reduce) { #ftd-calc .sk { animation: none; } }
`;
document.head.append(Object.assign(document.createElement("style"), { textContent: css }));

// Fair American odds for a probability (no sportsbook margin).
const odds = (pct) => {
  const p = pct / 100;
  if (p <= 0) return "";
  return p < 0.5 ? `+${Math.round((100 * (1 - p)) / p)}` : `${-Math.round((100 * p) / (1 - p))}`;
};
const day = (d) => new Date(`${d}T12:00:00`).toLocaleDateString("en-US", { weekday: "short" });
const esc = (s) => String(s).replace(/[&<>"]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);

root.innerHTML = `<p class="k">Loading next week's games</p>${'<div class="sk"></div>'.repeat(8)}`;

try {
  const { run } = await engine();
  const r = await run(sqlBox.value, { maxRows: 5000 });
  const col = Object.fromEntries(r.cols.map((c, i) => [c, i]));
  const rows = r.rows.map((x) => Object.fromEntries(r.cols.map((c) => [c, x[col[c]]])));
  if (!rows.length) throw new Error("No upcoming games with betting lines yet.");
  const games = [...new Map(rows.map((x) => [x.game, x])).values()];

  root.innerHTML = `
    <p class="k">Week ${rows[0].week} · pick a game</p>
    <div class="games" role="group" aria-label="Games">${games
      .map((g, i) => `<button type="button" data-g="${i}" aria-pressed="false">${esc(g.game)} · ${day(g.game_date)}</button>`)
      .join("")}</div>
    <div class="game"></div>
    <div class="foot k">
      <span>Fair odds have no sportsbook margin. Players who haven't scored this season don't appear.</span>
      <a href="${dataRoomLink(sqlBox.value)}">Open this query in the Data Room</a>
    </div>`;

  const show = (i) => {
    root.querySelectorAll(".games button").forEach((b) => b.setAttribute("aria-pressed", String(Number(b.dataset.g) === i)));
    const g = games[i];
    const list = rows.filter((x) => x.game === g.game);
    const [away, home] = g.game.split(" @ ");
    const fav = g.spread_line > 0 ? home : away;
    const pts = Object.fromEntries(list.map((x) => [x.team, x.team_pts]));
    const expTds = list.reduce((s, x) => s + x.exp_tds, 0);
    const byTeam = [away, home].map((t) => list.filter((x) => x.team === t));
    root.querySelector(".game").innerHTML = `
      <p class="line">Total <b>${g.total_line}</b>, ${esc(fav)} by <b>${Math.abs(g.spread_line)}</b>.
        Expected points: ${esc(away)} <b>${pts[away]}</b>, ${esc(home)} <b>${pts[home]}</b>.
        About <b>${expTds.toFixed(1)}</b> touchdowns expected in the game.</p>
      <div class="wrap"><table>
        <thead><tr><th>Player</th><th>Season TDs</th><th>Share</th><th>First TD</th><th>Fair odds</th><th>Anytime</th><th>Fair odds</th></tr></thead>
        <tbody>${byTeam
          .map(
            (team) =>
              `<tr class="team"><td colspan="7">${esc(team[0]?.team ?? "")} · ${team.reduce((s, x) => s + x.exp_tds, 0).toFixed(2)} expected TDs</td></tr>` +
              team
                .map(
                  (x) => `<tr class="${x.position === "D/ST" ? "dst" : ""}">
                    <td>${esc(x.player)}${x.position !== "D/ST" ? `<span class="pos">${esc(x.position ?? "")}</span>` : ""}</td>
                    <td class="n">${x.season_tds ?? ""}</td>
                    <td class="n">${x.td_share_pct != null ? x.td_share_pct.toFixed(1) + "%" : ""}</td>
                    <td class="n big">${x.first_td_pct.toFixed(1)}%</td>
                    <td class="n">${odds(x.first_td_pct)}</td>
                    <td class="n big">${x.anytime_pct.toFixed(1)}%</td>
                    <td class="n">${odds(x.anytime_pct)}</td></tr>`,
                )
                .join(""),
          )
          .join("")}</tbody>
      </table></div>`;
  };
  root.querySelector(".games").addEventListener("click", (e) => {
    const b = e.target.closest("[data-g]");
    if (b) show(Number(b.dataset.g));
  });
  show(0);
} catch (err) {
  root.innerHTML = `<p class="err"></p>`;
  root.firstChild.textContent = `The calculator didn't load: ${String(err?.message ?? err)} Reload the page to try again.`;
}
