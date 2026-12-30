// The database, for page scripts. The engine lives in public/, so it's loaded by full address, the first time it's needed.
import type { DbPlay, Team } from "./film";

let loaded: Promise<any> | undefined, teams: Promise<Record<string, Team>> | undefined;
const lib = () => (loaded ??= import(/* @vite-ignore */ new URL("/sql/engine.js", location.href).href).catch((e) => { loaded = undefined; throw e; }));

export async function query(sql: string, maxRows: number): Promise<DbPlay[]> {
  const { run } = await (await lib()).engine();
  const r = await run(sql, { maxRows });
  return r.rows.map((row: any[]) => Object.fromEntries(r.cols.map((c: string, i: number) => [c, row[i]])));
}
// The same question on nfl.plays_tv: the plays since 2020 with only the columns the TV's questions use (3.6 MB, not 25).
// The SQL people see keeps saying nfl.plays. Older seasons, descriptions and anything else it can't do go to nfl.plays.
export async function quickQuery(sql: string, maxRows: number): Promise<DbPlay[]> {
  const { catalog } = await (await lib()).engine(), from = Number(sql.match(/p\.season (?:>=|=) (\d{4})/)?.[1]);
  if (catalog.schemas.nfl.plays_tv && from >= 2020 && !sql.includes("p.description")) {
    try { return await query(sql.replace(/\bnfl\.plays\b/g, "nfl.plays_tv"), maxRows); } catch (e) { console.warn("plays_tv:", e); }
  }
  return query(sql, maxRows);
}
export const getTeams = () => (teams ??= query("select team, nickname as name, color, color2 from nfl.teams", 100)
  .then((rows) => Object.fromEntries(rows.map((t) => [t.team, t as unknown as Team])))
  .catch((e) => { teams = undefined; throw e; }));
// Get going before anyone asks: the database itself, then the plays most questions look through.
export const warm = () => { getTeams().catch(() => {}); };
export const warmPlays = () => { warm(); lib().then((l) => l.engine()).then((e) => e.preload(e.catalog.schemas.nfl.plays_tv ? "nfl.plays_tv" : "nfl.plays", 2020)).catch(() => {}); };
export const dataRoom = async (sql: string): Promise<string> => (await lib()).dataRoomLink(sql);
