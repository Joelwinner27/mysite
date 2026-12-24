// The database, for page scripts. The engine lives in public/, so it's loaded by full address, the first time it's needed.
import type { DbPlay, Team } from "./film";

let loaded: Promise<any> | undefined, teams: Promise<Record<string, Team>> | undefined;
const lib = () => (loaded ??= import(/* @vite-ignore */ new URL("/sql/engine.js", location.href).href));

export async function query(sql: string, maxRows: number): Promise<DbPlay[]> {
  const { run } = await (await lib()).engine();
  const r = await run(sql, { maxRows });
  return r.rows.map((row: any[]) => Object.fromEntries(r.cols.map((c: string, i: number) => [c, row[i]])));
}
export const getTeams = () => (teams ??= query("select team, nickname as name, color, color2 from nfl.teams", 100)
  .then((rows) => Object.fromEntries(rows.map((t) => [t.team, t as unknown as Team])))
  .catch((e) => { teams = undefined; throw e; }));
export const dataRoom = async (sql: string): Promise<string> => (await lib()).dataRoomLink(sql);
