// The film room: turns the blanks on /film/ into SQL, and rows of nfl.plays into plays the TV can run
// (the Game and Row shapes in src/components/FieldAscii.astro).

// Each blank: [label in the sentence, SQL condition]. "" = no condition.
type Option = [string, string];
export const blanks: Record<string, Option[]> = {
  kind: [
    ["plays", ""],
    ["runs", "p.is_rush"],
    ["passes", "p.is_pass"],
    ["deep passes (2006 on)", "p.air_yards >= 20"],
    ["touchdowns", "p.touchdown and p.td_team = p.posteam"],
    ["interceptions", "p.interception"],
    ["sacks", "p.sack"],
    ["field goals", "p.play_type = 'field_goal'"],
    ["punts", "p.play_type = 'punt'"],
  ],
  down: [["any down", ""], ["1st", "p.down = 1"], ["2nd", "p.down = 2"], ["3rd", "p.down = 3"], ["4th", "p.down = 4"]],
  dist: [
    ["any distance", ""],
    ["1", "p.ydstogo = 1"],
    ["1 or 2", "p.ydstogo <= 2"],
    ["3 to 6", "p.ydstogo between 3 and 6"],
    ["7 to 10", "p.ydstogo between 7 and 10"],
    ["more than 10", "p.ydstogo > 10"],
  ],
  field: [
    ["anywhere on the field", ""],
    ["inside the 5", "p.yardline_100 <= 5"],
    ["in the red zone", "p.yardline_100 <= 20"],
    ["in the other team's half", "p.yardline_100 < 50"],
    ["in their own half", "p.yardline_100 > 50"],
    ["backed up inside their own 10", "p.yardline_100 >= 90"],
  ],
  score: [
    ["at any score", ""],
    ["tied", "p.score_differential = 0"],
    ["down 1 to 3", "p.score_differential between -3 and -1"],
    ["down 4 to 8", "p.score_differential between -8 and -4"],
    ["down 9 or more", "p.score_differential <= -9"],
    ["ahead", "p.score_differential > 0"],
  ],
  time: [
    ["at any time", ""],
    ["in the first half", "p.qtr <= 2"],
    ["in the 4th quarter", "p.qtr = 4"],
    ["in the last 2 minutes", "p.qtr = 4 and p.quarter_seconds_remaining <= 120"],
    ["in the last 30 seconds", "p.qtr = 4 and p.quarter_seconds_remaining <= 30"],
    ["in overtime", "p.qtr >= 5"],
  ],
  team: [
    ["any team", ""],
    ...["ARI Cardinals", "ATL Falcons", "BAL Ravens", "BUF Bills", "CAR Panthers", "CHI Bears", "CIN Bengals", "CLE Browns", "DAL Cowboys",
      "DEN Broncos", "DET Lions", "GB Packers", "HOU Texans", "IND Colts", "JAX Jaguars", "KC Chiefs", "LA Rams", "LAC Chargers", "LV Raiders",
      "MIA Dolphins", "MIN Vikings", "NE Patriots", "NO Saints", "NYG Giants", "NYJ Jets", "PHI Eagles", "PIT Steelers", "SEA Seahawks",
      "SF 49ers", "TB Buccaneers", "TEN Titans", "WAS Commanders"].map((t): Option => {
      const [code, name] = t.split(" ");
      return [`the ${name}`, `p.posteam = '${code}'`];
    }),
  ],
  season: [
    ...Array.from({ length: 28 }, (_, i): Option => [String(2026 - i), `p.season = ${2026 - i}`]),
    ["any year since 2020", "p.season >= 2020"],
    ["any year since 1999", "p.season >= 1999"],
  ],
};

export type Pick = Record<string, number>;
export const REEL = 40;

export const whereOf = (pick: Pick, keys = ["season", "team", "kind", "down", "dist", "field", "score", "time"]) => keys.map((k) => blanks[k][pick[k]][1]).filter(Boolean);

// everything the TV needs to run a play
const COLS = `p.game_id, p.play_id, p.season, p.week, p.season_type,
       p.home_team, p.away_team, p.posteam, p.defteam, p.td_team,
       p.qtr, p.clock, p.down, p.ydstogo, p.yardline_100,
       p.posteam_score, p.defteam_score, p.play_type, p.yards_gained,
       p.is_pass, p.shotgun, p.qb_scramble, p.complete_pass, p.sack,
       p.interception, p.touchdown, p.safety, p.air_yards,
       p.pass_location, p.run_location, p.field_goal_result,
       p.kick_distance, p.wp, p.wpa, p.description,
       ru.position as rusher_position, re.position as receiver_position`;
const FROM = `from nfl.plays p
left join nfl.players ru on ru.player_id = p.rusher_id
left join nfl.players re on re.player_id = p.receiver_id`;

export function filmSQL(pick: Pick): string {
  return `-- Biggest swings in win chance first
select ${COLS},
       count(*) over () as found
${FROM}
where ${whereOf(pick).join("\n  and ")}
  and p.down is not null
  and p.play_type in ('run', 'pass', 'punt', 'field_goal', 'qb_kneel')
  and not coalesce(p.fumble_lost, false)
order by abs(p.wpa) desc nulls last, p.game_id, p.play_id
limit ${REEL}`;
}
export const playSQL = (p: { season: number; game_id: string; play_id: number }) =>
  `select ${COLS}\n${FROM}\nwhere p.season = ${p.season} and p.game_id = '${p.game_id}' and p.play_id = ${p.play_id}`;

export type DbPlay = Record<string, any>;
export type Team = { name: string; color: string; color2: string };

// Codes the official descriptions use that differ from the database's.
const ALIAS: Record<string, string> = { ARZ: "ARI", BLT: "BAL", CLV: "CLE", HST: "HOU", SL: "LA", STL: "LA", LAR: "LA", SD: "LAC", OAK: "LV", JAC: "JAX" };
export const nth = (n: number) => ["1st", "2nd", "3rd", "4th"][n - 1];
const mod2 = (n: number) => (n % 2 ? 1 : -1);

const hex = (c: string) => [1, 3, 5].map((i) => parseInt(c.slice(i, i + 2), 16));
const luma = (c: string) => { const [r, g, b] = hex(c); return (0.299 * r + 0.587 * g + 0.114 * b) / 255; };
// Dark team colors get lifted toward chalk so the win chance bar shows up on the board.
export function onBoard(c: string): string {
  let rgb = hex(c);
  const out = () => "#" + rgb.map((v) => Math.round(v).toString(16).padStart(2, "0")).join("");
  while (luma(out()) < 0.42) rgb = rgb.map((v) => v + (236 - v) * 0.12);
  return out();
}

export const situation = (p: DbPlay) => {
  const goal = p.ydstogo >= p.yardline_100;
  const at = p.yardline_100 === 50 ? "the 50" : p.yardline_100 > 50 ? `${p.posteam} ${100 - p.yardline_100}` : `${p.defteam} ${p.yardline_100}`;
  return `${nth(p.down)} & ${goal ? "Goal" : p.ydstogo} at ${at}`;
};
export const clockOf = (p: DbPlay) => `${p.qtr >= 5 ? "OT" : nth(p.qtr)} ${String(p.clock).replace(/^0(?=\d)/, "")}`;

export function tidy(text: string): string {
  return text
    .replace(/^\s*(\([^)]*\)\s*)+/, "")            // (1:12) (Shotgun)
    .replace(/\b\d{1,2}-(?=[A-Z])/g, "")            // jersey numbers
    .replace(/\s*\[[^\]]*\]/g, "")                  // [pressure by]
    .replace(/\s+/g, " ")
    .trim();
}

export function toGame(p: DbPlay, teams: Record<string, Team>) {
  const x = 100 - p.yardline_100, off = p.posteam, def = p.defteam, home = p.home_team, away = p.away_team;
  const loc = p.pass_location ?? p.run_location;
  const side = loc === "left" ? -1 : loc === "right" ? 1 : mod2(p.play_id);
  const td = !!p.touchdown && p.td_team === off, defTD = !!p.touchdown && p.td_team === def;
  const row: Record<string, any> = {
    team: off, x, gain: p.yards_gained ?? 0, toGain: p.ydstogo >= p.yardline_100 ? null : x + p.ydstogo, down: situation(p), clock: clockOf(p),
    text: tidy(p.description ?? ""), td, defTD, side, endDrive: true, still: true, shotgun: !!p.shotgun,
  };

  if (p.play_type === "field_goal") Object.assign(row, { kind: "fg", good: p.field_goal_result === "made", kick: kickEnd(p, x, td, defTD) });
  else if (p.play_type === "punt") Object.assign(row, { kind: "punt", punt: p.kick_distance ?? 40, kick: kickEnd(p, x, td, defTD) });
  else if (p.play_type === "qb_kneel") row.kind = "kneel";
  else if (p.sack) row.kind = "sack";
  else if (p.interception) Object.assign(row, { kind: "turnover", action: "pass" }, pickSpots(p, x, side, loc, defTD));
  else if (p.qb_scramble || (p.play_type === "run" && p.rusher_position === "QB")) row.kind = "qbrun";
  else if (p.play_type === "run") row.kind = "run";
  else {
    row.kind = p.complete_pass ? "pass" : "inc";
    const pos = p.receiver_position;
    row.target = pos === "RB" || pos === "FB" ? "RB" : pos === "TE" ? "TE" : "WR";
    if (p.air_yards !== null) row.air = p.air_yards;
  }

  // score as [away, home], before and after
  const oi = off === home ? 1 : 0, score = [0, 0], after = [0, 0];
  score[oi] = after[oi] = p.posteam_score; score[1 - oi] = after[1 - oi] = p.defteam_score;
  if (td) after[oi] += 6;
  else if (defTD) after[1 - oi] += 6;
  else if (p.safety) after[1 - oi] += 2;
  else if (row.kind === "fg" && row.good) after[oi] += 3;
  const homeWP = (wp: number) => Math.min(1, Math.max(0, off === home ? wp : 1 - wp));
  const wp = p.wp ?? 0.5;
  Object.assign(row, { score, after, wp: homeWP(wp) });

  const lead = p.posteam_score - p.defteam_score;
  const look = (code: string, white: boolean) => {
    const t = teams[code];
    return { jersey: white ? "#f6f3ec" : t.color, helmet: t.color, stripe: t.color2, pants: white ? t.color : "#e4e0d6", zone: [t.name.toUpperCase(), t.color] as [string, string], bar: onBoard(t.color) };
  };
  const looks = { [away]: look(away, true), [home]: look(home, false) };
  // two teams in nearly the same color: the home side of the bar takes its second color
  const [ca, ch] = [hex(looks[away].bar), hex(looks[home].bar)];
  if (Math.hypot(...ca.map((v, i) => v - ch[i])) < 70) looks[home].bar = onBoard(teams[home].color2);
  const paint = looks[home].zone;
  return {
    db: p, slug: `${p.game_id}-${p.play_id}`, title: "", date: "", away, home, final: "",
    intro: `${teams[off].name} ball, ${lead === 0 ? "tied" : lead > 0 ? `up ${lead}` : `down ${-lead}`}.`,
    teams: looks,
    engine: "new", zones: [paint, paint], midfield: paint, plays: [row],
    wpSource: "nflverse", wpNote: "Win probability: nflverse's estimate, before and after the play", wpFinal: homeWP(wp + (p.wpa ?? 0)),
  };
}

// Yard lines in a play's description ("at CHI 35", "to 50"), as yards from the offense's own goal line.
const SPOT = "(?:([A-Z]{2,3}) (-?\\d+)|50)\\b";
const yardIn = (p: DbPlay, m: RegExpMatchArray | null | undefined): number | null => {
  if (!m) return null;
  if (!m[1]) return 50;
  const c = ALIAS[m[1]] ?? m[1];
  return c === p.posteam ? Number(m[2]) : c === p.defteam ? 100 - Number(m[2]) : null;
};
const firstSpot = (text: string, before: string) => text.match(new RegExp(` ${before} ${SPOT}`));
// where a return ended: "to CHI 35 for 13 yards", "pushed ob at CIN 46 for 31 yards" (the last one, after any lateral)
const lastStop = (text: string) => [...text.matchAll(new RegExp(` (?:to|ob at) ${SPOT} for `, "g"))].pop();

// How a kick ended. Punts and blocked or missed kicks can be run back, by either team.
function kickEnd(p: DbPlay, x: number, td: boolean, defTD: boolean) {
  const text = tidy(p.description ?? ""), punt = p.play_type === "punt", y = p.play_id % 7 - 3;
  // (penalties after the play have yard lines of their own)
  const tail = (from: RegExp) => { const i = text.search(from); return i < 0 ? "" : text.slice(i).split(/PENALTY|Penalty/)[0]; };
  const goal = td ? 104 : defTD ? -4 : null, oob = (t: string) => / ob at /.test(t);
  if (/(punt|field goal) is BLOCKED/.test(text)) {
    const t = tail(/recovered by/i), at = yardIn(p, firstSpot(t, "at"));
    if (at === null) return { how: "blocked" };
    const by = t.match(/recovered by ([A-Z]{2,3})/i)?.[1] ?? "", off = (ALIAS[by] ?? by) === p.posteam;
    return { how: "blocked", at: [at, y], to: [goal ?? yardIn(p, lastStop(t)) ?? at, y], off, oob: oob(t) };
  }
  if (!punt) {
    if (p.field_goal_result === "made") return { how: "good" };
    const t = tail(/Holder/), end = lastStop(t), at = yardIn(p, firstSpot(t, "at"));
    if (defTD || end) return { how: "return", at: [Math.min(at ?? 106, 109), y], to: [goal ?? yardIn(p, end) ?? 95, y], oob: oob(t) };
    return { how: "miss", wide: /wide left|left upright/i.test(text) ? -1 : /wide right|right upright/i.test(text) ? 1 : undefined };
  }
  const t = tail(/ punts /), end = lastStop(t), land = Math.min(108, yardIn(p, firstSpot(t, "to")) ?? x + (p.kick_distance ?? 40));
  if (end || goal !== null) return { how: "return", at: [land, y], to: [goal ?? yardIn(p, end) ?? land, y], oob: oob(t) };
  if (/touchback|to end zone/i.test(t)) return { how: "touchback" };
  if (/fair catch|MUFFS/.test(t)) return { how: "fair", at: [land, y], to: [land, y] };
  return { how: /out of bounds/.test(t) ? "oob" : "downed", at: [land, y] };
}

// Where an interception happened and where the return ended, read from the play's description.
function pickSpots(p: DbPlay, x: number, side: number, loc: string | null, defTD: boolean) {
  const text = tidy(p.description ?? ""), tail = text.slice(Math.max(0, text.indexOf("INTERCEPTED"))).split("PENALTY")[0];
  const at = yardIn(p, firstSpot(tail, "at")) ?? Math.min(105, x + (p.air_yards ?? 12));
  let to = defTD ? -4 : yardIn(p, lastStop(tail)) ?? at;
  if (Math.abs(to - at) < 1) to = at - 0.5; // the old engine needs him to take a step
  const y = loc === "middle" ? 0 : side * 9;
  return { at: [at, y], to: [to, y * 0.7], who: loc === "middle" ? "FS" : side < 0 ? "CB1" : "CB2" };
}
