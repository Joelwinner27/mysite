// The question any play asks ("4th and 1. How often do teams get it?"), and the SQL that answers it with every play
// like it, sorted into piles. The question only names what the SQL matches on, so the answer is never about something else.
import { hasPage } from "../data/site";
import { blanks, nth, whereOf, type DbPlay, type Pick, type Team } from "./film";

export type By = "how" | "late" | "team";
// The yes or no behind a question, which the next questions split up: "They get it", got it / stopped.
type Hit = { sql: string; they: string; yes: string; no: string; best: string };
export type Ask = {
  name: string;                                  // the situation: "3rd and 1"
  q: string;                                     // the whole question
  key?: string;                                  // its name in a link; a search has its blanks (pick) instead
  pick?: Pick;
  by?: By;                                       // split by run or throw, by quarter, or by team
  where: string[];                               // which plays, before narrowing
  narrow: Pick;                                  // where the narrowing starts: team, score, time and season (as in the search blanks)
  piles: [label: string, sql: string][];         // first match wins; the last one is everything else
  pairs?: boolean;                               // piles come in twos, and each share is out of its two
  hit?: Hit;
  noHow?: boolean;                               // run or throw doesn't apply
  splits?: By[];                                 // which ways it can be split, when it isn't all of them
  steps?: string[];                              // the keys of nearby situations to ask about next
  src?: (season: string) => string;              // where the plays come from, when it isn't simply every play
  who?: string;                                  // the team a play belongs to, when it isn't the offense
  noun?: [one: string, many: string];            // what's being counted, when it isn't plays
  post?: { text: string; href: string };         // my post about it
  say: (pct: (...i: number[]) => string) => string; // the answer, from each pile's share
};

// What an answer can be narrowed by, while looking at the dots.
export const NARROW = ["team", "score", "time", "season"];
const ALL: Pick = { team: 0, score: 0, time: 0, season: blanks.season.findIndex(([l]) => l === "any year since 2020") };
export const spanOf = (n: Pick) => { const l = blanks.season[n.season][0]; return /^\d/.test(l) ? `in ${l}` : l.replace("any year ", ""); };

const TD = "p.touchdown and p.td_team = p.posteam", GOT = `(p.first_down or (${TD}))`, GO = "p.play_type in ('run', 'pass')",
  RUN = "p.play_type = 'run'"; // scrambles count as runs, like on the TV
const YARDS: Ask["piles"] = [["lost yards", "p.yards_gained < 0"], ["0 to 3", "p.yards_gained <= 3"], ["4 to 9", "p.yards_gained <= 9"], ["10 to 19", "p.yards_gained <= 19"], ["20 or more", ""]];

const IS_GOT: Hit = { sql: GOT, they: "they get it", yes: "got it", no: "stopped", best: "Who's best at it?" };
const IS_TD: Hit = { sql: TD, they: "they score", yes: "touchdown", no: "no score", best: "Who's best at it?" };
const IS_FAR: Hit = { sql: "p.yards_gained >= 10", they: "they gain 10 or more", yes: "10 or more", no: "under 10", best: "Who does it most?" };
const IS_GOOD: Hit = { sql: "p.field_goal_result = 'made'", they: "it's good", yes: "good", no: "no good", best: "Which team is best at it?" };
const IS_GO: Hit = { sql: GO, they: "they go for it", yes: "went for it", no: "kicked", best: "Who goes for it the most?" };
const NEXT: Record<By, (h: Hit) => string> = { how: () => "Run it or throw it?", late: () => "Does it change in the 4th quarter?", team: (h) => h.best };

export function askAbout(p: DbPlay): Ask | null {
  const { down, ydstogo: togo, yardline_100: yl } = p, goal = togo >= yl, narrow = ALL;
  if (!down || !["run", "pass", "punt", "field_goal"].includes(p.play_type)) return null;
  const long = goal ? yl > 10 : togo > 10, n = goal ? yl : togo;
  const spot = goal ? (long ? "goal from outside the 10" : `goal at the ${yl}`) : long ? "more than 10" : String(togo);
  const dist = goal ? ["p.ydstogo >= p.yardline_100", long ? "p.yardline_100 > 10" : `p.yardline_100 = ${yl}`] : ["p.ydstogo < p.yardline_100", long ? "p.ydstogo > 10" : `p.ydstogo = ${togo}`];
  const name = `${nth(down)} and ${spot}`, base = [`p.down = ${down}`, ...dist];
  const keyOf = (d: number, m: number) => `${nth(d)}-and-${goal ? "goal-at-" : ""}${m > 10 ? "11-plus" : m}`, key = keyOf(down, n);

  if (p.play_type === "field_goal") {
    const far = p.kick_distance ?? yl + 18, at = `Field goal from ${far} yards`, kick = (d: number) => (far + d < 20 || far + d > 62 ? [] : [`field-goal-from-${far + d}`]);
    return { name: at, q: `${at}. How often is it good?`, key: `field-goal-from-${far}`, narrow, where: ["p.play_type = 'field_goal'", `p.kick_distance between ${far - 1} and ${far + 1}`],
      piles: [["good", IS_GOOD.sql], ["no good", ""]], hit: IS_GOOD, noHow: true, steps: [...kick(5), ...kick(-5)], say: (pct) => `From about there, it's good ${pct(0)} of the time.` };
  }
  if (p.play_type === "punt") {
    const lo = Math.max(1, yl - 5), hi = Math.min(99, yl + 5), at = yl === 50 ? "midfield" : yl > 50 ? `their own ${100 - yl}` : `the other team's ${yl}`;
    return { name: `${name}, around ${at}`, q: `${name}, around ${at}. Who goes for it?`, key: `${key}-with-${yl}-to-score`, narrow, where: [...base, `p.yardline_100 between ${lo} and ${hi}`, "p.play_type in ('run', 'pass', 'punt', 'field_goal')"],
      piles: [["went for it", GO], ["kicked a field goal", "p.play_type = 'field_goal'"], ["punted", ""]], hit: IS_GO, noHow: true, steps: [key], say: (pct) => `Teams go for it ${pct(0)} of the time.` };
  }
  const steps: string[] = [];
  if (n < 10) steps.push(keyOf(down, n + 1)); // a yard farther
  if (down === 3) steps.push(keyOf(4, n));
  if (down === 4) steps.push(keyOf(3, n));
  if (down < 3) steps.push(keyOf(down + 1, n));
  if (down >= 3) return { name, q: `${name}. How often do teams ${goal ? "score" : "get it"}?`, key, narrow, where: [...base, GO], steps,
    piles: goal ? [["touchdown", TD], ["stopped", ""]] : [["got it", GOT], ["stopped", ""]], hit: goal ? IS_TD : IS_GOT, say: (pct) => `They ${goal ? "score" : "get it"} ${pct(0)} of the time${down === 4 ? " when they go for it" : ""}.` };
  const rest = { name, key, narrow, where: [...base, GO], steps };
  if (goal && !long) return split({ ...rest, q: "", piles: [], hit: IS_TD, say: () => "" }, "how");
  return { ...rest, q: `${name}. How far does a play usually go?`, piles: YARDS, hit: IS_FAR, say: (pct) => `Only ${pct(3, 4)} go 10 yards or more. ${pct(0, 1)} go 3 or fewer.` };
}

// The same plays, split another way.
export function split(a: Ask, by: By): Ask {
  const h = a.hit!, two = (x: string, xsql: string, y: string): Ask["piles"] => [[`${x}, ${h.yes}`, `${xsql} and ${h.sql}`], [`${x}, ${h.no}`, xsql], [`${y}, ${h.yes}`, h.sql], [`${y}, ${h.no}`, ""]];
  const same = { ...a, by, q: `${a.name}. ${NEXT[by](h)}`, pairs: by !== "team" };
  if (by === "how") return { ...same, piles: two("run", RUN, "throw"), say: (pct) => `On runs, ${h.they} ${pct(0, 0, 1)} of the time. On throws, ${pct(2, 2, 3)}.` };
  if (by === "late") return { ...same, piles: two("quarters 1 to 3", "p.qtr < 4", "4th and OT"), say: (pct) => `Through three quarters, ${h.they} ${pct(0, 0, 1)} of the time. After that, ${pct(2, 2, 3)}.` };
  return { ...same, piles: [], say: () => "" }; // (the piles are teams, so they come from the data)
}

const splitsOf = (a: Ask): By[] => (!a.hit ? [] : a.splits ?? (a.noHow ? ["late", "team"] : ["how", "late", "team"]));

// What to ask after an answer: the same plays split another way, then the situations next door.
// plays: how many the answer had, so "who's best" only comes up when most teams have enough of them.
// timed: already narrowed to a part of the game, so the 4th quarter question has no two sides left.
export function nextFor(a: Ask, plays = Infinity, timed = false): Ask[] {
  const same = splitsOf(a).filter((by) => by !== a.by && !(by === "late" && timed) && !(by === "team" && plays < ENOUGH * 32)).map((by) => split(a, by));
  const near = (a.steps ?? []).flatMap((key) => askFrom(key) ?? []);
  return [...same, ...near];
}

// ---------- questions people might not think of ----------
const inGame = "p.qtr, p.quarter_seconds_remaining desc, p.play_id";
const FIRST_TD: Partial<Ask> = {
  who: "p.td_team", noun: ["game", "games"], post: { text: "My post: who scores the first touchdown?", href: "/analysis/first-touchdown/" },
  src: (season) => `-- the first touchdown of every game, with the scorer's position and the final score
  select p.*, pl.position, case when p.td_team = p.home_team then g.result else -g.result end as won_by
  from nfl.plays p
  left join nfl.players pl on pl.player_id = case when p.play_type = 'pass' then p.receiver_id else p.rusher_id end
  left join nfl.games g on g.game_id = p.game_id
  where ${season} and p.touchdown
  qualify row_number() over (partition by p.game_id order by ${inGame}) = 1`,
};
const PASS_FIRST: Hit = { sql: "p.play_type = 'pass'", they: "they throw it", yes: "throw", no: "run", best: "Who comes out throwing?" };
const FIRST_PLAY: Partial<Ask> = {
  noun: ["first play", "first plays"],
  src: (season) => `-- every team's first run or pass of every game
  select p.*
  from nfl.plays p
  where ${season} and ${GO}
  qualify row_number() over (partition by p.game_id, p.posteam order by ${inGame}) = 1`,
};
const AHEAD: Partial<Ask> & { piles: Ask["piles"]; say: Ask["say"] } = {
  pairs: true, piles: [["behind, run", `p.score_differential < 0 and ${RUN}`], ["behind, throw", "p.score_differential < 0"], ["ahead, run", RUN], ["ahead, throw", ""]],
  say: (pct) => `Ahead, they run it ${pct(2, 2, 3)} of the time. Behind, ${pct(0, 0, 1)}.`,
};
const PICKS: Record<string, Partial<Ask> & Pick4> = {
  "first-td": { ...FIRST_TD, name: "First touchdown", q: "Who scores the first touchdown?", steps: ["first-td-wins", "first-td-when"],
    piles: [["receiver", "p.td_team = p.posteam and p.position = 'WR'"], ["tight end", "p.td_team = p.posteam and p.position = 'TE'"], ["running back", "p.td_team = p.posteam and p.position in ('RB', 'FB')"], ["quarterback", "p.td_team = p.posteam and p.position = 'QB'"], ["defense, kicks, other", ""]],
    say: (pct) => `A receiver ${pct(0)} of the time, a running back ${pct(2)}.` },
  "first-td-wins": { ...FIRST_TD, name: "First touchdown", q: "Does the team with the first touchdown usually win?", steps: ["first-td", "first-td-when"],
    piles: [["won", "p.won_by > 0"], ["lost", "p.won_by < 0"], ["tied", "p.won_by = 0"], ["not final yet", ""]], say: (pct) => { const won = pct(0), v = parseFloat(won); return v === 50 ? "It's a coin flip, 50%." : `${v > 50 ? "Yes," : "No, only"} ${won} of the time.`; } },
  "first-td-when": { ...FIRST_TD, name: "First touchdown", q: "How long does the first touchdown take?", steps: ["first-td", "first-td-wins"],
    piles: [["first 5 minutes", "p.qtr = 1 and p.quarter_seconds_remaining >= 600"], ["rest of the 1st", "p.qtr = 1"], ["2nd quarter", "p.qtr = 2"], ["after halftime", ""]], say: (pct) => `It comes in the 1st quarter ${pct(0, 1)} of the time.` },
  "first-play": { ...FIRST_PLAY, name: "First play of a game", q: "What do teams call on their first play of a game?", hit: PASS_FIRST, splits: ["team"], steps: ["first-play-yards"],
    piles: [["run", RUN], ["throw", ""]], say: (pct) => `They run it ${pct(0)} of the time.` },
  "first-play-yards": { ...FIRST_PLAY, name: "First play of a game", q: "How far does a team's first play go?", steps: ["first-play"],
    piles: YARDS, say: (pct) => `Only ${pct(3, 4)} go 10 yards or more. ${pct(0, 1)} go 3 or fewer.` },
  "when-ahead": { ...AHEAD, name: "Ahead or behind", q: "Do teams run more once they're ahead?", where: [GO, "p.score_differential <> 0"], steps: ["when-ahead-late"] },
  "when-ahead-late": { ...AHEAD, name: "Ahead or behind, 4th quarter", q: "Do teams run more when they're ahead in the 4th quarter?", where: [GO, "p.score_differential <> 0", "p.qtr = 4"], steps: ["when-ahead"] },
  "overtime": { name: "Overtime", q: "How do teams win in overtime?", noun: ["game", "games"], who: "case when p.touchdown then p.td_team else p.posteam end",
    src: (season) => `-- the last score of every overtime game that had a winner
  select p.*
  from nfl.plays p
  join nfl.games g on g.game_id = p.game_id and g.result <> 0
  where ${season} and p.qtr >= 5 and (p.touchdown or p.safety or p.field_goal_result = 'made')
  qualify row_number() over (partition by p.game_id order by p.qtr desc, p.quarter_seconds_remaining, p.play_id desc) = 1`,
    piles: [["field goal", "p.play_type = 'field_goal'"], ["touchdown pass", "p.play_type = 'pass' and p.td_team = p.posteam"], ["touchdown run", "p.play_type = 'run' and p.td_team = p.posteam"], ["defense or kicks", ""]],
    say: (pct) => `With a field goal ${pct(0)} of the time.` },
};
type Pick4 = { name: string; q: string; piles: Ask["piles"]; say: Ask["say"] };
// the ones to start from
export const starters = () => ["first-td", "first-play", "when-ahead", "overtime"].map((key) => askFrom(key)!);

// ---------- links ----------
function askFrom(key: string): Ask | null {
  if (Object.hasOwn(PICKS, key)) return { key, narrow: ALL, where: [], ...PICKS[key] };
  let m = key.match(/^field-goal-from-(\d\d)$/);
  if (m) return askAbout({ play_type: "field_goal", down: 4, ydstogo: 1, yardline_100: Number(m[1]) - 18, kick_distance: Number(m[1]) } as DbPlay);
  m = key.match(/^([1-4])(?:st|nd|rd|th)-and-(goal-at-)?(\d+)(?:-plus)?(?:-with-(\d+)-to-score)?$/);
  if (!m || Number(m[3]) < 1 || Number(m[3]) > 11) return null;
  const n = Number(m[3]), yl = m[4] ? Number(m[4]) : m[2] ? n : 50;
  if (yl < 1 || yl > 99) return null;
  return askAbout({ play_type: m[4] ? "punt" : "run", down: Number(m[1]), ydstogo: m[2] ? yl : n, yardline_100: yl } as DbPlay);
}
// An answer's place on the trail: the question without its narrowing.
export const idOf = (a: Ask) => toParams(a, a.key ? ALL : Object.fromEntries(NARROW.map((k) => [k, 0]))).toString();
export function toParams(a: Ask, narrow: Pick): URLSearchParams {
  const q = new URLSearchParams(), label = (k: string, i: number) => blanks[k][i][0];
  if (a.key) q.set("ask", a.key); else for (const k of ["kind", "down", "dist", "field"]) if (a.pick![k]) q.set(k, label(k, a.pick![k]));
  if (a.by && !(a.key && askFrom(a.key)?.by === a.by)) q.set("by", a.by);
  for (const k of NARROW) if (a.key ? narrow[k] !== ALL[k] : narrow[k] || k === "season") q.set(k, label(k, narrow[k]));
  return q;
}
export function fromParams(q: URLSearchParams): { ask: Ask; narrow: Pick } | null {
  const keys = Object.keys(blanks), key = q.get("ask"), by = q.get("by") as By | null;
  if (q.has("post") || !(key || keys.some((k) => q.has(k)))) return null;
  const at = (k: string, none: number) => { const i = blanks[k].findIndex(([l]) => l === q.get(k)); return i < 0 ? none : i; };
  const base = key ? askFrom(key) : askSearch(Object.fromEntries(keys.map((k) => [k, at(k, 0)])));
  if (!base) return null;
  const ask = by && splitsOf(base).includes(by) ? split(base, by) : base;
  return { ask, narrow: Object.fromEntries(NARROW.map((k) => [k, at(k, key ? ALL[k] : 0)])) };
}

// A search from the blanks, as piles.
export function askSearch(pick: Pick): Ask {
  const kind = blanks.kind[pick.kind][0], down = pick.down, l = (k: string) => blanks[k][pick[k]][0];
  const name = [kind[0].toUpperCase() + kind.slice(1).replace(" (2006 on)", ""), down ? `on ${l("down")} down` : "", pick.dist ? `with ${l("dist")} to go` : "", pick.field ? l("field") : ""].filter(Boolean).join(" ");
  const ask = (piles: Ask["piles"], say: Ask["say"], hit?: Hit, noHow = kind !== "plays"): Ask => ({
    name, q: `${name}.`, pick, piles, say, hit, noHow, narrow: Object.fromEntries(NARROW.map((k) => [k, pick[k]])),
    where: [...whereOf(pick, ["kind", "down", "dist", "field"]), "p.down is not null", "p.play_type in ('run', 'pass', 'punt', 'field_goal', 'qb_kneel')"],
  });
  if (kind === "field goals") return ask([["good", IS_GOOD.sql], ["no good", ""]], (pct) => `${pct(0)} were good.`, IS_GOOD);
  if (kind === "punts") return ask([["blocked", "p.description ilike '%BLOCKED%'"], ["under 40 yards", "p.kick_distance < 40"], ["40 to 49", "p.kick_distance < 50"], ["50 or more", ""]], (pct) => `${pct(3)} went 50 yards or more.`);
  if (kind.startsWith("deep")) return ask([["caught", "p.complete_pass"], ["picked off", "p.interception"], ["incomplete", ""]], (pct) => `${pct(0)} were caught, ${pct(1)} were picked off.`, { sql: "p.complete_pass", they: "they're caught", yes: "caught", no: "not caught", best: "Which team is best at it?" });
  if (kind === "touchdowns") return ask([["runs", RUN], ["passes", ""]], (pct) => `${pct(0)} came on the ground, ${pct(1)} through the air.`);
  if (kind === "interceptions") return ask([["short throws", "p.air_yards < 10"], ["10 to 19 yards", "p.air_yards < 20"], ["20 or more", "p.air_yards >= 20"], ["unknown", ""]], (pct) => `${pct(2)} came on throws of 20 yards or more.`);
  if (kind === "sacks") return ask([["1st down", "p.down = 1"], ["2nd", "p.down = 2"], ["3rd", "p.down = 3"], ["4th", ""]], (pct) => `${pct(2, 3)} came on 3rd or 4th down.`);
  if (down === 4 && kind === "plays") return ask([["went, got it", `${GO} and ${GOT}`], ["went, stopped", GO], ["field goal", "p.play_type = 'field_goal'"], ["punt or kneel", ""]], (pct) => `Teams went for it ${pct(0, 1)} of the time, and got it on ${pct(0, 0, 1)} of those.`, IS_GO, true);
  if (down >= 3) return ask([["got it", GOT], ["stopped", ""]], (pct) => `They got it ${pct(0)} of the time.`, IS_GOT);
  return ask(YARDS, (pct) => `${pct(3, 4)} went 10 yards or more.`, IS_FAR);
}

// The rows behind the dots, put into words.
export function answerOf(ask: Ask, narrow: Pick, rows: DbPlay[], teams: Record<string, Team>) {
  const span = spanOf(narrow), byTeam = ask.by === "team", first = (i: number) => rows.find((r) => r.pile === i);
  const labels = byTeam ? Array.from({ length: 6 }, (_, i) => { const t = first(i)?.posteam; return t && i === 5 ? `${t}, last` : t ?? ""; }) : ask.piles.map(([l]) => l);
  const counts = labels.map((_, i): number => first(i)?.n ?? 0), all = counts.reduce((a, b) => a + b, 0);
  const share = (a: number, b: number) => { const v = b ? (a / b) * 100 : 0; return `${v > 0 && v < 1 ? "under 1" : v < 100 && v > 99 ? "over 99" : Math.round(v)}%`; };
  // pct(i): that pile's share of everything. pct(0, 1): two piles together. pct(0, 0, 1): pile 0 out of piles 0 and 1.
  const pct = (...i: number[]) => { const [a, b] = i.length === 3 ? [counts[i[0]], counts[i[1]] + counts[i[2]]] : [i.reduce((s, j) => s + counts[j], 0), all]; return share(a, b); };
  const shareOf = (i: number) => (byTeam ? share(first(i)?.hits ?? 0, counts[i]) : ask.pairs ? pct(i, i - (i % 2), i - (i % 2) + 1) : pct(i));
  const [one, many] = ask.noun ?? ["play", "plays"];
  let answer = ask.say(pct), count = `${all.toLocaleString("en-US")} ${all === 1 ? one : many} ${span}${rows.length < all ? `, ${rows.length.toLocaleString("en-US")} of them drawn` : ""}.${all < 30 ? " That's a small sample." : ""}`;
  if (!all) { answer = byTeam ? `No team has ${ENOUGH} of these. Loosen one of these.` : "No plays match. Loosen one of these."; count = ""; }
  else if (byTeam) {
    const top = counts.findIndex((n) => n > 0), name = (i: number) => teams[first(i)!.posteam].name;
    const few = rows[0].teams > 1 && rows[0].teams < 32 ? `Of the ${rows[0].teams} teams with enough ${many}, the` : "The";
    answer = counts[5] ? `${few} ${name(top)} lead at ${shareOf(top)}. The ${name(5)} are last at ${shareOf(5)}.` : `The ${name(top)}: ${shareOf(top)}.`;
    count = `Of ${rows[0].teams} ${rows[0].teams === 1 ? "team" : "teams"} with ${ENOUGH} or more ${span}. Bright dots: ${ask.hit!.yes}.`;
  } else if (ask.pairs && counts.some((_, i) => i % 2 === 0 && !(counts[i] + counts[i + 1]))) answer = "These are all on one side. Loosen one of these to compare.";
  return { labels, counts, all, shareOf, answer, count };
}

// Every match, counted by pile; when there are too many to draw, a random sample that keeps at least one from each pile.
export function dotsSQL(a: Ask, narrow: Pick, cap: number, now?: DbPlay | null): string {
  const cases = a.piles.slice(0, -1).map(([label, sql], i) => `              when ${sql} then ${i} -- ${label}`).join("\n");
  const pile = a.by === "team" ? `coalesce(${a.hit!.sql}, false) as hit` : `case
${cases}
              else ${a.piles.length - 1} -- ${a.piles[a.piles.length - 1][0]}
         end as pile`;
  const where = [...whereOf(narrow, a.src ? ["score", "time"] : ["season"]), ...whereOf(narrow, ["team"]).map((s) => (a.who ? s.replace("p.posteam", a.who) : s)), ...(a.src ? [] : whereOf(narrow, ["score", "time"])), ...a.where];
  return `with ${a.src ? `found as (\n  ${a.src(blanks.season[narrow.season][1])}\n), ` : ""}plays as (
  select p.game_id, p.play_id, p.season, p.week, p.season_type, p.posteam, p.defteam,
         p.qtr, p.clock, p.down, p.ydstogo, p.yardline_100, p.play_type, p.yards_gained,
         ${a.src ? "coalesce(p.fumble_lost, false) or p.down is null" : "coalesce(p.fumble_lost, false)"} as fumble,${a.who ? `\n         ${a.who} as scorer,` : ""}
         ${pile}
  from ${a.src ? "found" : "nfl.plays"} p${where.length ? `\n  where ${where.join("\n    and ")}` : ""}
)${a.by === "team" ? `, ranked as (
  -- best rate first, counting teams with at least ${ENOUGH} of these plays
  select posteam, count(*) over () as teams,
         row_number() over (order by avg(hit::int) desc, count(*) desc, posteam) as place
  from plays
  group by posteam
  having count(*) >= ${ENOUGH}
)
select plays.*, teams, (case when place = teams and teams > 1 then 5 else place - 1 end)::int as pile, -- the top five, and last place
       count(*) over (partition by posteam) as n, (sum(hit::int) over (partition by posteam))::int as hits
from plays join ranked using (posteam)
where place <= 5 or place = teams` : `
select *, count(*) over (partition by pile) as n
from plays`}
order by ${now ? `(game_id = '${now.game_id}' and play_id = ${now.play_id}) desc,\n         ` : ""}row_number() over (partition by pile order by hash(game_id, play_id)) = 1 desc,
         hash(game_id, play_id)
limit ${cap}`;
}
export const ENOUGH = 20;

// A post about exactly what just happened, if it's finished.
export function postFor(p: DbPlay) { const post = postAbout(p); return post && hasPage(post.href) ? post : null; }
function postAbout(p: DbPlay): { text: string; href: string } | null {
  if (!p.touchdown || p.td_team !== p.posteam) return null;
  if (p.qtr === 4 && p.posteam_score + 6 - p.defteam_score === -8) return { text: "My post: kick it here, or go for 2?", href: "/analysis/go-for-two/" };
  if (p.posteam_score + p.defteam_score === 0) return { text: "My post: who scores the first touchdown?", href: "/analysis/first-touchdown/" };
  return null;
}
