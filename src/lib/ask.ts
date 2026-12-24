// The question any play asks ("4th and 1. How often do teams get it?"), and the SQL that answers it with every play
// like it, sorted into piles. The question only names what the SQL matches on, so the answer is never about something else.
import { blanks, nth, whereOf, type DbPlay, type Pick } from "./film";

export type Ask = {
  q: string;                                     // the question
  where: string[];                               // which plays, before narrowing
  narrow: Pick;                                  // where the narrowing starts: team, score, time and season (as in the search blanks)
  piles: [label: string, sql: string][];         // first match wins; the last one is everything else
  say: (pct: (...i: number[]) => string) => string; // the answer, from each pile's share
};

// What an answer can be narrowed by, while looking at the dots.
export const NARROW = ["team", "score", "time", "season"];
const ALL: Pick = { team: 0, score: 0, time: 0, season: blanks.season.findIndex(([l]) => l === "any year since 2020") };
export const spanOf = (n: Pick) => { const l = blanks.season[n.season][0]; return /^\d/.test(l) ? `in ${l}` : l.replace("any year ", ""); };

const TD = "p.touchdown and p.td_team = p.posteam", GOT = `(p.first_down or (${TD}))`, GO = "p.play_type in ('run', 'pass')",
  RUN = "p.play_type = 'run'"; // scrambles count as runs, like on the TV
const YARDS: Ask["piles"] = [["lost yards", "p.yards_gained < 0"], ["0 to 3", "p.yards_gained <= 3"], ["4 to 9", "p.yards_gained <= 9"], ["10 to 19", "p.yards_gained <= 19"], ["20 or more", ""]];

export function askAbout(p: DbPlay): Ask | null {
  const { down, ydstogo: togo, yardline_100: yl } = p, goal = togo >= yl, narrow = ALL;
  if (!down || !["run", "pass", "punt", "field_goal"].includes(p.play_type)) return null;
  const spot = goal ? (yl > 10 ? "goal from outside the 10" : `goal at the ${yl}`) : togo > 10 ? "more than 10" : String(togo);
  const dist = goal ? ["p.ydstogo >= p.yardline_100", yl > 10 ? "p.yardline_100 > 10" : `p.yardline_100 = ${yl}`] : ["p.ydstogo < p.yardline_100", togo > 10 ? "p.ydstogo > 10" : `p.ydstogo = ${togo}`];
  const name = `${nth(down)} and ${spot}`, base = [`p.down = ${down}`, ...dist];

  if (p.play_type === "field_goal") {
    const far = p.kick_distance ?? yl + 18;
    return { q: `Field goal from ${far} yards. How often is it good?`, narrow, where: ["p.play_type = 'field_goal'", `p.kick_distance between ${far - 1} and ${far + 1}`],
      piles: [["good", "p.field_goal_result = 'made'"], ["no good", ""]], say: (pct) => `From about there, it's good ${pct(0)} of the time.` };
  }
  if (p.play_type === "punt") {
    const lo = Math.max(1, yl - 5), hi = Math.min(99, yl + 5), at = yl === 50 ? "midfield" : yl > 50 ? `their own ${100 - yl}` : `the other team's ${yl}`;
    return { q: `${name}, around ${at}. Who goes for it?`, narrow, where: [...base, `p.yardline_100 between ${lo} and ${hi}`, "p.play_type in ('run', 'pass', 'punt', 'field_goal')"],
      piles: [["went for it", GO], ["kicked a field goal", "p.play_type = 'field_goal'"], ["punted", ""]], say: (pct) => `Teams go for it ${pct(0)} of the time.` };
  }
  if (down >= 3) return { q: `${name}. How often do teams ${goal ? "score" : "get it"}?`, narrow, where: [...base, GO],
    piles: goal ? [["touchdown", TD], ["stopped", ""]] : [["got it", GOT], ["stopped", ""]], say: (pct) => `They ${goal ? "score" : "get it"} ${pct(0)} of the time${down === 4 ? " when they go for it" : ""}.` };
  if (goal && yl <= 10) return { q: `${name}. Run it or throw it?`, narrow, where: [...base, GO],
    piles: [["run, touchdown", `${RUN} and ${TD}`], ["run, stopped", RUN], ["pass, touchdown", TD], ["pass, no score", ""]],
    say: (pct) => `Runs score ${pct(0, 0, 1)} of the time, passes ${pct(2, 2, 3)}.` };
  return { q: `${name}. How far does a play usually go?`, narrow, where: [...base, GO], piles: YARDS, say: (pct) => `Only ${pct(3, 4)} go 10 yards or more. ${pct(0, 1)} go 3 or fewer.` };
}

// A search from the blanks, as piles.
export function askSearch(pick: Pick): Ask {
  const kind = blanks.kind[pick.kind][0], down = pick.down;
  const ask = (piles: Ask["piles"], say: Ask["say"]): Ask => ({
    q: "", piles, say, narrow: Object.fromEntries(NARROW.map((k) => [k, pick[k]])),
    where: [...whereOf(pick, ["kind", "down", "dist", "field"]), "p.down is not null", "p.play_type in ('run', 'pass', 'punt', 'field_goal', 'qb_kneel')"],
  });
  if (kind === "field goals") return ask([["good", "p.field_goal_result = 'made'"], ["no good", ""]], (pct) => `${pct(0)} were good.`);
  if (kind === "punts") return ask([["blocked", "p.description ilike '%BLOCKED%'"], ["under 40 yards", "p.kick_distance < 40"], ["40 to 49", "p.kick_distance < 50"], ["50 or more", ""]], (pct) => `${pct(3)} went 50 yards or more.`);
  if (kind.startsWith("deep")) return ask([["caught", "p.complete_pass"], ["picked off", "p.interception"], ["incomplete", ""]], (pct) => `${pct(0)} were caught, ${pct(1)} were picked off.`);
  if (kind === "touchdowns") return ask([["runs", RUN], ["passes", ""]], (pct) => `${pct(0)} came on the ground, ${pct(1)} through the air.`);
  if (kind === "interceptions") return ask([["short throws", "p.air_yards < 10"], ["10 to 19 yards", "p.air_yards < 20"], ["20 or more", "p.air_yards >= 20"], ["unknown", ""]], (pct) => `${pct(2)} came on throws of 20 yards or more.`);
  if (kind === "sacks") return ask([["1st down", "p.down = 1"], ["2nd", "p.down = 2"], ["3rd", "p.down = 3"], ["4th", ""]], (pct) => `${pct(2, 3)} came on 3rd or 4th down.`);
  if (down === 4 && kind === "plays") return ask([["went, got it", `${GO} and ${GOT}`], ["went, stopped", GO], ["field goal", "p.play_type = 'field_goal'"], ["punt or kneel", ""]], (pct) => `Teams went for it ${pct(0, 1)} of the time, and got it on ${pct(0, 0, 1)} of those.`);
  if (down >= 3) return ask([["got it", GOT], ["stopped", ""]], (pct) => `They got it ${pct(0)} of the time.`);
  return ask(YARDS, (pct) => `${pct(3, 4)} went 10 yards or more.`);
}

// Every match, counted by pile; when there are too many to draw, a random sample that keeps at least one from each pile.
export function dotsSQL(a: Ask, narrow: Pick, cap: number, now?: DbPlay | null): string {
  const cases = a.piles.slice(0, -1).map(([label, sql], i) => `              when ${sql} then ${i} -- ${label}`).join("\n");
  return `with plays as (
  select p.game_id, p.play_id, p.season, p.week, p.season_type, p.posteam, p.defteam,
         p.qtr, p.clock, p.down, p.ydstogo, p.yardline_100, p.play_type, p.yards_gained,
         coalesce(p.fumble_lost, false) as fumble,
         case
${cases}
              else ${a.piles.length - 1} -- ${a.piles[a.piles.length - 1][0]}
         end as pile
  from nfl.plays p
  where ${[...whereOf(narrow, ["season", "team", "score", "time"]), ...a.where].join("\n    and ")}
)
select *, count(*) over (partition by pile) as n
from plays
order by ${now ? `(game_id = '${now.game_id}' and play_id = ${now.play_id}) desc,\n         ` : ""}row_number() over (partition by pile order by hash(game_id, play_id)) = 1 desc,
         hash(game_id, play_id)
limit ${cap}`;
}

// A post about exactly what just happened.
export function postFor(p: DbPlay): { text: string; href: string } | null {
  if (!p.touchdown || p.td_team !== p.posteam) return null;
  if (p.qtr === 4 && p.posteam_score + 6 - p.defteam_score === -8) return { text: "My post: kick it here, or go for 2?", href: "/analysis/go-for-two/" };
  if (p.posteam_score + p.defteam_score === 0) return { text: "My post: who scores the first touchdown?", href: "/analysis/first-touchdown/" };
  return null;
}
