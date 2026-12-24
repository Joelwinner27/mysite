// The clips on the home page prototype (/home-next/): real plays saved in src/data/room-clips.json, so the TV
// plays right away without loading the database.
import saved from "../data/room-clips.json";
import { toGame, type DbPlay, type Team } from "./film";

type Name = keyof typeof saved.clips;

// What's on when you walk in.
export const loop: Name[] = ["allen", "butler", "montgomery", "block", "hill", "kraft"];
// What plays in the corner while you read a post.
export const alongside: Record<string, Name[]> = {
  "/analysis/go-for-two/": ["allen", "tracy", "hill"],
  "/analysis/first-touchdown/": ["montgomery", "kraft", "jacobs"],
};

// A try after a touchdown isn't a down, so it's written as a play from the 2 (or a kick from the 15).
function tryPlay(p: DbPlay, teams: Record<string, Team>, td: any) {
  const kick = p.play_type === "extra_point", good = kick ? p.extra_point_result === "good" : p.two_point_result === "success";
  const row = toGame({ ...p, down: 1, ydstogo: 2, yardline_100: kick ? 15 : 2, play_type: kick ? "field_goal" : p.play_type, field_goal_result: good ? "made" : "missed",
    touchdown: !kick && good, td_team: p.posteam, yards_gained: good ? 2 : 0, complete_pass: good, qtr: td.qtr, clock: td.clock }, teams).plays[0];
  const after = [...row.score];
  after[p.posteam === p.home_team ? 1 : 0] += good ? (kick ? 1 : 2) : 0;
  return { ...row, down: kick ? "Extra point" : "Two-point try", good, toGain: null, after, text: row.text.replace(/^TWO-POINT CONVERSION ATTEMPT\. /, "") };
}

export function gameOf(c: Name) {
  const teams = saved.teams as Record<string, Team>, [p, after] = saved.clips[c] as DbPlay[], g = toGame(p, teams);
  if (after) {
    Object.assign(g.plays[0], { endDrive: false });
    g.plays.push(tryPlay(after, teams, p));
    const wp = after.wp + (after.wpa ?? 0);
    g.wpFinal = after.posteam === g.home ? wp : 1 - wp;
  }
  return g;
}
