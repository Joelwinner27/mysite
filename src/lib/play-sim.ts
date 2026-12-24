// The smoother engine for the TV (on /film/ and /film-compare/, not the home page).
// It works a whole play out ahead of time, 60 steps a second, and hands back a recording. Players
// have a top speed and can only speed up, slow down and turn so fast; bodies don't overlap.
// The ball carrier follows his route to the real yard line, and everyone else moves around him.
// Same inputs, same recording: nothing here is random.
import type { Role } from "./lineups";
export type V = [number, number];
type Key = [number, number, number];

export type SimPlay = {
  kind: string; td: boolean; gain: number; oob?: boolean; // oob: the play ended out of bounds
  form: Record<string, V>; dform: Record<string, V>; tracks: Record<string, Key[]>;
  carrier: string; release: number; catchT: number; tEnd: number;
  // who each man is and who covers whom, when the real lineup is known; guessed from the names otherwise
  roles?: Record<string, Role>; droles?: Record<string, Role>; man?: Record<string, string>;
  turn?: Turn; kick?: Kick; ball?: (t: number) => [number, number, number];
};
// The ball ends up with someone new: a pick, a punt return, a blocked or missed kick run back. The sim
// picks the man (unless it's named: a return man waiting deep), he gets it at `at` and ends up at `to`.
// off: the kicking team fell on its own blocked kick. quiet: nobody tackles him (fair catch, touchback).
export type Turn = { at: V; to: V; td?: boolean; quiet?: boolean; off?: boolean; oob?: boolean; who?: string };
// spot: where a kick nobody returned came to rest
export type Kick = { type: "fg" | "punt"; how: "good" | "miss" | "blocked" | "fair" | "downed" | "oob" | "touchback" | "return"; spot: V };
// One spot per step for each player: x, y (yards from the line of scrimmage), heading, stride, speed,
// and how far down he is (0 on his feet, 1 on the ground). size is his build.
export type Path = { x: Float32Array; y: Float32Array; a: Float32Array; stride: Float32Array; speed: Float32Array; down: Float32Array; size: number };
export type Recording = { off: Record<string, Path>; def: Record<string, Path>; cam: Float32Array; camY: Float32Array; tEnd: number; hold: number; release: number; catchT: number; star: { n: string; off: boolean } };

export const HZ = 60;
const DT = 1 / HZ, AFTER = 2.4;
// Trick plays, fumbles and flags (a few on the home page) still run on the old engine.
export const canSim = (kind: string, action?: string) => ["run", "qbrun", "pass", "inc", "sack", "fg", "punt", "kneel"].includes(kind) || (kind === "turnover" && action === "pass");

const clamp = (v: number, a = 0, b = 1) => Math.min(b, Math.max(a, v));
const smooth = (a: number, b: number, v: number) => { const k = clamp((v - a) / (b - a)); return k * k * (3 - 2 * k); };
const along = (keys: Key[], t: number): V => {
  if (t <= keys[0][0]) return [keys[0][1], keys[0][2]];
  for (let i = 1; i < keys.length; i++) if (t <= keys[i][0]) {
    const [t0, x0, y0] = keys[i - 1], [t1, x1, y1] = keys[i], k = (t - t0) / (t1 - t0 || 1);
    return [x0 + (x1 - x0) * k, y0 + (y1 - y0) * k];
  }
  const k = keys[keys.length - 1];
  return [k[1], k[2]];
};
// A route with its timing kept but its pace changed: he gears down into a sharp cut and bursts out of it.
function paced(keys: Key[]): (t: number) => V {
  const slope = keys.map((k, i) => {
    if (i === 0) return 0.35;
    if (i === keys.length - 1) return 1;
    const a = [k[1] - keys[i - 1][1], k[2] - keys[i - 1][2]], b = [keys[i + 1][1] - k[1], keys[i + 1][2] - k[2]];
    const la = Math.hypot(a[0], a[1]), lb = Math.hypot(b[0], b[1]);
    if (la < 0.3 || lb < 0.3) return 0.5;
    return 1 - 0.65 * clamp((1 - (a[0] * b[0] + a[1] * b[1]) / (la * lb)) / 1.2);
  });
  return (t) => {
    if (t <= keys[0][0] || t >= keys[keys.length - 1][0]) return along(keys, t);
    let i = 1;
    while (t > keys[i][0]) i++;
    const [t0, x0, y0] = keys[i - 1], [t1, x1, y1] = keys[i], k = (t - t0) / (t1 - t0 || 1), m = slope[i - 1], n = slope[i];
    const h = k * k * k * (m + n - 2) + k * k * (3 - 2 * m - n) + k * m;
    return [x0 + (x1 - x0) * h, y0 + (y1 - y0) * h];
  };
}
export const sample = (a: Float32Array, t: number) => {
  const f = clamp(t * HZ, 0, a.length - 1), i = Math.floor(f), j = Math.min(a.length - 1, i + 1);
  return a[i] + (a[j] - a[i]) * (f - i);
};

const LINE = ["C", "LG", "RG", "LT", "RT"];
// top speed (yards a second), how fast he gets going, how hard he can brake or cut, weight, how quickly
// he turns his body, and how big he's drawn
type Build = { top: number; go: number; cut: number; kg: number; turn: number; size: number };
const BUILD: Record<Role, Build> = {
  line: { top: 4.9, go: 5.5, cut: 8, kg: 3.2, turn: 6, size: 1.78 },
  tackle: { top: 5.4, go: 6, cut: 8.5, kg: 3, turn: 6, size: 1.76 },
  end: { top: 6.9, go: 8, cut: 11, kg: 2.5, turn: 8, size: 1.68 },
  backer: { top: 7.8, go: 8, cut: 12.5, kg: 2, turn: 9, size: 1.6 },
  tight: { top: 7.9, go: 7, cut: 11, kg: 2.2, turn: 8, size: 1.66 },
  back: { top: 9, go: 11, cut: 18, kg: 1.8, turn: 13, size: 1.52 },
  full: { top: 7.8, go: 8.5, cut: 12.5, kg: 2.3, turn: 9, size: 1.6 },
  passer: { top: 7, go: 6.5, cut: 11, kg: 1.8, turn: 8, size: 1.55 },
  wide: { top: 9.8, go: 9, cut: 16, kg: 1.4, turn: 12, size: 1.45 },
  corner: { top: 9.5, go: 9, cut: 14.5, kg: 1.4, turn: 11, size: 1.45 },
  safety: { top: 9, go: 8.5, cut: 13.5, kg: 1.6, turn: 10, size: 1.5 },
};
const roleOf = (n: string, off: boolean): Role =>
  off ? (LINE.includes(n) ? "line" : ({ TE: "tight", RB: "back", QB: "passer" } as Record<string, Role>)[n] ?? "wide")
    : n.startsWith("DT") ? "tackle" : n.startsWith("DE") ? "end" : n.startsWith("LB") ? "backer" : n.startsWith("CB") ? "corner" : "safety";
const inFront = (m: Man) => m.role === "tackle" || m.role === "end";

type Man = { n: string; off: boolean; role: Role; x: number; y: number; vx: number; vy: number; a: number; stride: number; down: number; late: number; b: Build; home: V };

// The TV's field is a little narrower than a real one: these are its sidelines.
export const SIDELINE = { top: -13.2, bottom: 19.5 };

export function simulate(p: SimPlay): Recording {
  if (p.oob && !p.td && !p.turn && !p.kick && p.kind !== "inc") {
    // he went out of bounds: bend the end of his route to the sideline, at the same yard line
    const keys = p.tracks[p.carrier].map((k): Key => [...k]), end = keys[keys.length - 1], y = end[2] > 0 ? SIDELINE.bottom : SIDELINE.top;
    if (p.catchT < 90 && end[0] <= p.catchT + 0.05) keys.push([end[0] + 0.3, end[1], end[2]]);
    const last = keys[keys.length - 1], from = keys[keys.length - 2];
    last[2] = y;
    last[0] = from[0] + Math.max(last[0] - from[0], Math.hypot(last[1] - from[1], y - from[2]) / 7);
    p = { ...p, tracks: { ...p.tracks, [p.carrier]: keys }, tEnd: last[0] };
  }
  const run = p.kind === "run" || p.kind === "qbrun", inc = p.kind === "inc", sack = p.kind === "sack", thrown = p.kind === "pass" || inc || p.kind === "turnover";
  const { turn, kick } = p, oob = turn ? !!turn.oob : p.oob, td = turn ? !!turn.td : p.td;
  const dead = inc || p.kind === "kneel" || (turn ? !!turn.quiet : !!kick); // nobody to tackle, so it just ends on time
  const men: Man[] = [];
  const add = (n: string, off: boolean) => { const role = (off ? p.roles : p.droles)?.[n] ?? roleOf(n, off); return { n, off, role, b: BUILD[role] }; };
  for (const n in p.form) men.push({ ...add(n, true), x: p.form[n][0], y: p.form[n][1], vx: 0, vy: 0, a: 0, stride: men.length * 1.7, down: 0, late: men.length % 4 * 0.03, home: p.form[n] });
  for (const n in p.dform) men.push({ ...add(n, false), x: p.dform[n][0], y: p.dform[n][1], vx: 0, vy: 0, a: Math.PI, stride: men.length * 1.7, down: 0, late: men.length % 5 * 0.045, home: p.dform[n] });
  const get = (n: string, off = true) => men.find((m) => m.n === n && m.off === off)!;
  const qb = get("QB");
  let star = get(p.carrier), route = p.tracks[p.carrier], planEnd = p.tEnd, release = p.release, catchT = p.catchT;
  if (turn) {
    // who gets it: the named man, or whoever can be there first (big men only near the line)
    const eta = (m: Man) => Math.hypot(m.x - turn.at[0], m.y - turn.at[1]) / m.b.top + (inFront(m) && turn.at[0] > 3 ? 5 : 0);
    star = turn.who ? get(turn.who, !!turn.off) : men.filter((m) => m.off === !!turn.off && m !== qb).sort((a, b) => eta(a) - eta(b))[0];
    if (!turn.who) { const wait = Math.max(0, (kick ? release + 0.45 : 0.8) + eta(star) * 1.15 - catchT); catchT += wait; if (!kick) release += wait; }
    // his run: straight for the spot when it's short, bending to one side and back when it's long
    const [ax, ay] = turn.at, to: V = [turn.to[0], turn.oob ? (turn.to[1] > 0 ? SIDELINE.bottom : SIDELINE.top) : turn.to[1]], far = Math.abs(to[0] - ax), way = ay > 2 ? -1 : 1;
    const stops: V[] = far > 14 ? [[ax + (to[0] - ax) * 0.3, ay + 4.5 * way], [ax + (to[0] - ax) * 0.65, (ay + to[1]) / 2 + 3 * way], to] : [to];
    route = [[catchT, ax, ay]];
    for (const [x, y] of stops) { const [t, px, py] = route[route.length - 1]; route.push([t + Math.max(0.3, Math.hypot(x - px, y - py) / 7.4), x, y]); }
    planEnd = turn.quiet ? catchT + 0.6 : route[route.length - 1][0];
  }
  const last = route[route.length - 1], END: V = [last[1], last[2]], dir = star.off ? 1 : -1, foe = (m: Man) => m.off !== star.off;
  const catchAt = turn ? turn.at : along(route, p.catchT), escort = new Map<Man, Man>();
  let starPace = paced(route);
  const pace: Record<string, (t: number) => V> = {};
  for (const n in p.form) pace[n] = paced(p.tracks[n] ?? [[0, ...p.form[n]]]);

  // Who blocks whom: linemen take the nearest man on the front; on runs whoever is left climbs to a linebacker.
  const blocks = new Map<Man, Man>(), taken = new Set<Man>();
  // tight ends block on runs, and an extra lineman or a lead blocker always does
  const tight = men.filter((m) => m.off && m !== star && !LINE.includes(m.n) && (m.role === "line" || (run && ((m.role === "tight" && Math.abs(m.home[1]) < 10.5) || (m.role === "full" && m.home[0] < -2)))));
  const near = (m: Man, pool: Man[]) => pool.filter((d) => !taken.has(d)).sort((a, b) => Math.hypot(a.x - m.x, a.y - m.y) - Math.hypot(b.x - m.x, b.y - m.y))[0];
  for (const m of [...["LT", "RT", "LG", "RG"].map((n) => get(n)), ...tight, get("C")]) {
    const d = near(m, men.filter(inFront)) ?? (run ? near(m, men.filter((x) => x.role === "backer" && Math.abs(x.home[1]) < 8)) : undefined);
    if (d) { blocks.set(m, d); taken.add(d); }
  }
  const blockedBy = (d: Man) => [...blocks].find(([, x]) => x === d)?.[0];

  // Someone makes the tackle, unless it's a touchdown or an incompletion. He's picked once the ball is in
  // the runner's hands: whoever can get to the spot soonest.
  const tackled = !td && !dead;
  let tackler: Man | null = null, wrapped = false, wrapT = 0, wrapAt: V = [1, 0];
  const pile = new Map<Man, V>();
  const pickTackler = () => men.filter(foe).map((m) => {
    const b = turn ? undefined : blockedBy(m), stuck = !!b && Math.hypot(b.x - m.x, b.y - m.y) < 3;
    return { m, eta: Math.hypot(m.x - END[0], m.y - END[1]) / m.b.top + (stuck ? (p.gain <= 2 ? 0.35 : 3) : 0)
      // a sack usually comes from the front, and not always from the same man
      + (sack ? (inFront(m) ? 0 : 1.2) + ((Math.abs(Math.round(p.gain * 5 + p.tEnd * 40)) + men.indexOf(m) * 3) % 5) * 0.15 : 0) };
  }).sort((a, b) => a.eta - b.eta)[0].m;

  const out = new Map<Man, number[][]>(men.map((m) => [m, [[], [], [], [], [], []]]));
  const camX: number[] = [], camYs: number[] = [];
  let cam = 0, camV = 0, camY = 0, camYV = 0, tEnd = planEnd, over = false, handed = !run || p.kind === "qbrun";

  for (let i = 0; ; i++) {
    const t = i * DT;
    if (over && t > tEnd + AFTER) break;

    // the handoff happens when the two actually meet
    if (!handed && t >= 0.35 && (Math.hypot(qb.x - star.x, qb.y - star.y) < 1.5 || t > 1.1)) { handed = true; release = catchT = t; }
    const inAir = thrown && t >= release && t < catchT, returning = !!turn && t >= catchT;
    const kicked = !!kick && t >= release && !returning; // a kick is in the air or on the ground
    const holder = turn ? (returning ? star : qb) : p.carrier === "QB" ? qb : run ? (handed ? star : qb) : t >= catchT ? star : qb;
    const loose = kicked ? p.ball!(t) : null;
    const ball: V = loose ? [loose[0], loose[1]] : inAir ? catchAt : [holder.x, holder.y];

    if (tackled && !tackler && t > (turn ? catchT + 0.02 : sack ? planEnd - 1.3 - Math.max(0, -7.5 - END[0]) / 6 : thrown ? Math.min(catchT - 0.2, release + 0.15) : p.gain <= 2 ? 0.15 : 0.5)) {
      tackler = pickTackler();
      // nobody's close enough to bring the new man down in time: he takes a little longer getting there
      const need = turn ? Math.hypot(tackler.x - END[0], tackler.y - END[1]) / tackler.b.top + 0.55 : 0, has = planEnd - catchT;
      if (turn && need > has) {
        const k = Math.min(need, has * 1.7 + (kick ? 1.5 : 1)) / has;
        route = route.map(([u, x, y]): Key => [catchT + (u - catchT) * k, x, y]);
        starPace = paced(route); planEnd = tEnd = route[route.length - 1][0];
      }
    }
    // contact: the tackler gets his arms around him a step or so short of the spot, and drags him down at it
    // (if a teammate beats the chosen man to him, the teammate makes the play)
    if (tackler && !wrapped && !over && Math.hypot(star.x - END[0], star.y - END[1]) < 1.7) {
      const reach = (m: Man) => Math.hypot(m.x - star.x, m.y - star.y);
      const first = men.filter(foe).sort((a, b) => reach(a) - reach(b))[0];
      if (reach(first) < 2.05 && (!turn || returning)) {
        tackler = first; wrapped = true; wrapT = t;
        const d = reach(first) || 1;
        wrapAt = [((first.x - star.x) / d) * 0.95, ((first.y - star.y) / d) * 0.95];
      }
    }

    // the closest two chasers go for the ball; the rest hold a few yards off in case he breaks loose
    const chase = men.filter((m) => foe(m) && m !== tackler).sort((a, b) => Math.hypot(a.x - ball[0], a.y - ball[1]) - Math.hypot(b.x - ball[0], b.y - ball[1]));

    // the ball changes hands: everyone on the new side finds the nearest man to get in the way of
    if (returning && !escort.size) for (const m of men.filter((m) => !foe(m) && m !== star).sort((a, b) => Math.hypot(a.x - star.x, a.y - star.y) - Math.hypot(b.x - star.x, b.y - star.y))) {
      const used = new Set(escort.values()), d = men.filter((o) => foe(o) && !used.has(o)).sort((a, b) => Math.hypot(a.x - m.x, a.y - m.y) - Math.hypot(b.x - m.x, b.y - m.y))[0];
      if (d) escort.set(m, d);
    }

    for (const m of men) {
      let goal: V = [m.x, m.y], top = m.b.top, exact = false, stop = false;
      if (over) {
        // the whistle: whoever's close falls on the pile, everyone else runs it out and drifts toward the ball
        const at = pile.get(m), d = Math.hypot(star.x - m.x, star.y - m.y);
        if (at) { goal = [star.x + at[0], star.y + at[1]]; top = m.down > 0.3 ? 1 : 5.5; }
        else if (tackled && d < 3.4) { goal = [m.x + ((m.x - star.x) / (d || 1)) * 2, m.y + ((m.y - star.y) / (d || 1)) * 2]; top = 1.5; } // give him air
        else if (!dead && d > 7) { goal = [star.x, star.y]; top = 1.3 + (men.indexOf(m) % 4) * 0.35; }
        else stop = true;
      } else if (wrapped && m === tackler) {
        goal = [star.x + wrapAt[0], star.y + wrapAt[1]]; exact = true;
      } else if (t < m.late) goal = [m.x, m.y]; else if (turn && m === star && (t > (kick ? release + 0.15 : release - 0.3) || (!kick && Math.hypot(turn.at[0] - m.x, turn.at[1] - m.y) > 0.7 * m.b.top * (catchT - 0.3 - t)))) {
        if (returning) {
          goal = turn.quiet ? turn.at : starPace(t + 0.28); exact = true;
          if (wrapped) top = 3.2;
          else if (tackler && Math.hypot(m.x - END[0], m.y - END[1]) < 1.8 && Math.hypot(tackler.x - m.x, tackler.y - m.y) < 5.5) top = 2.2;
        } else { goal = turn.at; top = clamp(Math.hypot(goal[0] - m.x, goal[1] - m.y) / Math.max(0.1, catchT - 0.15 - t), 1.5, m.b.top); }
      } else if (returning && m === tackler) {
        const left = Math.max(0.12, tEnd - t), side = Math.sign(m.y - star.y) || 1;
        goal = left < 0.5 ? [star.x + 1.1 * dir, star.y + side * 0.7] : [END[0] + 1.1 * dir, END[1] + side * 0.7];
        top = clamp(Math.hypot(goal[0] - m.x, goal[1] - m.y) / left, 1.5, m.b.top + 0.6);
      } else if (returning && foe(m)) {
        // chase him down; the ones who aren't closest keep a few yards off
        const gx = m.x - star.x, gy = m.y - star.y, g = Math.hypot(gx, gy) || 1, lead = clamp(g / 8, 0, 1.1);
        goal = [star.x + star.vx * lead, star.y + star.vy * lead + clamp(m.home[1] * 0.25, -2.6, 2.6)];
        top = Math.min(m.b.top, td ? 6.3 : 7.4);
        if (g < 5.5 && (td || turn!.quiet || chase.indexOf(m) > 1)) { goal = [star.x + star.vx * 0.3 + (gx / g) * 3.8, star.y + star.vy * 0.3 + (gy / g) * 3.8]; top = Math.min(top, 6); }
      } else if (returning) {
        const d = escort.get(m);
        if (d && d !== tackler && !turn!.quiet) { const gx = star.x - d.x, gy = star.y - d.y, g = Math.hypot(gx, gy) || 1; goal = [d.x + (gx / g) * 1.5, d.y + (gy / g) * 1.5]; top = Math.min(m.b.top, 7); }
        else { goal = [star.x - 4 * dir, star.y + clamp(m.home[1] * 0.5, -5, 5)]; top = 4; }
      } else if (p.kind === "kneel") {
        if (m === qb) { goal = pace.QB(t + 0.28); exact = true; } else goal = [m.home[0] + (inFront(m) ? -0.3 : 0), m.home[1]];
      } else if (kick) {
        const aim = turn ? turn.at : kick.spot, up = t > release + 0.1, stem = m.home, wide = Math.abs(stem[1]) > 9, s = Math.sign(stem[1]) || 1;
        const near = kick.how === "blocked" && up && men.filter((o) => o.off === m.off && o !== star).sort((a, b) => Math.hypot(a.x - aim[0], a.y - aim[1]) - Math.hypot(b.x - aim[0], b.y - aim[1])).indexOf(m) < 3;
        if (near) { const gx = m.x - aim[0], gy = m.y - aim[1], g = Math.hypot(gx, gy) || 1; goal = [aim[0] + (gx / g) * 1.4, aim[1] + (gy / g) * 1.4]; }
        else if (m.off && p.tracks[m.n] && (kick.type === "fg" || m === qb)) { goal = pace[m.n](t + 0.28); exact = true; }
        else if (kick.type === "fg" || kick.how === "blocked") {
          // hold the line and push; the edge men come around the corner and pull up once it's gone
          if (m.off) goal = [stem[0] - 0.4, stem[1]];
          else if (up || stem[0] > 4) stop = up;
          else if (wide || m.n === "DE1" && kick.type === "punt") goal = [qb.home[0] + 1.5, s * 1.6];
          else { goal = [-3, stem[1] * 0.9]; top = 1.7; }
        } else if (m.off) {
          // punt coverage: the two outside men go at the snap, everyone else blocks first and then fans out
          if (!wide && !up) goal = [stem[0] - 0.6, stem[1]];
          else {
            const first = Math.abs(aim[1] - m.y) < Math.abs(aim[1] - (get(m.n === "X" ? "Z" : "X").y));
            if (wide && kick.how === "downed" && first) { goal = aim; top = clamp(Math.hypot(aim[0] - m.x, aim[1] - m.y) / Math.max(0.15, planEnd - 0.1 - t), 1.5, m.b.top); }
            else {
              const lane: V = [aim[0] - (wide ? 4 : 9 + (men.indexOf(m) % 3) * 2), aim[1] + (wide ? s * 2.5 : stem[1] * 1.3)];
              goal = lane; top = m.b.top * (wide ? 0.95 : 0.9);
            }
          }
        } else if (wide) { const g = get(stem[1] < 0 ? "X" : "Z"); goal = [g.x + 1.6, g.y - s * 0.8]; top = 8.4; } // jams the gunner, then runs with him
        else if (m.n === turn?.who || m.n === "FS") goal = kick.how === "downed" || kick.how === "touchback" ? [stem[0], stem[1] + 3] : stem;
        else if (!up) { goal = [-3, stem[1]]; top = stem[0] > 4 ? 0.5 : 2.2; }
        else { goal = [Math.min(aim[0] - 8, stem[0] + 26), stem[1] * 1.5]; top = m.b.top * 0.85; } // back to set up the return
      } else if (thrown && t > release + 0.1 && (m.off ? m.role === "line" : inFront(m))) {
        // the ball is out: both lines ease up and drift after it
        goal = [m.x + 3, m.y]; top = m.off ? 0.9 : 1.8;
      } else if (m.off && blocks.has(m)) {
        const d = blocks.get(m)!;
        if (run) {
          // drive him off the ball and away from where the back is headed
          const lane = clamp(END[1], -6, 6) * 0.5, away = Math.sign(d.y - lane) || 1;
          goal = [d.x + 0.6, d.y - away * 0.7];
        } else {
          // stay between him and the quarterback, giving ground
          const dx = qb.x - d.x, dy = qb.y - d.y, r = Math.hypot(dx, dy) || 1;
          // a cup: the tackles drop deepest, the center least
          const depth = -0.9 - Math.min(3.6, t * (0.55 + Math.abs(m.home[1]) * 0.16));
          goal = [clamp(d.x + (dx / r) * 1.7, depth - 1.2, depth), d.y * 0.7 + (m.home[1] + (dy / r)) * 0.3];
        }
      } else if (m.off && m.role === "line") {
        const d = men.filter(inFront).sort((a, b) => Math.abs(a.y - m.y) - Math.abs(b.y - m.y))[0] ?? m;
        goal = [run ? 2.5 : -1.2 - Math.min(1.8, t * 0.6), m.home[1] + (d.y - m.home[1]) * 0.35];
      } else if (m === qb && !handed && t > 0.2) {
        // take the ball to the back's path and meet him there
        const side = Math.sign(m.y - star.y) || 1;
        goal = [star.x + star.vx * 0.25 + 0.5, star.y + star.vy * 0.25 + side * 1.1];
      } else if (m.off) {
        // routes: chase the spot he'd be at a moment from now, which rounds his cuts
        goal = (p.tracks[m.n] ? pace[m.n] : () => m.home)(t + 0.28);
        exact = true;
        if (m === star && wrapped) top = 3.2; // carrying a man on his back
        // he's nearly at the spot and the tackler isn't there yet: he gathers himself to make a move
        else if (m === star && tackler && Math.hypot(star.x - END[0], star.y - END[1]) < 1.8 && Math.hypot(tackler.x - star.x, tackler.y - star.y) < 5.5) top = 2.2;
      } else {
        const his = (p.man ?? { CB1: "X", CB2: "Z" } as Record<string, string>)[m.n];
        const react = inFront(m) ? 0.08 : 0.38, mark = his ? get(his) : null;
        const covering = thrown || sack ? t < release + 0.15 : t < 0.7;
        if (t < react) goal = m.home;
        else if (m === tackler) {
          // he closes so that he gets there right as the play ends
          const left = Math.max(0.12, tEnd - t), side = Math.sign(m.y - star.y) || 1;
          const to: V = left < 0.5 ? [star.x + 1.1, star.y + side * 0.7] : [END[0] + 1.1, END[1] + side * 0.7];
          goal = to;
          top = clamp(Math.hypot(to[0] - m.x, to[1] - m.y) / left, 1.5, 9.2);
        } else if (mark && covering) goal = [mark.x + mark.vx * 0.2 + 1.7, mark.y + mark.vy * 0.2 - Math.sign(mark.y) * 0.7];
        else if (inFront(m)) {
          // ends rush around the edge, tackles push up the middle
          const edge = !run && m.role === "end" ? Math.sign(m.home[1]) * 2.6 * smooth(qb.x + 0.5, qb.x + 4, m.x) : !run ? Math.sign(m.home[1]) * 0.9 : 0;
          goal = [ball[0], ball[1] + edge];
          const b = blockedBy(m);
          if (b && m !== tackler && Math.hypot(b.x - m.x, b.y - m.y) < 2.6) top = run ? 1.1 : 2.1;
        } else if ((thrown || sack) && covering) {
          // zones: linebackers sink, safeties stay on top of the deepest man
          const deep = Math.max(...["X", "Z", "S", "TE"].map((n) => get(n).x)), sink = m.role === "backer" || m.home[0] < 7;
          goal = sink ? [m.home[0] + 4.5, m.home[1] * 1.15] : [Math.max(m.home[0] + 1, deep + 4), m.home[1] * 0.9];
          top = sink ? 5 : 8;
        } else {
          // run to where he'll be, not where he is, and don't all pick the same spot
          const d = Math.hypot(ball[0] - m.x, ball[1] - m.y), lead = inAir ? 0 : clamp(d / 8, 0, 1.1);
          goal = [ball[0] + holder.vx * lead * (inAir ? 0 : 1) + 1.2, ball[1] + holder.vy * lead * (inAir ? 0 : 1) + clamp(m.home[1] * 0.28, -2.6, 2.6)];
          top = td ? 6.5 : 7.6;
          if (!inAir && chase.indexOf(m) > 1) {
            const gx = m.x - ball[0], gy = m.y - ball[1], g = Math.hypot(gx, gy) || 1;
            if (g < 5.5) { goal = [ball[0] + holder.vx * 0.3 + (gx / g) * 3.8, ball[1] + holder.vy * 0.3 + (gy / g) * 3.8]; top = 6; }
          }
        }
      }

      // steer: the speed he wants, held to what his body can do
      const dx = goal[0] - m.x, dy = goal[1] - m.y, d = Math.hypot(dx, dy);
      let want = stop ? 0 : exact ? d / 0.28 : Math.sqrt(2 * m.b.cut * 0.55 * d);
      want = Math.min(want, top);
      const wx = d > 0.01 ? (dx / d) * want : 0, wy = d > 0.01 ? (dy / d) * want : 0;
      let ax = (wx - m.vx) / DT, ay = (wy - m.vy) / DT;
      const speeding = Math.hypot(wx, wy) > Math.hypot(m.vx, m.vy) && wx * m.vx + wy * m.vy >= 0;
      const lim = over && !pile.has(m) ? 5.5 : m === tackler && wrapped ? 40 : speeding ? m.b.go : m.b.cut, a = Math.hypot(ax, ay);
      if (a > lim) { ax *= lim / a; ay *= lim / a; }
      m.vx += ax * DT; m.vy += ay * DT;
      if (over && tackled && m === star) {
        // down at the spot, or carried on over the sideline
        if (oob) { m.vx = 0.6 * dir; m.vy = Math.sign(END[1] || 1) * 5 * Math.exp(-1.6 * (t - tEnd)); } else m.vx = m.vy = 0;
      }
      if (over && p.kind === "kneel" && m === star) m.down = Math.min(0.35, m.down + DT / 0.6);
      const grounded = over && tackled && !oob && (m === star || (m === tackler && Math.hypot(star.x - m.x, star.y - m.y) < 3) || (pile.has(m) && Math.hypot(star.x - m.x, star.y - m.y) < 1.5));
      if (grounded || (wrapped && m === tackler && !oob && !over)) m.down = Math.min(grounded ? 1 : 0.35, m.down + DT / 0.3);
      m.x += m.vx * DT; m.y += m.vy * DT;
    }

    // bodies: push overlapping men apart by weight and take away the speed that drove them together.
    // The man with the ball keeps his line, so the play still ends where it really did.
    for (let pass = 0; pass < 2; pass++) for (let a = 0; a < men.length; a++) for (let b = a + 1; b < men.length; b++) {
      const m = men[a], o = men[b], hot = m === star || o === star, foes = m.off !== o.off;
      const free = m === tackler || o === tackler; // he's the one who got off his block
      const heap = over && (m === star || m === tackler || pile.has(m)) && (o === star || o === tackler || pile.has(o)), held = wrapped && ((m === star && o === tackler) || (m === tackler && o === star));
      const gap = heap ? 0.7 : held ? 0.8 : hot ? (foes ? 1.45 : 1.15) : free ? 1 : foes ? 1.8 : 1.6;
      let dx = o.x - m.x, dy = o.y - m.y, d = Math.hypot(dx, dy);
      if (d >= gap) continue;
      if (d < 0.01) { dx = 0; dy = 0.01; d = 0.01; }
      const nx = dx / d, ny = dy / d, wm = m === star ? 0 : 1 / m.b.kg, wo = o === star ? 0 : 1 / o.b.kg, sum = wm + wo || 1;
      const push = Math.min(0.02, (gap - d) * 0.22);
      m.x -= nx * push * (wm / sum); m.y -= ny * push * (wm / sum);
      o.x += nx * push * (wo / sum); o.y += ny * push * (wo / sum);
      const close = (m.vx - o.vx) * nx + (m.vy - o.vy) * ny;
      if (close > 0) {
        m.vx -= nx * close * 0.5 * (wm / sum); m.vy -= ny * close * 0.5 * (wm / sum);
        o.vx += nx * close * 0.5 * (wo / sum); o.vy += ny * close * 0.5 * (wo / sum);
      }
    }

    // facing: turn toward where he's going; blockers and the passer keep their eyes downfield
    for (const m of men) {
      const sp = Math.hypot(m.vx, m.vy), back = !m.off && thrown && t < release && !inFront(m) && sp < 4.5, eyes = back || over && sp < 2.5 || kicked && sp < 1.5 ? true : (returning || kicked) ? false : m.off ? m.role === "line" || (m === qb && !(p.carrier === "QB" && p.kind !== "sack")) : sp < 1.5 || inFront(m);
      const face = m.down > 0.2 ? m.a : m === tackler && wrapped ? Math.atan2(star.y - m.y, star.x - m.x) : eyes ? (m.off && !over && !kicked ? 0 : Math.atan2(ball[1] - m.y, ball[0] - m.x)) : sp > 0.6 ? Math.atan2(m.vy, m.vx) : m.a;
      const turn = Math.atan2(Math.sin(face - m.a), Math.cos(face - m.a));
      m.a += turn * (1 - Math.exp(-m.b.turn * DT));
      m.stride += sp * DT * (3.4 / m.b.size); // shorter men take more steps
      const r = out.get(m)!;
      r[0].push(m.x); r[1].push(m.y); r[2].push(m.a); r[3].push(m.stride); r[4].push(sp); r[5].push(m.down);
    }

    // the camera: a soft spring that gets a head start on a throw and leads a runner a little
    const flying = inAir ? smooth(release, catchT, t) : 0;
    const later = kicked ? p.ball!(Math.min(t + 0.4, turn ? catchT - 0.01 : 99)) : null;
    const look = later ? later[0] : inAir ? qb.x + (catchAt[0] - qb.x) * Math.min(1, flying + 0.25) : ball[0] + clamp(holder.vx * 0.35, -1, 3);
    camV += ((look - cam) * 14 - camV * 7.5) * DT;
    cam += camV * DT;
    camX.push(cam);
    const lookY = inAir ? qb.y + (catchAt[1] - qb.y) * Math.min(1, flying + 0.25) : ball[1];
    camYV += ((lookY - camY) * 12 - camYV * 7) * DT;
    camY += camYV * DT;
    camYs.push(camY);

    if (!over) {
      const there = dead ? t >= planEnd : td ? (!turn || returning) && (star.x - END[0]) * dir >= -0.4 : t > catchT * (thrown || turn ? 1 : 0) && t > planEnd - 0.6 && (wrapped && t > wrapT + 0.22 || !tackler || t > planEnd + (turn || sack ? 1.9 : 1.1) || Math.hypot(tackler.x - star.x, tackler.y - star.y) > 5.5) && Math.hypot(star.x - END[0], star.y - END[1]) < 0.3;
      if (there || t > planEnd + (turn || sack ? 2.6 : 2)) {
        over = true; tEnd = t;
        if (tackled && !oob) men.filter((m) => foe(m) && m !== tackler && Math.hypot(m.x - star.x, m.y - star.y) < 4.2)
          .sort((a, b) => Math.hypot(a.x - star.x, a.y - star.y) - Math.hypot(b.x - star.x, b.y - star.y)).slice(0, 2)
          .forEach((m, i) => { const d = Math.hypot(m.x - star.x, m.y - star.y) || 1; pile.set(m, [((m.x - star.x) / d) * (0.9 + i * 0.2), ((m.y - star.y) / d) * (0.9 + i * 0.2)]); });
      }
      else if (t > tEnd - 0.15) tEnd = t + 0.15; // running late: the tackler waits for him
    }
  }

  // Put the ball carrier exactly on the real spot by easing in the last few inches.
  if (!dead && !td) {
    const r = out.get(star)!, e = Math.round(tEnd * HZ), ex = END[0] - r[0][e], ey = END[1] - r[1][e];
    for (let i = 0; i < r[0].length; i++) { const k = smooth(tEnd - 0.5, tEnd, i * DT); r[0][i] += ex * k; r[1][i] += ey * k; }
  }

  const rec: Recording = { off: {}, def: {}, cam: Float32Array.from(camX), camY: Float32Array.from(camYs), tEnd, hold: tEnd + AFTER - DT, release, catchT, star: { n: star.n, off: star.off } };
  for (const m of men) {
    const [x, y, a, stride, speed, down] = out.get(m)!.map((v) => Float32Array.from(v));
    (m.off ? rec.off : rec.def)[m.n] = { x, y, a, stride, speed, down, size: m.b.size };
  }
  return rec;
}
