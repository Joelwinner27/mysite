// Lines both teams up from who was really on the field: how many backs, tight ends and receivers, where
// the quarterback stood, and the defense's linemen, linebackers, backs and men in the box.
// The data says who and how many, not where each man stood, so the spots (and which side is the strong
// side) are a sensible guess, picked by the play so the same play always lines up the same way.
type V = [number, number];

// From nflverse's participation and FTN charting files; src/data/film-lineups.json holds a sample.
export type Personnel = {
  qb: "S" | "P" | "U"; // shotgun, pistol, under center
  backfield: number; rb: number; fb: number; te: number; wr: number; ol: number; // ol: linemen past the usual five
  dl: number; lb: number; cb: number; s: number; box: number; // box 0: not known
};
export const personnel = (r: (string | number)[]): Personnel => {
  const [qb, backfield, rb, fb, te, wr, ol, dl, lb, cb, s, box] = r as [Personnel["qb"], ...number[]];
  return { qb, backfield, rb, fb, te, wr, ol, dl, lb, cb, s, box };
};

export type Role = "line" | "tight" | "back" | "full" | "passer" | "wide" | "tackle" | "end" | "backer" | "corner" | "safety";
export type Lineup = {
  form: Record<string, V>; dform: Record<string, V>;
  roles: Record<string, Role>; droles: Record<string, Role>;
  spot: Record<string, "wide" | "tight" | "back">; // where a man lined up, which decides his routes
  man: Record<string, string>; // defender -> the receiver he covers
};
type Ask = { x: number; side: number; kind: string; target?: string; pick: (n: number) => number };

const many = (n: number, one: string) => `${n || "no"} ${one}${n === 1 ? "" : "s"}`;
export const describe = (p: Personnel) => {
  const off = [many(p.wr, "receiver"), many(p.te, "tight end"), many(p.rb + p.fb, "back"), ...(p.ol > 0 ? [many(p.ol, "extra lineman").replace("linemans", "linemen")] : [])];
  return `${off.join(", ")}, ${{ S: "shotgun", P: "pistol", U: "under center" }[p.qb]}. Defense: ${p.dl} linemen, ${p.lb} linebackers, ${p.cb + p.s} backs${p.box ? `, ${p.box} in the box` : ""}.`
    .replace(/\b1 linemen/, "1 lineman").replace(/\b1 linebackers/, "1 linebacker").replace(/^./, (c) => c.toUpperCase());
};

export function lineUp(p: Personnel, { x, side, kind, target, pick }: Ask): Lineup {
  const room = 100 - x, run = kind === "run", tightField = room <= 4;
  const form: Record<string, V> = { C: [-0.8, 0], LG: [-1, -2.5], RG: [-1, 2.5], LT: [-1.2, -5], RT: [-1.2, 5], QB: [p.qb === "S" ? -5 : p.qb === "P" ? -4 : -1.2, 0] };
  const roles: Record<string, Role> = { C: "line", LG: "line", RG: "line", LT: "line", RT: "line", QB: "passer" };
  const spot: Lineup["spot"] = {};

  // ---- who's where: the backfield first, then the ends of the line, and everyone else splits out
  const people: Role[] = [...Array(p.rb).fill("back"), ...Array(p.fb).fill("full"), ...Array(p.te).fill("tight"), ...Array(p.ol).fill("line"), ...Array(p.wr).fill("wide")];
  const take = (...want: Role[]) => { for (const w of want) { const i = people.indexOf(w); if (i >= 0) return people.splice(i, 1)[0]; } return people.pop()!; };
  // a runner has to start back there, and a back who's thrown to can start in either place
  const inBack = Math.min(3, Math.max(run ? 1 : 0, p.backfield));
  const back: Role[] = [];
  for (let i = 0; i < inBack && people.length; i++) back.push(i ? take("full", "back", "tight") : take("back", "full", "tight"));
  const inline: Role[] = [];
  while (people.includes("line")) inline.push(take("line"));
  // with nobody in the backfield, one tight end usually splits out too
  let tights = people.filter((r) => r === "tight").length;
  if (!inBack && tights && pick(21) < 0.5 && target !== "TE") tights--;
  for (let i = 0; i < Math.min(4, tights); i++) inline.push(take("tight"));
  const split = people; // everyone left: receivers, and backs or tight ends split out

  // ---- the ends of the line. A tight end who's thrown to starts on the side the ball goes to.
  const strong = target === "TE" ? side : pick(22) < 0.6 ? 1 : -1, ends: { role: Role; at: V; side: number }[] = [];
  const onSide = { [-1]: 0, [1]: 0 } as Record<number, number>;
  const spread = pick(23);
  inline.forEach((role, i) => {
    const s = i === 0 ? strong : i === 1 ? (spread < 0.6 ? -strong : strong) : onSide[1] <= onSide[-1] ? 1 : -1, k = onSide[s]++;
    ends.push({ role, side: s, at: [k ? -2 : -1.4, s * (7.6 + 2.2 * k)] });
  });

  // ---- receivers: a real mix of two by two, three on a side and so on, with the target on his side
  const n = split.length, r = pick(24);
  let right = n === 0 ? 0 : n === 1 ? (r < 0.6 ? 1 : 0) : n === 2 ? (r < 0.75 ? 1 : r < 0.93 ? 2 : 0) : n === 3 ? (r < 0.4 ? 2 : r < 0.75 ? 1 : r < 0.93 ? 3 : 0) : n === 4 ? (r < 0.6 ? 2 : r < 0.92 ? 3 : 1) : r < 0.6 ? 3 : r < 0.8 ? 4 : 2;
  const cap = 3 - onSide[-1];
  if (onSide[1] >= 2) right = Math.min(right, 2);
  if (n - right > cap) right = n - cap;
  if (n && (target === "WR" || (target === "TE" && !inline.includes("tight")))) right = side > 0 ? Math.max(1, right) : Math.min(n - 1, right);
  const close = tightField || (inline.length >= 2 && pick(25) < 0.35); // tight splits
  const outer: { at: V; side: number; rank: number }[] = [];
  for (const s of [-1, 1]) {
    const c = s > 0 ? right : n - right, edge = 5 + 2.4 * (onSide[s] + 1);
    // (the usual view ends about 16 yards to the right of the ball, so nobody lines up past 15)
    const far = s < 0 ? 12.2 : Math.max(edge + 2.2 * (c - 1), close ? 11 + c : c >= 3 ? 15.2 : 13 + 2.2 * pick(26));
    // even spacing from the sideline man in, at least two yards and a bit apart
    const gap = c > 1 ? Math.max(2.2, Math.min(s < 0 ? 2.6 : c >= 3 && pick(27) < 0.35 ? 2.3 : 3.8, (far - edge) / (c - 1))) : 0;
    for (let k = 0; k < c; k++) outer.push({ side: s, rank: k, at: [k % 2 ? -2 : -1, s * (far - gap * k)] });
  }
  // the receiver who's thrown to goes on the ball's side; backs and tight ends split out inside
  const byRole = (want: Role) => { const i = split.indexOf(want); return i >= 0 ? split.splice(i, 1)[0] : undefined; };
  const wideMen = [...outer].sort((a, b) => a.rank - b.rank || (a.side === side ? -1 : 1)).map((o) => ({ ...o, role: byRole("wide") ?? byRole("tight") ?? byRole("back") ?? split.pop()! }));

  // ---- hand out the five names the plays use (RB always carries on a run)
  const names = ["TE", "X", "Z", "S"], men: { role: Role; at: V; spot: "wide" | "tight" | "back" }[] = [
    ...ends.map((e) => ({ ...e, spot: "tight" as const })), ...wideMen.map((w) => ({ ...w, spot: "wide" as const })),
  ];
  const depth = p.qb === "S" ? -5.4 : p.qb === "P" ? -7.2 : -7;
  back.forEach((role, i) => {
    const y = p.qb === "S" ? (i ? 2.6 : -2.6) * (run ? side : pick(28) < 0.5 ? 1 : -1) : 0;
    // a second back: beside the quarterback in the gun, in front of the runner (or offset) otherwise
    const at: V = i === 0 ? [depth, y] : i === 1 ? (p.qb === "S" ? [-5, y] : [p.qb === "P" ? -3.8 : -4.3, p.qb === "P" ? 2.4 * side : pick(29) < 0.55 ? 0 : 2.2 * side]) : [-3.6, -4.2 * side];
    men.splice(i, 0, { role, at, spot: "back" });
  });
  men.forEach((m, i) => {
    // the first back is RB; with an empty backfield RB is just another receiver
    const name = i === 0 && back.length ? "RB" : names.shift() ?? "RB";
    form[name] = m.at; roles[name] = m.role; spot[name] = m.spot;
  });

  // ---- the defense. Fewer than four linemen means linebackers stand up on the edges.
  const edges = Math.min(p.lb, p.dl >= 4 ? 0 : p.dl === 3 ? (p.lb >= 4 ? 2 : 1) : 4 - p.dl), front = Math.min(7, p.dl + edges);
  const def: { role: Role; at: V; man?: string }[] = [];
  const wideEnd = front >= 5 ? 7.2 : 6.2;
  for (let i = 0; i < front; i++) {
    const y = front === 1 ? 0 : -wideEnd + (2 * wideEnd * i) / (front - 1), out = i === 0 || i === front - 1, past = onSide[Math.sign(y) || 1] ? 1.3 : 0;
    def.push({ role: out && front > 2 ? "end" : "tackle", at: [1.4, out ? y + Math.sign(y) * past : y] });
  }
  let backers = p.lb - edges + (p.dl - (front - edges)), corners = p.cb, safeties = p.s;
  // corners take the split receivers from the outside in, then linebackers walk out and safeties come up
  const splitNames = Object.keys(spot).filter((k) => spot[k] === "wide").sort((a, b) => Math.abs(form[b][1]) - Math.abs(form[a][1]));
  const outside = [splitNames.find((k) => form[k][1] < 0), splitNames.find((k) => form[k][1] > 0)].filter(Boolean) as string[];
  const cover = [...outside, ...splitNames.filter((k) => !outside.includes(k))];
  const press = pick(30) < 0.45, inBox = p.box || front + backers;
  let walk = Math.max(0, front + backers - inBox), down = Math.max(0, inBox - front - backers);
  for (const k of cover) {
    const [, y] = form[k], first = outside.includes(k);
    if (corners > 0) { corners--; def.push({ role: "corner", at: [first ? (press || tightField ? 0.8 : 5.5) : press ? 2.6 : 4.5, y - Math.sign(y) * 0.8], man: k }); }
    else if (walk > 0 && backers > 0) { walk--; backers--; def.push({ role: "backer", at: [4, y - Math.sign(y) * 1.4], man: k }); }
    else if (safeties > 1) { safeties--; def.push({ role: "safety", at: [6.5, y - Math.sign(y) * 1], man: k }); }
  }
  const row = (c: number, half: number) => Array.from({ length: c }, (_, i) => (c === 1 ? 0 : -half + (2 * half * i) / (c - 1)));
  const lean = strong * 0.8;
  for (const y of row(backers, backers >= 4 ? 6 : backers === 3 ? 5 : 2.8)) def.push({ role: "backer", at: [tightField ? 3.6 : 4.8, y + lean] });
  // corners with nobody left to cover, and safeties the box count says were down, play near the line
  let edge = strong;
  const nearLine = (role: Role, d: number) => { def.push({ role, at: [d, edge * (backers >= 3 ? 9.2 : 7)] }); edge = -edge; };
  while (corners > 0) { corners--; if (down > 0) down--; nearLine("corner", 4.5); }
  while (down > 0 && safeties > (tightField ? 0 : 1)) { down--; safeties--; nearLine("safety", 5.8); }
  // whoever's left is deep, but never past the back of the end zone
  const deep = Math.min(13, room + 7);
  const spots: V[] = safeties === 1 ? [[deep, lean]] : safeties === 2 ? [[deep - 1, -6.5], [deep - 1, 7.5]] : row(safeties, 8).map((y) => [deep - (y ? 0 : -1), y]);
  for (const at of spots) def.push({ role: "safety", at });

  // spread out anyone who landed on top of someone else
  for (let k = 0; k < 6; k++) for (let i = 0; i < def.length; i++) for (let j = i + 1; j < def.length; j++) {
    const a = def[i].at, b = def[j].at, gap = Math.hypot(a[0] - b[0], a[1] - b[1]);
    if (gap < 1.9) { const m = def[i].role === "end" || def[i].role === "tackle" ? b : a; if (m === b) b[0] += 0.6; else (a[1] <= b[1] ? (a[1] -= 0.4, b[1] += 0.4) : (a[1] += 0.4, b[1] -= 0.4)); }
  }
  const dform: Record<string, V> = {}, droles: Record<string, Role> = {}, man: Record<string, string> = {};
  ["DE1", "DT1", "DT2", "DE2", "LB1", "LB2", "LB3", "CB1", "CB2", "FS", "SS"].forEach((name, i) => {
    dform[name] = def[i].at; droles[name] = def[i].role;
    if (def[i].man) man[name] = def[i].man!;
  });
  return { form, dform, roles, droles, spot, man };
}
