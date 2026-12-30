// Hand drawn chalk strokes as SVG paths. The wobble comes from a seed, so a stroke looks the same on every build.
const rng = (seed: number) => () => ((seed = (seed * 16807 + 11) % 2147483647) / 2147483647) * 2 - 1;
const n = (v: number) => v.toFixed(1);

/** A line that isn't quite straight. */
export function stroke(x1: number, y1: number, x2: number, y2: number, seed = 1, wob = 2) {
  const r = rng(seed * 7919 + 13); r();
  const at = (t: number) => `${n(x1 + (x2 - x1) * t + r() * wob)} ${n(y1 + (y2 - y1) * t + r() * wob)}`;
  return `M${n(x1 + r())} ${n(y1 + r())} C${at(0.3)} ${at(0.7)} ${n(x2 + r())} ${n(y2 + r())}`;
}

/** A loop drawn around something: it overshoots where it started, like a hand does. */
export function loop(w: number, h: number, seed = 1) {
  const r = rng(seed * 104729 + 7); r();
  const cx = w / 2, cy = h / 2, pts: string[] = [];
  const from = -2.3 + r() * 0.3, turn = Math.PI * 2 + 0.55;
  for (let i = 0; i <= 16; i++) {
    const a = from + (turn * i) / 16, grow = 0.9 + 0.08 * (i / 16) + r() * 0.025;
    pts.push(`${n(cx + Math.cos(a) * cx * grow)} ${n(cy + Math.sin(a) * cy * grow)}`);
  }
  // smooth through the points
  let d = `M${pts[0]}`;
  for (let i = 1; i < pts.length - 1; i++) {
    const [ax, ay] = pts[i].split(" ").map(Number), [bx, by] = pts[i + 1].split(" ").map(Number);
    d += ` Q${pts[i]} ${n((ax + bx) / 2)} ${n((ay + by) / 2)}`;
  }
  return d;
}

/** A bent arrow with its head at the end. */
export function arrow(x1: number, y1: number, x2: number, y2: number, bend = 0.25) {
  const mx = (x1 + x2) / 2 - (y2 - y1) * bend, my = (y1 + y2) / 2 + (x2 - x1) * bend;
  const a = Math.atan2(y2 - my, x2 - mx), head = (o: number) => `${n(x2 - Math.cos(a + o) * 11)} ${n(y2 - Math.sin(a + o) * 11)}`;
  return `M${n(x1)} ${n(y1)} Q${n(mx)} ${n(my)} ${n(x2)} ${n(y2)} M${head(0.45)} L${n(x2)} ${n(y2)} L${head(-0.55)}`;
}

/** Tally marks, in fives. Returns the path and how wide it came out. */
export function tally(count: number, seed = 1) {
  const r = rng(seed * 6007 + 3); r();
  let d = "", x = 6;
  for (let i = 1; i <= count; i++) {
    if (i % 5 === 0) { d += `M${n(x - 46 + r() * 2)} ${n(29 + r() * 2)} L${n(x - 4 + r() * 2)} ${n(9 + r() * 2)} `; x += 12; }
    else { d += `M${n(x + r() * 1.5)} ${n(5 + r() * 2)} L${n(x + r() * 2)} ${n(34 + r() * 2)} `; x += 10; }
  }
  return { d, w: x + 4 };
}
