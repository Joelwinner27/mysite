// The board on the home page: every question, sorted by sport and topic.
// n = the label, c = children, href = the post it opens (ignored until the post has a page: hasPage in site.ts),
// a = an answer (drawn in red with ⇒). Labels ending in "?" are questions (drawn in yellow).
export interface BoardNode {
  n: string;
  c?: BoardNode[];
  href?: string;
  a?: boolean;
}

export const board: BoardNode[] = [
  {
    n: "NFL",
    c: [
      {
        n: "Models",
        c: [
          { n: "Power ratings", c: [{ n: "Least squares", href: "/ratings/" }] },
          {
            n: "Common bets",
            c: [
              { n: "Game lines", c: [{ n: "+/−" }, { n: "O/U" }, { n: "ML" }] },
              { n: "Prop bets", c: [{ n: "TD scorer", c: [{ n: "The baseline", href: "/analysis/first-touchdown/" }] }] },
              { n: "Parlays" },
            ],
          },
        ],
      },
      {
        n: "Analytics",
        c: [
          { n: "Expected points", href: "/analysis/football-states/", c: [{ n: "3.5 points a step, in a toy game", a: true }] },
          { n: "Down 14, go for 2?", href: "/analysis/go-for-two/", c: [{ n: "yes, but you'll probably still lose", a: true }] },
        ],
      },
    ],
  },
  { n: "CFB", c: [{ n: "Models", c: [{ n: "Power ratings + playoff odds", href: "/ratings/#college" }] }, { n: "Analytics", c: [{ n: "Michigan vs Indiana" }] }] },
  { n: "CBB", c: [{ n: "What does a champion look like?" }, { n: "KenPom's top 50, before games count" }] },
  { n: "MLB", c: [{ n: "Does Coors Field really play different?" }] },
];

// The labels from the top of the board down to the node that links to href.
export function trailTo(href: string, nodes: BoardNode[] = board, path: string[] = []): string[] | null {
  for (const node of nodes) {
    const here = [...path, node.n];
    if (node.href === href) return here;
    const below = node.c && trailTo(href, node.c, here);
    if (below) return below;
  }
  return null;
}
