// Share images (1200×630) for X and LinkedIn, rendered at build time with satori.
import type { APIRoute, GetStaticPaths } from "astro";
import { getCollection } from "astro:content";
import { readFile } from "node:fs/promises";
import satori from "satori";
import { Resvg } from "@resvg/resvg-js";
import { shown } from "../../data/site";

const font = (pkg: string, file: string) => readFile(`node_modules/@fontsource/${pkg}/files/${file}`);
const fonts = Promise.all([font("rubik", "rubik-latin-600-normal.woff"), font("rubik", "rubik-latin-400-normal.woff")]);

interface Card {
  kicker: string;
  title: string;
  summary: string;
  image?: string;
}

export const getStaticPaths: GetStaticPaths = async () => {
  const analysis = await getCollection("analysis", (p) => shown.analysis.includes(p.id));
  const projects = await getCollection("projects", (p) => shown.projects.includes(p.id));
  return [
    {
      params: { route: "home" },
      props: {
        kicker: "the board",
        title: "Every question I've chased,\nworked out on a chalkboard.",
        summary: "Sports analytics with the math written out and live SQL you can edit.",
      },
    },
    ...analysis.map((p) => ({
      params: { route: `analysis/${p.id}` },
      props: { kicker: p.data.sport, title: p.data.title, summary: p.data.summary, image: p.data.chart ?? p.data.thumbnail },
    })),
    ...projects.map((p) => ({
      params: { route: `projects/${p.id}` },
      props: { kicker: `Project · ${p.data.sport}`, title: p.data.title, summary: p.data.summary, image: p.data.thumbnail },
    })),
  ];
};

const el = (type: string, style: Record<string, unknown>, children?: unknown, extra: Record<string, unknown> = {}) => ({
  type,
  props: { style, children, ...extra },
});

// Cut at a word boundary so long summaries never run into the footer.
const clip = (s: string, max: number) => (s.length <= max ? s : s.slice(0, s.lastIndexOf(" ", max)) + "…");

export const GET: APIRoute = async ({ props }) => {
  const { kicker, title, image } = props as Card;
  const summary = clip((props as Card).summary, image ? 110 : 160);
  const titleSize = image ? (title.length > 48 ? 50 : 60) : 76;
  const [rubik600, rubik400] = await fonts;
  const src = image ? `data:image/png;base64,${(await readFile(`public${image}`)).toString("base64")}` : undefined;

  const text = el("div", { display: "flex", flexDirection: "column", flex: 1, gap: 24 }, [
    el("div", { fontFamily: "Rubik", fontSize: 24, color: "#8e8e87" }, kicker),
    el("div", { fontFamily: "Rubik", fontWeight: 600, fontSize: titleSize, lineHeight: 1.12, color: "#ecece6", whiteSpace: "pre-wrap" }, title),
    el("div", { fontFamily: "Rubik", fontSize: 28, lineHeight: 1.4, color: "#d9d9d3" }, summary),
  ]);
  const chart = src
    ? el("div", { display: "flex", width: 460, height: 340, border: "1px solid #3a3d3b", borderRadius: 10, background: "#161817", padding: 12, alignItems: "center", justifyContent: "center" }, [
        el("img", { maxWidth: "100%", maxHeight: "100%", objectFit: "contain" }, undefined, { src }),
      ])
    : null;

  const tree = el("div", { display: "flex", flexDirection: "column", width: 1200, height: 630, background: "#232625", padding: 56 }, [
    el("div", { display: "flex", flex: 1, gap: 40, alignItems: "center" }, chart ? [text, chart] : [text]),
    el("div", { display: "flex", justifyContent: "space-between", borderTop: "1px solid #5e5e58", paddingTop: 20, fontFamily: "Rubik", fontSize: 22, color: "#8e8e87" }, [
      el("div", {}, "Joel Winner"),
      el("div", {}, "joelwinner.org"),
    ]),
  ]);

  const svg = await satori(tree as never, {
    width: 1200,
    height: 630,
    fonts: [
      { name: "Rubik", data: rubik600, weight: 600, style: "normal" },
      { name: "Rubik", data: rubik400, weight: 400, style: "normal" },
    ],
  });
  const png = new Resvg(svg, { fitTo: { mode: "width", value: 1200 } }).render().asPng();
  return new Response(png, { headers: { "Content-Type": "image/png" } });
};
