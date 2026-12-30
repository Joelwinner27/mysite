import type { CollectionEntry } from "astro:content";

export const site = {
  name: "Joel Winner",
  title: "Joel Winner · Sports analytics and data work",
  description:
    "Joel Winner's sports analytics site: NFL and college playoff power ratings, posts that show all the math, and every NFL play since 1999 to watch or query yourself.",
  email: "Joelwinner.127@gmail.com",
  // X handle without the @. Leave empty to hide the follow button.
  x: "",
  links: {
    linkedin: "https://www.linkedin.com/in/joel-winner/",
    github: "https://github.com/Joelwinner27",
  },
};

// What the site builds while it is rebuilt as the chalkboard. Anything else is left out of the build and its
// old link forwards to the home page (netlify.toml). Add an id here to bring it back.
export const shown = {
  analysis: ["first-touchdown", "go-for-two", "football-states", "march-madness-analysis", "mlb_park_factors_analysis"],
  projects: ["pi-scoreboard"],
};
// College projects, kept as they were inside the chalk layout. Drawn on the projects page.
export const college = ["march-madness-analysis", "mlb_park_factors_analysis"];
// Does this post have a page right now? Links to a post check this first. (The ratings page is always there.)
export const hasPage = (href: string) => href.startsWith("/ratings/") || shown.analysis.some((id) => href === `/analysis/${id}/`);

export const nav = [
  { label: "Board", href: "/board/" },
  { label: "Ratings", href: "/ratings/" },
  { label: "Data", href: "/data/" },
  { label: "Projects", href: "/projects/" },
  { label: "About", href: "/about/", footer: true }, // (no room up top on a phone: the footer has it there)
];

export const typeLabel: Record<CollectionEntry<"analysis">["data"]["type"], string> = {
  "quick-hit": "Quick hit",
  analysis: "Analysis",
  "deep-dive": "Deep dive",
};

export const byNewest = <T extends { data: { date: Date } }>(a: T, b: T) => b.data.date.valueOf() - a.data.date.valueOf();

export const readingTime = (body = "") => {
  // Skip code, embedded styles and scripts, and tags (rendered R output carries a lot of each).
  const prose = body
    .replace(/```[\s\S]*?```/g, "")
    .replace(/<(style|script)[\s\S]*?<\/\1>/g, "")
    .replace(/<[^>]+>/g, " ");
  const words = prose.split(/\s+/).filter(Boolean).length;
  return `${Math.max(1, Math.round(words / 230))} min read`;
};

export const formatDate = (d: Date) =>
  d.toLocaleDateString("en-US", { month: "short", day: "numeric", year: "numeric", timeZone: "UTC" });

export const shortDate = (d: Date) => d.toLocaleDateString("en-US", { month: "short", day: "numeric", timeZone: "UTC" });
