import { defineConfig } from "astro/config";
import sitemap from "@astrojs/sitemap";
import tailwindcss from "@tailwindcss/vite";
import remarkMath from "remark-math";
import rehypeKatex from "rehype-katex";

export default defineConfig({
  site: "https://joelwinner.org",
  // The two film prototypes only exist on the dev server; a real build just sends them home.
  integrations: [sitemap({ filter: (page) => !/\/film(-compare)?\/$/.test(page) })],
  devToolbar: { enabled: false },
  vite: { plugins: [tailwindcss()] },
  markdown: {
    shikiConfig: { theme: "github-dark" },
    // Math in posts: $$...$$ inline or on its own lines. Single $ stays a plain dollar sign
    // so prices and R code like df$col are left alone.
    remarkPlugins: [[remarkMath, { singleDollarTextMath: false }]],
    rehypePlugins: [rehypeKatex],
  },
});
