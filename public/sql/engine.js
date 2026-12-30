// Shared SQL engine for analysis posts: DuckDB in the browser, reading the site's Parquet files
// on Hugging Face. Same approach as the Data Room (src/pages/data/index.astro):
//  - tables are set up the first time a query names them
//  - file addresses are looked up once (skipping Hugging Face's redirect) and refreshed hourly
//  - per-season tables use their season=YYYY/ folders so filtered seasons are skipped
//  - results stream in batches; only the first maxRows rows are kept
//  - preload() gets a table's files at the same time, before a query asks (a query gets them one after another)
const BASE = "https://huggingface.co/datasets/Joelwin18/sports-data/resolve/main";
const WASM = "1.33.1-dev57.0";

let started = null;

export function engine() {
  if (!started) started = boot().catch((e) => { started = null; throw e; }); // (a failed start can be tried again)
  return started;
}

async function boot() {
  const listing = fetch(`${BASE}/catalog.json`).then((r) => r.json());
  listing.catch(() => {}); // (reported below, where it's needed)
  const duckdb = await import(`https://cdn.jsdelivr.net/npm/@duckdb/duckdb-wasm@${WASM}/+esm`);
  const bundle = await duckdb.selectBundle(duckdb.getJsDelivrBundles());
  const workerUrl = URL.createObjectURL(new Blob([`importScripts("${bundle.mainWorker}");`], { type: "text/javascript" }));
  const db = new duckdb.AsyncDuckDB(new duckdb.VoidLogger(), new Worker(workerUrl));
  await db.instantiate(bundle.mainModule, bundle.pthreadWorker);
  URL.revokeObjectURL(workerUrl);
  const conn = await db.connect();
  const catalog = await listing;
  for (const schema of Object.keys(catalog.schemas)) await conn.query(`create schema if not exists ${schema}`);
  const HTTP = duckdb.DuckDBDataProtocol.HTTP;

  const prepared = new Map(), loading = new Map(), held = new Set(); // held: files already here in full
  async function direct(f) {
    try {
      const r = await fetch(`${BASE}/${f}`, { method: "HEAD" });
      const exp = Number(new URL(r.url).searchParams.get("Expires"));
      if (r.ok && r.url !== `${BASE}/${f}` && exp) return { url: r.url, exp: exp * 1000 };
    } catch {}
    return { url: `${BASE}/${f}`, exp: Infinity };
  }
  async function prepare(sql) {
    for (const m of sql.matchAll(/\b(nfl_raw|nfl)\s*\.\s*(\w+)/gi)) {
      const schema = m[1].toLowerCase();
      const name = m[2].toLowerCase();
      const t = catalog.schemas[schema]?.[name];
      const id = `${schema}.${name}`;
      if (!t) continue;
      await loading.get(id);
      const urls = t.files.filter((f) => !held.has(f));
      if ((prepared.get(id) ?? 0) < Date.now() + 5 * 60e3) {
        const found = await Promise.all(urls.map(direct));
        await Promise.all(urls.map((f, i) => db.registerFileURL(f, found[i].url, HTTP, false)));
        prepared.set(id, Math.min(...found.map((d) => d.exp)));
      }
      // DuckDB opens the first file to learn the columns, so start with one that's here, or the one season asked for
      const one = id === "nfl.plays" && sql.match(/\bseason\s*=\s*(\d{4})\b/)?.[1];
      const first = (f) => Number(held.has(f)) + Number(!!one && f.includes(`season=${one}/`)) * 2;
      const order = [...t.files].sort((a, b) => first(b) - first(a));
      const files = order.map((f) => `'${f}'`).join(", ");
      const part = t.partition_by;
      const type = part && t.columns.find((c) => c.name === part)?.type;
      const opts = part ? `, hive_partitioning = true, hive_types = {'${part}': '${type ?? "INTEGER"}'}` : "";
      await conn.query(`create or replace view ${id} as select * from read_parquet([${files}]${opts})`);
    }
  }

  // Get a table's files (from this season on, if it's split by season), all at once. If any of it fails, queries read them the usual way.
  function preload(id, from) {
    const [schema, name] = id.split("."), t = catalog.schemas[schema]?.[name];
    if (!t || prepared.has(id)) return Promise.resolve();
    if (!loading.has(id)) loading.set(id, Promise.all(t.files.filter((f) => Number(f.match(/season=(\d+)/)?.[1] ?? from) >= from).map(async (f) => {
      const r = await fetch(`${BASE}/${f}`);
      if (!r.ok) return;
      await db.registerFileBuffer(f, new Uint8Array(await r.arrayBuffer()));
      held.add(f);
    })).catch(() => {}));
    return loading.get(id);
  }

  // One query at a time on the shared connection; cells wait their turn.
  let queue = Promise.resolve();
  function run(sql, { maxRows = 500 } = {}) {
    const job = queue.then(async () => {
      const t0 = performance.now();
      await prepare(sql);
      const reader = await conn.send(sql, true);
      let cols = [], types = [], total = 0;
      const rows = [];
      for await (const batch of reader) {
        if (!cols.length) {
          cols = batch.schema.fields.map((f) => f.name);
          types = batch.schema.fields.map((f) => String(f.type));
        }
        for (let i = 0; i < batch.numRows && rows.length < maxRows; i++) {
          const r = batch.get(i);
          rows.push(cols.map((c, j) => value(r?.[c], types[j])));
        }
        total += batch.numRows;
      }
      return { cols, types, rows, total, secs: (performance.now() - t0) / 1000 };
    });
    queue = job.catch(() => {});
    return job;
  }

  return { run, preload, catalog };
}

// Arrow values to plain JS: numbers stay numbers, dates become ISO strings.
function value(v, type) {
  if (v === null || v === undefined) return null;
  if (typeof v === "bigint") return Number(v);
  // DuckDB sums and decimal literals arrive as Arrow decimals: raw digits plus a scale in the type.
  if (/^Decimal/.test(type)) return Number(v) / 10 ** Number(type.match(/e\+?(-?\d+)\]/)?.[1] ?? 0);
  if (/^Date/.test(type)) return new Date(Number(v)).toISOString().slice(0, 10);
  if (/^Timestamp/.test(type)) return new Date(Number(v)).toISOString().replace("T", " ").slice(0, 19);
  if (typeof v === "object") return JSON.stringify(v, (_, x) => (typeof x === "bigint" ? Number(x) : x));
  return v;
}

// A link that opens a query in the Data Room (/data/#q=...).
export function dataRoomLink(sql) {
  const enc = btoa(unescape(encodeURIComponent(sql))).replace(/\+/g, "-").replace(/\//g, "_").replace(/=+$/, "");
  return `/data/#q=${enc}`;
}
