"""Build the database from the raw files, as described in tables.yml.

Usage:  python pipeline/build.py

Writes one DuckDB file (sports.duckdb):
  nfl_raw.*  tables, exact copies of the downloaded files (bronze)
  nfl.*      views on top of nfl_raw that select, rename, type and filter (silver)
  nfl.*      tables computed by scripts from the clean views, e.g. ratings (gold)
"""
import importlib
import os
import sys
import time

import duckdb

from common import DB_PATH, HERE, OUT, connect, load_spec, tables


def build_raw(con, schema, name, t):
    con.execute(f"""
        create or replace table {schema}.{name} as
        select * from read_parquet('{t['path']}', union_by_name = true)
    """)
    con.execute(f"comment on table {schema}.{name} is $${t['description']}$$")


def clean_sql(t):
    """The SELECT behind a clean view. Also used by export.py."""
    select = ",\n  ".join(f"{c['sql']} as \"{col}\"" for col, c in t["columns"].items())
    where = f"\nwhere {t['filter']}" if t.get("filter") else ""
    # `dedupe: <order by>` keeps one row per key: the first in that order.
    qualify = (f"\nqualify row_number() over (partition by {', '.join(t['key'])} order by {t['dedupe']}) = 1"
               if t.get("dedupe") else "")
    return f"select\n  {select}\nfrom {t['from']} as src{where}{qualify}"


def build_clean(con, schema, name, t):
    con.execute(f"create or replace view {schema}.{name} as\n{clean_sql(t)}")
    con.execute(f"comment on view {schema}.{name} is $${t['description']}$$")
    for col, c in t["columns"].items():
        con.execute(f"comment on column {schema}.{name}.\"{col}\" is $${c['desc']}$$")


_ran = set()


def build_derived(con, schema, name, t):
    """Run the table's script once (one script can create several tables), then check and document."""
    script = t["built_by"]
    if script.endswith(".sql"):
        # A SQL file whose query becomes the table (pipeline/sql/<file>).
        with open(os.path.join(HERE, "sql", script), encoding="utf-8") as f:
            con.execute(f"create or replace table {schema}.{name} as\n{f.read()}")
    elif script not in _ran:
        importlib.import_module(script).build(con)
        _ran.add(script)
    actual = [c for (c, *_) in con.execute(f"describe {schema}.{name}").fetchall()]
    if actual != list(t["columns"]):
        raise SystemExit(f"{schema}.{name}: columns {actual} don't match tables.yml {list(t['columns'])}")
    con.execute(f"comment on table {schema}.{name} is $${t['description']}$$")
    for col, c in t["columns"].items():
        con.execute(f"comment on column {schema}.{name}.\"{col}\" is $${c['desc']}$$")


def main():
    os.makedirs(OUT, exist_ok=True)
    tmp = DB_PATH + ".building"
    if os.path.exists(tmp):
        os.remove(tmp)
    con = connect(tmp)
    spec = load_spec()
    for schema in spec:
        con.execute(f"create schema if not exists {schema}")
    for layer, build in (("raw", build_raw), ("clean", build_clean), ("derived", build_derived)):
        for schema, name, t in tables(spec, layer):
            started = time.time()
            build(con, schema, name, t)
            n = con.execute(f"select count(*) from {schema}.{name}").fetchone()[0]
            ncols = len(con.execute(f"describe {schema}.{name}").fetchall())
            kind = "view " if layer == "clean" else "table"
            print(f"{kind} {schema + '.' + name:28} {n:>10,} rows  {ncols:>3} cols  {time.time() - started:5.1f}s")
    con.close()
    os.replace(tmp, DB_PATH)  # only replace the real database once everything built
    print(f"wrote {DB_PATH}  ({os.path.getsize(DB_PATH) / 1e6:.0f} MB)")


if __name__ == "__main__":
    sys.exit(main())
