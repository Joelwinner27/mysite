"""Build the database from the raw files, as described in tables.yml.

Usage:  python pipeline/build.py

Writes one DuckDB file (sports.duckdb):
  nfl_raw.*  tables, exact copies of the downloaded files (bronze)
  nfl.*      views on top of nfl_raw that select, rename, type and filter (silver)
"""
import os
import sys
import time

import duckdb

from common import DB_PATH, OUT, load_spec, tables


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
    return f"select\n  {select}\nfrom {t['from']} as src{where}"


def build_clean(con, schema, name, t):
    con.execute(f"create or replace view {schema}.{name} as\n{clean_sql(t)}")
    con.execute(f"comment on view {schema}.{name} is $${t['description']}$$")
    for col, c in t["columns"].items():
        con.execute(f"comment on column {schema}.{name}.\"{col}\" is $${c['desc']}$$")


def main():
    os.makedirs(OUT, exist_ok=True)
    tmp = DB_PATH + ".building"
    if os.path.exists(tmp):
        os.remove(tmp)
    con = duckdb.connect(tmp)
    spec = load_spec()
    for schema in spec:
        con.execute(f"create schema if not exists {schema}")
    for layer, build in (("raw", build_raw), ("clean", build_clean)):
        for schema, name, t in tables(spec, layer):
            started = time.time()
            build(con, schema, name, t)
            n = con.execute(f"select count(*) from {schema}.{name}").fetchone()[0]
            ncols = len(con.execute(f"describe {schema}.{name}").fetchall())
            kind = "table" if layer == "raw" else "view "
            print(f"{kind} {schema + '.' + name:28} {n:>10,} rows  {ncols:>3} cols  {time.time() - started:5.1f}s")
    con.close()
    os.replace(tmp, DB_PATH)  # only replace the real database once everything built
    print(f"wrote {DB_PATH}  ({os.path.getsize(DB_PATH) / 1e6:.0f} MB)")


if __name__ == "__main__":
    sys.exit(main())
