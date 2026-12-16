"""Run SQL against the exported Parquet files, set up the way the website will set them up.

Usage:  python pipeline/try_queries.py [file.sql]     (default: pipeline/sample_queries.sql)

Reads out/web/catalog.json and creates one view per table over its files, so a
query here behaves like the same query in the browser.
"""
import json
import os
import sys
import time

import duckdb

from common import HERE, OUT


def connect():
    web = f"{OUT}/web"
    with open(f"{web}/catalog.json", encoding="utf-8") as f:
        catalog = json.load(f)
    con = duckdb.connect()
    for schema, tables in catalog["schemas"].items():
        con.execute(f"create schema if not exists {schema}")
        for name, t in tables.items():
            files = ", ".join(f"'{web}/{p}'" for p in t["files"])
            con.execute(f"create view {schema}.{name} as select * from read_parquet([{files}])")
    return con


def main():
    sys.stdout.reconfigure(encoding="utf-8")
    path = sys.argv[1] if len(sys.argv) > 1 else os.path.join(HERE, "sample_queries.sql")
    con = connect()
    for stmt in open(path, encoding="utf-8-sig").read().split("\n---\n"):
        if not stmt.strip():
            continue
        title = ([l for l in stmt.splitlines() if l.startswith("--")] or ["-- (query)"])[-1]
        started = time.time()
        rel = con.sql(stmt)
        print(f"\n{title}")
        rel.show(max_rows=30, max_width=200)
        print(f"({time.time() - started:.2f}s)")


if __name__ == "__main__":
    sys.exit(main())
