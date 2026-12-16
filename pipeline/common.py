"""Shared helpers: paths and reading tables.yml."""
import os
import yaml

HERE = os.path.dirname(os.path.abspath(__file__))
DATA = os.environ.get("SPORTS_DATA", os.path.expanduser("~/sports-data")).replace("\\", "/")
RAW = f"{DATA}/raw"
OUT = f"{DATA}/out"
DB_PATH = f"{OUT}/sports.duckdb"
LIVE = f"{DATA}/live"  # what the site published, recovered from git history (live_snapshots.py)


def connect(path=DB_PATH, read_only=False):
    """Open DuckDB. On the Pi, DUCKDB_MEMORY_LIMIT / DUCKDB_THREADS keep it from crowding the TV."""
    import duckdb
    con = duckdb.connect(path, read_only=read_only)
    if os.environ.get("DUCKDB_MEMORY_LIMIT"):
        con.execute(f"set memory_limit = '{os.environ['DUCKDB_MEMORY_LIMIT']}'")
        con.execute(f"set temp_directory = '{OUT}/duckdb_tmp'")
    if os.environ.get("DUCKDB_THREADS"):
        con.execute(f"set threads = {int(os.environ['DUCKDB_THREADS'])}")
    return con


def load_spec():
    """Return {schema: {table: spec}}.

    Each table gets a `layer`: "raw" (has `source`, all columns kept as-is),
    "clean" (has `from`, an explicit column list) or "derived" (has `built_by`,
    a script in this folder that creates it). Columns are normalized to {sql, desc}.
    """
    with open(os.path.join(HERE, "tables.yml"), encoding="utf-8") as f:
        spec = yaml.safe_load(f)
    for schema, tables in spec.items():
        for name, t in tables.items():
            if t.get("columns") == "all":
                t["layer"] = "raw"
                # raw files for nfl_raw live in raw/nfl/...
                t["path"] = f"{RAW}/{schema.removesuffix('_raw')}/{t['source']}"
                continue
            t["layer"] = "derived" if t.get("built_by") else "clean"
            cols = {}
            for col, v in t["columns"].items():
                if isinstance(v, str):
                    v = {"sql": f'src."{col}"', "desc": v}
                cols[col] = v
            t["columns"] = cols
    return spec


def tables(spec, layer=None):
    """Yield (schema, name, table) in file order, optionally for one layer."""
    for schema, ts in spec.items():
        for name, t in ts.items():
            if layer is None or t["layer"] == layer:
                yield schema, name, t
