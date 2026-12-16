# Data pipeline

Builds the sports database behind the site's SQL features. See [BUILD-LOG.md](BUILD-LOG.md) for how and why it was built, and [DATA-DICTIONARY.md](DATA-DICTIONARY.md) for every table and column.

Raw downloads and outputs live outside the repo, in `SPORTS_DATA` (default `C:/Users/winne/sports-data`).

## Layers

| Schema | Layer | Built as | Use it for |
|---|---|---|---|
| `nfl_raw.*` | Raw (bronze): nflverse files exactly as published | Tables | Columns the clean tables don't keep |
| `nfl.*` | Clean (silver): useful columns, renamed, typed, filtered | Views on `nfl_raw` | Almost everything |
| `nfl.ratings`, `nfl.predictions`, `nfl.rating_systems` | Derived (gold): computed by scripts | Tables | Rating history and track record |
| `nfl.team_seasons`, `nfl.decisions` | Derived (gold): SQL files in `sql/` | Tables | Season summaries; every 4th down and try after a touchdown |

Open `sports.duckdb` and both are there. `export.py` writes both layers to the web folder, with the clean views saved as their own files.

## Run it

```powershell
python -m venv C:\Users\winne\sports-data\.venv
C:\Users\winne\sports-data\.venv\Scripts\pip install -r pipeline\requirements.txt
$py = "C:\Users\winne\sports-data\.venv\Scripts\python.exe"

& $py pipeline\fetch.py            # download raw nflverse files (add --refresh-current in season)
& $py pipeline\build.py            # raw files -> sports.duckdb, as defined in tables.yml
& $py pipeline\validate.py         # checks; exits non-zero if anything is wrong
& $py pipeline\export.py           # web-ready Parquet + catalog.json + DATA-DICTIONARY.md
& $py pipeline\try_queries.py      # run sample_queries.sql against the exported files
```

On the Pi, set `SPORTS_DATA` to a folder on a USB drive and use `python3` paths.

## Files

| File | What it does |
|---|---|
| `tables.yml` | The source of truth: raw tables and their files; clean views with their key, filter and kept columns with descriptions |
| `fetch.py` | Downloads raw files from nflverse's GitHub releases |
| `build.py` | Loads raw tables, then creates the clean views on top, in `sports.duckdb`, with column comments |
| `validate.py` | Key, link, count, score and raw-to-clean checks; ERROR checks block publishing |
| `export.py` | Writes both layers as Parquet (big tables split by season), `catalog.json` and the data dictionary |
| `ratings_margin_ls.py` | The site's least-squares ratings: builds every week since 1999 and grades each prediction. `--check` compares with the live `src/data/ratings/nfl.json` |
| `try_queries.py` | Runs SQL against the exported files, set up the way the website will |
| `sample_queries.sql` | Example queries across tables |
