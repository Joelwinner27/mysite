# Building the sports database: build log

A running record of how the database behind the site's SQL features gets built: the decisions, the numbers, and the things that went wrong. Written as it happens, to turn into a post later.

## The goal

A free, queryable sports database that anyone can run SQL against in their browser, starting with the NFL. It should be general enough to answer many questions, not built around one article.

## The stack, and why

| Piece | Role | Why this one |
|---|---|---|
| **nflverse** | Source data | Free, CC-BY-4.0, play-by-play back to 1999, already published as Parquet |
| **Parquet** | File format | Columnar and compressed; a query reads only the columns and row groups it needs |
| **DuckDB** | Query engine | Runs SQL directly on Parquet files, and has a WebAssembly build that runs in the browser, so there's no database server to pay for |
| **Hugging Face** (planned) | Hosting for big files | Free public dataset hosting; keeps large files out of the site's git history |
| **Raspberry Pi** (planned) | Scheduler | Already on 24/7 running the ratings and the line board |

Storage and compute are separate: Hugging Face only hands out files, DuckDB only reads them. Either can be swapped without touching the other.

## Phase 1: core NFL tables

### 2026-12-15: Exploring the data first

Before designing anything, I downloaded 2015–2026 play-by-play and asked it questions from two existing posts.

- Each season of play-by-play is about 21 MB as Parquet: ~48,000 plays and **372 columns**.
- Every query ran in under 0.1 seconds on a laptop.
- Keeping only the ~30 columns those questions needed shrank 12 seasons from 255 MB to **16 MB**. Column trimming is the single biggest lever on size.
- Findings that checked the go-for-2 post against real games:
  - Two-point conversion rate 2015–2026: about **48%** a season, ranging 40–55%. Extra points: **93–96%**.
  - Teams down 14 that score a 4th-quarter TD went for 2 right away **0%** of the time in 2015–2017 and **53%** in 2025.
  - Overtime isn't a coin flip: the team with the first OT possession won **55–59%**.
- And the football-states post: real expected points on 1st and 10 rise almost linearly, about +0.5 points per 10 yards, and the average EPA across 443,000 snaps is **0.000**.

The lesson: the data is small enough to serve from static files if it's trimmed, and the interesting questions span several tables (plays, games, players), so the design should be a connected set of tables rather than one big export.

### 2026-12-15: Design decisions

- **Tables are namespaced by sport** (`nfl.plays`, later `cfb.plays`), so new sports slot in without renaming anything.
- **Six core tables first:** `teams`, `players`, `games`, `plays`, `team_games`, `player_games`. Joined by `game_id`, `player_id` and team abbreviation.
- **Ratings are stored long, not wide:** one row per (system, team, week) with a `system` column, so new rating systems are new rows, not new columns.
- **Raw data lives outside OneDrive and outside git** (`C:\Users\winne\sports-data`). Only code and small tables go in the repo.
- **Python for the pipeline** (not R), because it runs easily on the Pi. Analysis can still use R against the same DuckDB file.
- **One config file (`tables.yml`)** lists every kept column with a plain-English description. It drives the build, the catalog and the data dictionary, so they can't drift apart.

### 2026-12-15: Fetch

`fetch.py` reads the file list from nflverse's GitHub releases and downloads play-by-play, schedules, teams, players and weekly team and player stats from 1999 on: **718 MB in about a minute.** Past seasons are kept; only the current season is re-downloaded on later runs.

### 2026-12-15: Looking before choosing columns

Before writing `tables.yml`, I checked how the sources fit together:

- **44,000 "plays" aren't plays.** Rows like `END QUARTER 3`, `GAME` and `Two-Minute Warning` have no play type. They're dropped from `nfl.plays`.
- **`desc` is a reserved word in SQL**, so nflverse's play description column would need quotes in every query. Renamed to `description`.
- **The Rams have two codes** in the teams file (`LA` and `LAR`); the games use `LA`. Teams that moved keep their old codes in old seasons (OAK, SD, STL), so `nfl.teams` gets a `franchise` column mapping each code to today's team.
- **IDs line up almost perfectly:** every play's game is in the schedule, and only 2 of 4,249 player IDs in play-by-play are missing from the players file.
- **`spread_line` is positive when the home team is favored.** When it's over 3, the home team won by 7.9 on average. Easy to get backwards, so the description says it in capitals.
- **Some stats only exist from 2006:** air yards and completion probability are empty before then. Noted in their descriptions.
- **Doubles everywhere.** nflverse stores downs, quarters and yes/no flags as decimals. The build casts them to small integers and true/false, so `where sack` works instead of `where sack = 1.0`.

### 2026-12-15: Build

`build.py` turns `tables.yml` into SQL and builds every table into one DuckDB file, attaching each column's description as a comment. The whole build takes **about 4 seconds**.

| Table | Rows | Columns kept |
|---|---|---|
| `nfl.teams` | 35 | 9 of 16 |
| `nfl.players` | 26,513 | 18 of 39 |
| `nfl.games` | 7,548 | 34 of 46 |
| `nfl.plays` | 1,271,846 | 77 of 372 |
| `nfl.team_games` | 14,962 | 31 of 138 |
| `nfl.player_games` | 490,034 | 48 of 150 |

### 2026-12-15: Validation found four real problems

`validate.py` runs 18 checks: unique keys, every link between tables, games per season, and final scores against the raw play-by-play. The first run failed four of them, and each one was worth finding:

1. **A team stats row with no team.** A malformed source row; filtered out.
2. **544 player stat rows with no player.** Early-2000s stats nflverse couldn't credit to anyone; filtered out.
3. **2022 had 271 regular-season games, not 272.** Not a bug: Bills at Bengals on January 2, 2023 was canceled after Damar Hamlin's cardiac arrest. Written into the check as a known exception.
4. **Three 1999–2000 games have no play-by-play at all** in the source. Listed as known gaps, so any new gap still fails.

After the fixes, everything passes. Three warnings remain within tolerance: 9 run or pass plays with no EPA, and a handful of player IDs missing from the players file.

### 2026-12-15: Export

`export.py` writes the web version: big tables split into one Parquet file per season, everything else one file per table, plus `catalog.json` (every table's files, row count, columns and descriptions) and the generated data dictionary.

- **Total: 108.6 MB.** Plays is 98.5 MB across 28 files, about 3.5 MB a season. Everything else together is under 10 MB.
- From 718 MB raw to 109 MB published, mostly by dropping 295 of the 372 play-by-play columns.
- Row groups are kept to 50,000 rows, so the browser can fetch a slice of a season instead of the whole file.

### 2026-12-15: First real queries

`try_queries.py` sets up the exported files exactly the way the website will (from `catalog.json`) and runs queries that join tables. Every one ran in under 0.1 seconds:

- **4th-down aggression:** on 4th and 1–2 between the 40s, teams went for it **28%** of the time in 1999 and **76%** in 2025. The jump starts in 2018.
- **Home-field advantage:** the home team won by about 2.5 points a game through 2018, then **−0.05 in 2019** and **+0.14 in 2020** (the empty-stadium season). It has come back to about 2.
- **Wind:** games with 15+ mph wind land 1–1.6 points under the betting total; calm games go 1.1 over.
- **Best rookie QB seasons since 2010 by passing EPA:** Dak Prescott (2016, a 4th-round pick) leads Justin Herbert and RG3.
- **3rd and long since 2015:** Brock Purdy's EPA per dropback (0.232) is double the next QB's, Patrick Mahomes at 0.111.

### 2026-12-15: Splitting into raw and clean layers (bronze → silver)

The first version threw away 295 of the 372 play-by-play columns at build time. If someone later wanted one of them, it meant changing the pipeline. So the database now has two layers, the "medallion" pattern from data engineering:

| Layer | Schema | What it is | Built as |
|---|---|---|---|
| Bronze | `nfl_raw.*` | nflverse's files exactly as published: every column, every row | Tables |
| Silver | `nfl.*` | Useful columns, renamed, typed, marker rows removed, team codes mapped | **Views** on the raw tables |
| Gold | `nfl.*` | Summaries (team seasons, decisions, ratings) | Later |

Why views for the clean layer:

- **One copy of the data.** The raw tables are the only stored data; the clean tables are just SQL on top of them, so they can't drift out of sync.
- **Cleaning is visible.** Every rename, cast and filter is in the view's definition, and `tables.yml` still generates it.
- **Raw is always there.** A missing column is one `nfl_raw` query away, or one line in `tables.yml` to promote it.

For the website, the clean views are still written out as their own files. Small, pre-filtered files load faster in a browser than reaching into the 372-column raw files every time.

| | Raw (bronze) | Clean (silver) |
|---|---|---|
| Plays rows | 1,315,842 | 1,271,846 |
| Plays columns | 372 | 77 |
| Web files | 403.5 MB | 108.6 MB |

A new check confirms the clean `plays` view drops **only** the 43,996 marker rows. The full build is now about 45 seconds, almost all of it loading 1.3 million 372-column rows.

### 2026-12-15: The raw layer, and why the clean one exists

The first query written against the raw layer (the longest drives of 2025) came back wrong in two ways that are a good argument for the clean layer:

1. **A team called `NULL`.** Raw still includes the marker rows, so they showed up as a drive.
2. **Drive times are text.** `drive_time_of_possession` is stored as `'9:54'`, so `max()` compares alphabetically and `'9:54'` beats `'10:30'`. The query reported a 9:54 drive as the longest; converting to seconds found the real one, a **12:01** Vikings touchdown drive against Washington in week 14.

Neither problem exists in the clean layer, which is exactly its job. Raw is for when you need a column the clean tables don't have, with care.
