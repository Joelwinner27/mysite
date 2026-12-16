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
| Gold | `nfl.*` | Summaries (team seasons, decisions, ratings) | Built in phases 2 and 3 (below) |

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

## Phase 2: ratings history

### 2026-12-15: Rebuilding the live model without its code

The site's power ratings had been live for two days, computed on the Pi by a separate project. Its code isn't in this repo, so the first step was to rebuild the model from what the Ratings page says it does:

- home margin = home field + home rating − away rating, for every game played this season;
- the ratings and home field are whatever minimizes the sum of squared misses (least squares);
- neutral-site games get no home field.

Two details had to be inferred. **Ratings average zero** ("points better than an average team"): with 32 team columns that always sum to zero, the system is one short of full rank, and NumPy's minimum-norm least-squares answer is exactly the zero-average one. **The typical miss is σ = √(SSE / (games − 33))**: one degree of freedom per team plus home field. That gives the live page's 11.76 exactly; dividing by games alone would give 10.79.

The check against the live file for 2026 through week 14:

| | Live site | Rebuilt |
|---|---|---|
| Games | 208 | 208 |
| Home field | +0.95 | +0.95 |
| Sum of squared misses | 24,220 | 24,220 |
| Typical miss | 11.76 | 11.76 |
| Largest rating difference, 32 teams | | 0.005 points (rounding) |
| Week 14 predictions, 15 games | | within 0.05 points and 0.05% win chance |

One snag on the way: the live file uses ESPN's team codes (`LAR`) and the database uses nflverse's (`LA`).

### 2026-12-15: Three tables, built to hold more than one rating system

- **`nfl.rating_systems`:** one row per system (name, method, units, when it went live).
- **`nfl.ratings`:** every team's rating after every week of every season, **long format** with a `system` column, so a new rating system is new rows, never new columns.
- **`nfl.predictions`:** every game's predicted margin and win chance from the ratings *before* that week, graded against the result and the closing Vegas spread.

The history is honest: ratings "after week W" use only games through week W, and each prediction uses only the ratings from before its week, exactly what the live model would have published. Every row has `is_backfill`, so rebuilt history and live-published numbers can be told apart once the Pi starts writing live rows.

Result: **18,689 weekly team ratings and 7,040 graded predictions**, 1999–2026 (trimmed the next day; see the week-3 rule below). Each season starts from scratch, like the live model, so week 1 has no predictions. Playoff games are included in the fit, continuing the week count.

New checks: every week's ratings average zero, every completed game after week 1 has a prediction, and **the rebuilt 2026 week-14 ratings must match the live file**, so the database and the site can't quietly disagree.

### 2026-12-15: What the history shows

- **The model vs. Vegas** (weeks 4 on): it picks the winner **56–69%** of the time depending on the season, and beats the spread about **half** the time (41.6% to 56.0%). Its average miss is about a point worse than the closing line every season. That's about right for one number per team against a market.
- **Best regular seasons since 1999:** 2007 Patriots **+20.1**, then the 2019 Ravens (+15.6), 2010 Patriots (+15.4) and 2024 Lions (+13.8).
- **The early-season problem.** Week 3 predictions miss by **27.6 points** on average, more than double any other week. After week 2 there are 32 games and 33 unknowns (32 teams plus home field), so least squares can fit every game *exactly*, and it does: the biggest rating averages 44 points and once reached **80**. By week 4 it settles, but the model isn't trustworthy until about week 6, when its average miss gets within 2 points of Vegas. From week 11 on it's within a point.

That last one is a property of the model, not the rebuild, and the live version will do the same next September. The rebuild deliberately keeps it, because the point is an honest track record. It's also the natural reason for a second rating system, for example one that starts each season from last year's ratings, which the long-format `ratings` table is built to hold side by side.

### 2026-12-16: Two solvers, one bug, and a week-3 rule

The Pi's `ratings.py` (now readable over SSH) solves the same least squares a different way: it builds the normal equations by hand, adds a Lagrange-multiplier row to force the ratings to sum to zero, and runs Gaussian elimination in pure Python. The pipeline uses NumPy's least-squares solver. Run side by side on 2024–2026, they agree to 0.000 points from week 3 on.

They split in the first two weeks, because then the games don't determine the ratings at all. After week 1 every team has played one opponent, so nothing connects the Bills to the Rams. After week 2 some groups of teams still haven't played a common opponent. Any number of rating sets fit equally well.

| After | Pi's solver | NumPy |
|---|---|---|
| Week 1 | Crashes (division by zero), all 3 seasons | Returns the smallest-numbers answer, still arbitrary |
| Week 2 | Runs, but differs by 51–56 points in 2025 and 2026 (one team at 93) | Different, still extreme |
| Week 3 on | Identical | Identical |

The live system went up in December, so it had never hit this. Next September it would have crashed after week 1 and possibly published nonsense after week 2.

**The decision: no ratings until week 3 is complete, in both places.** The pipeline also refuses any week where the games don't determine the ratings. No week from week 3 on, in any season since 1999, has tripped that check. History shrank to 16,903 weekly ratings and 6,165 graded predictions (week 4 on), and the week-3 27.6-point blowup is gone. Week 4 is still the model's worst week (15.8-point average miss vs. Vegas's 10.6), since the week-3 ratings rest on only three games per team.

## Phase 4: daily updates

### 2026-12-16: From the Pi to GitHub Actions

The first plan was to run the daily update on the Raspberry Pi that already publishes the ratings. It got as far as a working install (DuckDB in its own environment, a 7:30 AM timer, memory capped at 1.2 GB so the line board on the TV stayed smooth) when Joel asked the right question: why should the Pi download 718 MB of NFL data at all?

It shouldn't. Hugging Face only stores files, so *something* has to download, build and upload, but that something can be GitHub's servers. Actions is free for public repos, and nflverse publishes on GitHub, so the download is fast. The Pi's part shrank to what it already does: its 6 AM ratings commit is what starts the workflow. Nothing about the Pi changed, and everything installed on it was removed.

How a run works:

1. **Published ratings from git history.** The Pi commits `nfl.json` every morning, so the repo's history is a full record of what visitors saw. For each week the *first* published version is kept: it comes right after Monday night, before any of the next week's games, so it's a clean "after week N". Later versions also count Thursday and Sunday games. That's why the saved week-13 version is 2.2 points off the rebuild and stays marked backfill, while week 14 matches and is flagged live.
2. **Download only what changed.** `fetch.py` remembers each file's `updated_at` from nflverse and skips the rest. Raw files persist between runs in the Actions cache, so a normal game-day run downloads about 20 MB, and the 143 MB players file refreshes at most weekly.
3. **Rebuild only when something changed**: new data, a newly published week, or a change to the pipeline. Then validate, export and upload. Any failed check stops the run before upload, so the published files never go bad.

One more fix from this step: the "rebuild matches the live site" check now compares only when the live file is a clean end-of-week file *and* nflverse has caught up to the same games. Otherwise it waits for the next clean week instead of failing every Friday.

## Phase 3: gold summary tables

### 2026-12-15: Summaries as plain SQL files

The ratings needed Python because least squares is a matrix solve. Summaries don't, so they're plain SQL files in `pipeline/sql/`, and `tables.yml` points at them with `built_by: team_seasons.sql`. The build runs the query, checks that its columns match the YAML exactly (a column added to the SQL but not documented fails the build), and attaches the descriptions. Anyone reading the site can see the exact query behind a gold table.

- **`nfl.team_seasons`** (893 rows, 34 columns): one row per team per season. Record, points, end-of-season rating, offense and defense EPA per play (overall, pass and run), success rate, pass rate, turnovers, record against the spread, and how the season ended ("Lost divisional round", "Won Super Bowl"). The playoff columns stay empty until that season's playoffs start, so 2026 doesn't claim every team missed them.
- **`nfl.decisions`** (146,672 rows): every snap where a coach picked between clear options. Each 4th down (go, punt, field goal) and each try after a touchdown (kick, go for 2), with the situation (field position, distance, score, clock, win probability), the choice, whether it worked, and EPA/WPA. Pre-snap penalties and kneel-downs are left out because no choice was carried out. This is the table the go-for-two and 4th-down articles will query.

New checks: wins + losses + ties = games; league-wide points for = points against every season; exactly one Super Bowl winner per finished season; every try after a touchdown has a choice and a result.

### 2026-12-15: First looks

- **2025 decisions:** extra points 95.8% good, two-point tries 46.2%, field goals 86.3%, 4th-down go attempts converted 55.2%. Teams punted 2,042 times and went for it 931 times.
- **What tracks winning best?** Across 1999–2025, a season's win percentage correlates **0.91** with point differential, **0.89** with net EPA per play, **0.88** with the margin rating and **0.61** with turnover margin.
- **Super Bowl winners aren't usually the best regular-season team.** Of the last 8, only the 2025 Seahawks finished first in the rating; the 2023 Chiefs were 7th with a −7 turnover margin.

## Phase 5: queries in the browser

### 2026-12-16: Making browser queries fast

The site's Data Room runs DuckDB in the visitor's browser and reads the Parquet files straight from Hugging Face, fetching only the parts a query needs. The first version took about 9 seconds for "best QBs on 3rd and long since 2015", and 74 on one machine. The data wasn't the problem (a full 15 MB season downloads in under a second). The number of requests was: DuckDB in the browser makes them one at a time, at about 0.2 seconds each.

- **Skip the redirect.** Every Hugging Face file address redirects to a download server, doubling each request. The page now looks up the final addresses once per table, all in parallel, and DuckDB goes straight there. They expire after an hour, so the page looks them up again after that. 9.3 s → 4.9 s, and a repeat run 0.1 s.
- **Season folders.** Per-season files moved from `plays/2015.parquet` to `plays/season=2015/data.parquet`. With `hive_partitioning`, DuckDB reads the season from the folder name and skips files a `where season >= 2015` rules out without opening them. Before, it opened all 28 files to check.
