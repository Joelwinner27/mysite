"""Least-squares margin ratings (the model behind the site's Ratings page), and its full history.

Usage:
  python pipeline/ratings_margin_ls.py --check   # refit the live week and compare with src/data/ratings/nfl.json
  (build.py calls build() to create nfl.rating_systems, nfl.ratings and nfl.predictions for every season)

The model: for every game played so far this season,
    home margin = hfa * (not neutral) + rating[home] - rating[away] + miss
and the ratings and hfa are the values that minimize the sum of squared misses.
Ratings are centered on zero (an average team), and sigma, the typical miss,
is sqrt(SSE / (games - 33)): one degree of freedom per team plus home field.

Rebuilt history is honest: the ratings "after week W" use only games through
week W, and each game's prediction uses the ratings from before its week.
"""
import argparse
import glob
import json
import math
import os
import sys

import duckdb
import numpy as np

from common import DB_PATH, HERE, LIVE

SYSTEM = "margin_ls"
# No ratings until this week is complete. After weeks 1-2 the games don't pin the ratings down
# (teams that haven't played a common opponent can't be compared), so any answer is arbitrary.
FIRST_WEEK = 3
# The live ratings use ESPN's team codes; the database uses nflverse's.
ESPN_TO_NFLVERSE = {"LAR": "LA", "WSH": "WAS"}


def fit(games, teams):
    """games: list of (home, away, neutral, margin). Returns (ratings dict, hfa, sse, sigma)."""
    idx = {t: i for i, t in enumerate(teams)}
    X = np.zeros((len(games), len(teams) + 1))
    y = np.zeros(len(games))
    for r, (home, away, neutral, margin) in enumerate(games):
        X[r, idx[home]] = 1
        X[r, idx[away]] = -1
        X[r, -1] = 0 if neutral else 1
        y[r] = margin
    # Team columns always sum to zero, so the system is one short of full rank;
    # lstsq's minimum-norm answer is the one whose ratings average exactly zero.
    beta, _, rank, _ = np.linalg.lstsq(X, y, rcond=None)
    if rank < len(teams):  # full rank is teams + 1 minus the one "add a constant to everyone" direction
        raise ValueError(f"games don't determine the ratings (rank {rank} of {len(teams)})")
    resid = y - X @ beta
    sse = float(resid @ resid)
    dof = len(games) - (len(teams) + 1)
    sigma = math.sqrt(sse / dof) if dof > 0 else None
    return {t: float(beta[idx[t]]) for t in teams}, float(beta[-1]), sse, sigma


def season_games(con, season):
    """Completed regular-season and playoff games, in week order, as rows the fitter wants."""
    return con.execute("""
        select week, game_type, home_team, away_team, neutral_site, result, game_id
        from nfl.games
        where season = ? and home_score is not null
        order by week, game_date, game_id
    """, [season]).fetchall()


def check():
    live = json.load(open(os.path.join(HERE, "..", "src", "data", "ratings", "nfl.json"), encoding="utf-8"))
    con = duckdb.connect(DB_PATH, read_only=True)
    rows = [r for r in season_games(con, live["season"])
            if r[1] == "REG" and r[0] <= live["through"]["week"]]
    teams = sorted({r[2] for r in rows} | {r[3] for r in rows})
    ratings, hfa, sse, sigma = fit([(r[2], r[3], r[4], r[5]) for r in rows], teams)
    print(f"games  live {live['games']:>6}   refit {len(rows):>6}")
    print(f"hfa    live {live['hfa']:>6}   refit {hfa:6.2f}")
    print(f"sse    live {live['sse']:>6}   refit {sse:6.0f}")
    print(f"sigma  live {live['sigma']:>6}   refit {sigma:6.2f}")
    worst = 0.0
    for r in live["ratings"]:
        diff = abs(r["rating"] - ratings[ESPN_TO_NFLVERSE.get(r["abbr"], r["abbr"])])
        worst = max(worst, diff)
    print(f"ratings: largest difference across 32 teams = {worst:.3f} points")
    for r in live["ratings"][:5]:
        print(f"   {r['abbr']:4} live {r['rating']:+6.2f}   refit {ratings[ESPN_TO_NFLVERSE.get(r['abbr'], r['abbr'])]:+6.2f}")
    # Last week's predictions: fit through the week before, predict that week's games.
    wk = live["through"]["week"]
    prior = [r for r in rows if r[0] < wk]
    r0, h0, _, s0 = fit([(r[2], r[3], r[4], r[5]) for r in prior], teams)
    pred_worst = wp_worst = 0.0
    for g in live["last_week"]:
        home, away = ESPN_TO_NFLVERSE.get(g["home"], g["home"]), ESPN_TO_NFLVERSE.get(g["away"], g["away"])
        margin = (0 if g["neutral"] else h0) + r0[home] - r0[away]
        # the live file stores lines from the home side, negative = home favored
        pred_worst = max(pred_worst, abs(-margin - g["model"]))
        wp_worst = max(wp_worst, abs(phi(margin / s0) - g["home_wp"]))
    print(f"week {wk} predictions: largest line difference {pred_worst:.3f} pts, win chance {wp_worst:.4f}  ({len(live['last_week'])} games)")
    ok = worst < 0.06 and abs(hfa - live["hfa"]) < 0.06 and pred_worst < 0.06 and wp_worst < 0.0015
    return 0 if ok else 1


def phi(z):
    return 0.5 * (1 + math.erf(z / math.sqrt(2)))


SYSTEM_ROW = {
    "system": SYSTEM,
    "name": "Least-squares margin",
    "description": "One number per team: points better or worse than an average team on a neutral field. "
                   "Fit so that home field + home rating - away rating matches every final margin this season as closely as possible "
                   "(least squares). Each season starts from scratch.",
    "unit": "points",
    "live_since": "2026-12-14",
    "page": "/ratings/",
}


def build(con):
    """Create nfl.rating_systems, nfl.ratings and nfl.predictions for this system, every season since 1999."""
    ratings_rows, pred_rows = [], []
    seasons = [s for (s,) in con.execute("select distinct season from nfl.games where home_score is not null order by 1").fetchall()]
    for season in seasons:
        games = season_games(con, season)
        teams = sorted({g[2] for g in games} | {g[3] for g in games})
        weeks = sorted({g[0] for g in games})
        stage = {g[0]: ("REG" if g[1] == "REG" else "POST") for g in games}
        before = None  # (ratings, hfa, sigma) from the previous week
        for w in [w for w in weeks if w >= FIRST_WEEK]:
            this_week = [g for g in games if g[0] == w]
            if before:
                r0, h0, s0 = before
                for g in this_week:
                    week, gtype, home, away, neutral, result, game_id = g
                    m = (0 if neutral else h0) + r0[home] - r0[away]
                    pred_rows.append((game_id, round(m, 2), round(phi(m / s0), 4) if s0 else None))
            sofar = [g for g in games if g[0] <= w]
            r, h, _, s = fit([(g[2], g[3], g[4], g[5]) for g in sofar], teams)
            played = {t: sum(1 for g in sofar if t in (g[2], g[3])) for t in teams}
            order = sorted(teams, key=lambda t: -r[t])
            for rank, t in enumerate(order, 1):
                ratings_rows.append((SYSTEM, season, w, stage[w], t, round(r[t], 3), rank, played[t],
                                     round(h, 3), round(s, 3) if s else None, True))
            before = (r, h, s)

    con.execute("""create or replace table nfl.rating_systems
        (system varchar, name varchar, description varchar, unit varchar, live_since date, page varchar)""")
    con.execute("insert into nfl.rating_systems values (?, ?, ?, ?, ?, ?)", list(SYSTEM_ROW.values()))

    con.execute("""create or replace table nfl.ratings (system varchar, season integer, week integer, stage varchar,
        team varchar, rating double, rank integer, games integer, hfa double, sigma double, is_backfill boolean)""")
    con.executemany("insert into nfl.ratings values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)", ratings_rows)

    con.execute("create or replace temp table _preds (game_id varchar, predicted_margin double, home_win_prob double)")
    con.executemany("insert into _preds values (?, ?, ?)", pred_rows)
    con.execute(f"""
        create or replace table nfl.predictions as
        select '{SYSTEM}' as system, g.game_id, g.season, g.week, g.home_team, g.away_team, g.neutral_site,
               p.predicted_margin, p.home_win_prob, g.spread_line,
               g.result as actual_margin,
               round(g.result - p.predicted_margin, 2) as error,
               case when g.result = 0 or p.predicted_margin = 0 then null
                    else (g.result > 0) = (p.predicted_margin > 0) end as correct_pick,
               case when g.spread_line is null or g.result = g.spread_line or p.predicted_margin = g.spread_line then null
                    else (p.predicted_margin > g.spread_line) = (g.result > g.spread_line) end as beat_spread,
               true as is_backfill
        from _preds p join nfl.games g using (game_id)
        order by g.season, g.week, g.game_id
    """)
    mark_live(con)
    return len(ratings_rows), len(pred_rows)


ESPN_PLAYOFF_ROUND = {1: 1, 2: 2, 3: 3, 5: 4}  # ESPN postseason week -> playoff round (4 is the Pro Bowl)


def mark_live(con):
    """Flag the weeks the site actually published as is_backfill = false.

    live_snapshots.py recovers every nfl.json the site published from git (LIVE/nfl/<season>-<stype>-<week>.json).
    A week is flagged only if the published numbers match the rebuild, so a flagged row always
    shows exactly what visitors saw.
    """
    snapshots = sorted(glob.glob(os.path.join(LIVE, "nfl", "*.json")))
    flagged = 0
    for path in snapshots:
        d = json.load(open(path, encoding="utf-8"))
        season, stype, wk = d["season"], d["through"]["stype"], d["through"]["week"]
        reg_max = con.execute("select max(week) from nfl.games where season = ? and game_type = 'REG'", [season]).fetchone()[0]
        week = wk if stype == 2 else (reg_max or 0) + ESPN_PLAYOFF_ROUND.get(wk, 99)
        ours = dict(con.execute("select team, rating from nfl.ratings where system = ? and season = ? and week = ?",
                                [SYSTEM, season, week]).fetchall())
        if not ours:
            continue  # the database hasn't caught up to this week yet
        code = lambda t: ESPN_TO_NFLVERSE.get(t, t)
        worst = max(abs(r["rating"] - ours.get(code(r["abbr"]), 999)) for r in d["ratings"])
        if worst > 0.06:
            print(f"  live snapshot {os.path.basename(path)} doesn't match the rebuild (off by {worst:.2f}): left as backfill")
            continue
        con.execute("update nfl.ratings set is_backfill = false where system = ? and season = ? and week = ?",
                    [SYSTEM, season, week])
        # the published "upcoming" games were predicted from these ratings: flag the ones that match
        for u in d["upcoming"]:
            n = con.execute("""update nfl.predictions set is_backfill = false
                               where system = ? and season = ? and week = ? and home_team = ? and away_team = ?
                                 and abs(predicted_margin + ?) < 0.06""",
                            [SYSTEM, season, week + 1, code(u["home"]), code(u["away"]), u["model"]]).fetchone()
        flagged += 1
    if snapshots:
        print(f"  live snapshots: {flagged} of {len(snapshots)} published weeks match the rebuild and are flagged live")


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--check", action="store_true")
    a = ap.parse_args()
    sys.exit(check() if a.check else ap.print_help())
