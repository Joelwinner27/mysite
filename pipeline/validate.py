"""Check the built tables before anything gets published.

Usage:  python pipeline/validate.py

Each check is a query that returns the number of problem rows. ERROR checks
must return 0 or the script exits non-zero (and publishing should stop).
WARN checks are allowed a small tolerance and are just reported.
"""
import json
import os
import sys

import duckdb

from common import DB_PATH, HERE, connect, load_spec, tables

# Expected completed games per season: 31 teams through 2001, 32 since 2002,
# a 17-game schedule from 2021, and 11 playoff games through 2019 (13 since).
# 2022 had 271: Bills at Bengals (Jan 2, 2023) was canceled after Damar Hamlin's cardiac arrest.
EXPECTED_GAMES = """
    select season,
      case when season <= 2001 then 248 when season <= 2020 then 256
           when season = 2022 then 271 else 272 end as reg,
      case when season <= 2019 then 11 else 13 end as post
    from range(1999, (select max(season) from nfl.games) + 1) t(season)
"""

CHECKS = [
    ("ERROR", "raw -> clean: plays only drops marker rows (no play type)", """
        select (select count(*) from nfl_raw.play_by_play where nullif(play_type, '') is not null)
             - (select count(*) from nfl.plays)""", 0),
    # (severity, name, sql returning a count of bad rows, tolerance)
    ("ERROR", "injuries, rosters_weekly, snap_counts: every team code is a current code in teams", """
        select count(*) from (
          select team from nfl.injuries union all select team from nfl.rosters_weekly
          union all select team from nfl.snap_counts union all select opponent from nfl.snap_counts)
        where team not in (select franchise from nfl.teams)""", 0),
    ("ERROR", "games: every completed season has the right number of games", f"""
        with e as ({EXPECTED_GAMES}),
        a as (select season,
                count(*) filter (where game_type = 'REG' and home_score is not null) reg,
                count(*) filter (where game_type <> 'REG' and home_score is not null) post
              from nfl.games group by 1)
        select count(*) from e join a using (season)
        where e.season < (select max(season) from nfl.games)
          and (a.reg <> e.reg or a.post <> e.post)""", 0),
    ("ERROR", "games: result = home_score - away_score", """
        select count(*) from nfl.games where result <> home_score - away_score""", 0),
    ("ERROR", "games: final scores match the raw play-by-play", """
        with pbp as (select game_id, max(total_home_score) h, max(total_away_score) a
                     from nfl_raw.play_by_play group by 1)
        select count(*) from nfl.games g join pbp using (game_id)
        where g.home_score <> pbp.h or g.away_score <> pbp.a""", 0),
    ("ERROR", "plays: every game_id exists in games", """
        select count(*) from nfl.plays where game_id not in (select game_id from nfl.games)""", 0),
    ("ERROR", "plays_tv: has every play since 2020", """
        select (select count(*) from nfl.plays where season >= 2020) - (select count(*) from nfl.plays_tv)""", 0),
    ("ERROR", "team_games: every game_id exists in games", """
        select count(*) from nfl.team_games where game_id not in (select game_id from nfl.games)""", 0),
    ("ERROR", "player_games: every game_id exists in games", """
        select count(*) from nfl.player_games where game_id not in (select game_id from nfl.games)""", 0),
    ("ERROR", "team codes: every team code exists in teams", """
        select count(*) from (
          select home_team t from nfl.games union select away_team from nfl.games
          union select posteam from nfl.plays union select defteam from nfl.plays
          union select team from nfl.team_games union select opponent from nfl.team_games
          union select team from nfl.player_games
        ) where t is not null and t not in (select team from nfl.teams)""", 0),
    # games keeps the code a team had that season (SD, OAK, STL); plays, team_games and player_games
    # use today's (LAC, LV, LA). home_franchise / away_franchise bridge the two, so they must agree.
    ("ERROR", "games: home_franchise / away_franchise match the play-by-play's team codes", """
        select count(distinct g.game_id) from nfl.games g join nfl.plays p using (game_id)
        where p.home_team is distinct from g.home_franchise or p.away_team is distinct from g.away_franchise""", 0),
    ("ERROR", "team_games: team is one of the game's two franchises", """
        select count(*) from nfl.team_games tg join nfl.games g using (game_id)
        where tg.team not in (g.home_franchise, g.away_franchise)""", 0),
    ("ERROR", "team_seasons: every team-season with plays has EPA (play stats joined by franchise)", """
        select count(*) from nfl.team_seasons
        where off_epa_per_play is null
          and season in (select distinct season from nfl.plays where season_type = 'REG')""", 0),
    # nflverse has no play-by-play for these three games; anything beyond them is a new gap.
    ("ERROR", "plays: every completed game has plays (except 3 known source gaps)", """
        select count(*) from nfl.games
        where home_score is not null and game_id not in (select distinct game_id from nfl.plays)
          and game_id not in ('1999_01_BAL_STL', '2000_03_SD_KC', '2000_06_BUF_MIA')""", 0),
    ("WARN", "plays: games with an unusual number of plays (<110 or >250)", """
        select count(*) from (select game_id, count(*) n from nfl.plays group by 1) where n < 110 or n > 250""", 5),
    ("ERROR", "ratings: every week's ratings average zero (an average team is 0)", """
        select count(*) from (select system, season, week, avg(rating) a from nfl.ratings group by all)
        where abs(a) > 0.01""", 0),
    ("ERROR", "ratings: every team code exists in teams", """
        select count(*) from nfl.ratings where team not in (select team from nfl.teams)""", 0),
    ("ERROR", "predictions: one per completed game from week 4 on, per system", """
        select (select count(*) from nfl.games g
                where home_score is not null and week > 3) * (select count(*) from nfl.rating_systems)
             - (select count(*) from nfl.predictions)""", 0),
    ("ERROR", "team_seasons: wins + losses + ties = games", """
        select count(*) from nfl.team_seasons where wins + losses + ties <> games""", 0),
    ("ERROR", "team_seasons: points for and against balance across the league each season", """
        select count(*) from (select season, sum(points_for) - sum(points_against) d
                              from nfl.team_seasons group by season) where d <> 0""", 0),
    ("ERROR", "team_seasons: exactly one Super Bowl winner per finished season", """
        select count(*) from (select season, count(*) filter (where playoff_result = 'Won Super Bowl') n
                              from nfl.team_seasons
                              where season in (select season from nfl.games where game_type = 'SB' and home_score is not null)
                              group by season) where n <> 1""", 0),
    ("ERROR", "decisions: every try after a touchdown has a choice and a result", """
        select count(*) from nfl.decisions
        where situation = 'after_touchdown' and (choice not in ('kick', 'go_for_2') or succeeded is null)""", 0),
    ("WARN", "decisions: 4th-down plays with no result (not punts)", """
        select count(*) from nfl.decisions
        where situation = 'fourth_down' and choice <> 'punt' and succeeded is null""", 20),
    ("WARN", "plays: pass and run plays missing EPA", """
        select count(*) from nfl.plays where play_type in ('pass', 'run') and epa is null""", 500),
    ("WARN", "plays: player IDs missing from players", """
        select count(distinct id) from (
          select passer_id id from nfl.plays union select rusher_id from nfl.plays
          union select receiver_id from nfl.plays union select kicker_id from nfl.plays
        ) where id is not null and id not in (select player_id from nfl.players)""", 10),
    ("WARN", "player_games: player IDs missing from players", """
        select count(distinct player_id) from nfl.player_games
        where player_id not in (select player_id from nfl.players)""", 10),
]


def key_checks(spec):
    # Clean and derived tables promise a key; raw tables are kept exactly as published.
    for schema, name, t in [*tables(spec, "clean"), *tables(spec, "derived")]:
        k = ", ".join(t["key"])
        nulls = " or ".join(f"{c} is null" for c in t["key"])
        yield ("ERROR", f"{schema}.{name}: key ({k}) is unique and never empty",
               f"select (count(*) - count(distinct ({k}))) + count(*) filter (where {nulls}) from {schema}.{name}", 0)


def live_ratings_match(con):
    """The rebuilt margin_ls ratings must equal what the site published for the same week."""
    path = os.path.join(HERE, "..", "src", "data", "ratings", "nfl.json")
    if not os.path.exists(path):
        print("[skip] ratings: no live nfl.json to compare against")
        return 0
    live = json.load(open(path, encoding="utf-8"))
    if live["through"]["stype"] != 2:  # the live file only says "week N" for the regular season
        print("[skip] ratings: live file is in the playoffs; compare by hand")
        return 0
    # The live file fits every finished game. It's a clean "after week N" only when no later
    # game is final yet; and nflverse may not have the newest game yet. Compare only when the
    # games line up exactly.
    ours_games = con.execute("""select count(*) from nfl.games where season = ? and game_type = 'REG'
                                and home_score is not null and week <= ?""",
                             [live["season"], live["through"]["week"]]).fetchone()[0]
    if ours_games != live["games"]:
        print(f"[skip] ratings: live file has {live['games']} games, the database {ours_games} through week "
              f"{live['through']['week']} (mid-week file or nflverse not caught up); compared on the next clean week")
        return 0
    ours = dict(con.execute("select team, rating from nfl.ratings where system = 'margin_ls' and season = ? and week = ?",
                            [live["season"], live["through"]["week"]]).fetchall())
    codes = {"LAR": "LA", "WSH": "WAS"}
    worst = max(abs(r["rating"] - ours.get(codes.get(r["abbr"], r["abbr"]), 99)) for r in live["ratings"])
    ok = worst < 0.06
    print(f"[{'ok  ' if ok else 'FAIL'}] ratings: {live['season']} week {live['through']['week']} matches the live site"
          + ("" if ok else f"  -> off by {worst:.2f}"))
    return 0 if ok else 1


def main():
    con = connect(read_only=True)
    failed = 0
    for severity, name, sql, tolerance in [*key_checks(load_spec()), *CHECKS]:
        bad = con.execute(sql).fetchone()[0]
        ok = bad <= tolerance
        mark = "ok  " if bad == 0 else ("warn" if ok else ("FAIL" if severity == "ERROR" else "WARN"))
        print(f"[{mark}] {name}" + (f"  -> {bad:,}" if bad else ""))
        failed += (not ok) and severity == "ERROR"
    failed += live_ratings_match(con)
    print("\nall checks passed" if not failed else f"\n{failed} check(s) failed")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
