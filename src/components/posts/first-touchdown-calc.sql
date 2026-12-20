
-- First and anytime touchdown chances for the next week of games, from Vegas lines
-- and season-to-date touchdown shares.
WITH
-- The season and the next week that has lines posted
next_week AS (
  SELECT
    season,
    min(week) AS week
  FROM nfl.games
  WHERE game_type = 'REG'
    AND home_score IS NULL
    AND spread_line IS NOT NULL
  GROUP BY season
  ORDER BY season DESC
  LIMIT 1
),
-- 1. Each team's expected points: split the total by the spread (spread_line > 0 = home favored)
slate AS (
  SELECT
    g.game_id,
    g.game_date,
    g.home_team,
    g.away_team,
    g.spread_line,
    g.total_line,
    (g.total_line + g.spread_line) / 2 AS home_pts,
    (g.total_line - g.spread_line) / 2 AS away_pts
  FROM nfl.games g
  JOIN next_week n USING (season, week)
),
-- 2. This season's league rates: touchdowns per point, and the share scored by offenses
rates AS (
  SELECT
    sum(p.touchdown) / (
      SELECT sum(home_score + away_score)
      FROM nfl.games
      WHERE season = (SELECT season FROM next_week)
        AND home_score IS NOT NULL
        AND game_type = 'REG'
    ) AS tds_per_point,
    avg((p.td_team = p.posteam AND p.play_type IN ('pass', 'run'))::int) AS offense_share
  FROM nfl.plays p
  WHERE p.season = (SELECT season FROM next_week)
    AND p.touchdown = 1
    AND p.td_team IS NOT NULL
    AND p.season_type = 'REG'
),
-- 3. Season-to-date share of each team's offensive touchdowns (rushing + receiving)
current_team AS (
  SELECT
    player_id,
    arg_max(team, week) AS team
  FROM nfl.player_games
  WHERE season = (SELECT season FROM next_week)
    AND season_type = 'REG'
  GROUP BY player_id
),
player_tds AS (
  SELECT
    pg.player_id,
    any_value(pg.player) AS player,
    any_value(pg.position) AS position,
    pg.team,
    sum(coalesce(pg.rushing_tds, 0) + coalesce(pg.receiving_tds, 0)) AS tds
  FROM nfl.player_games pg
  JOIN current_team ct
    ON ct.player_id = pg.player_id
   AND ct.team = pg.team
  WHERE pg.season = (SELECT season FROM next_week)
    AND pg.season_type = 'REG'
  GROUP BY pg.player_id, pg.team
),
shares AS (
  SELECT
    *,
    tds / sum(tds) OVER (PARTITION BY team) AS td_share
  FROM player_tds
  WHERE tds > 0
),
-- 4. Expected touchdowns (the number of "cards") for each team and player
teams AS (
  SELECT game_id, home_team AS team, away_team AS opponent, home_pts AS pts FROM slate
  UNION ALL
  SELECT game_id, away_team, home_team, away_pts FROM slate
),
cards AS (
  SELECT
    t.game_id,
    t.team,
    t.pts,
    s.player,
    s.position,
    s.tds AS season_tds,
    s.td_share,
    t.pts * r.tds_per_point * r.offense_share * s.td_share AS exp_tds
  FROM teams t
  JOIN shares s USING (team), rates r
  UNION ALL
  SELECT
    t.game_id,
    t.team,
    t.pts,
    'Defense or special teams',
    'D/ST',
    NULL,
    NULL,
    t.pts * r.tds_per_point * (1 - r.offense_share)
  FROM teams t, rates r
),
game_total AS (
  SELECT
    game_id,
    sum(exp_tds) AS game_exp_tds
  FROM cards
  GROUP BY game_id
)
SELECT
  (SELECT week FROM next_week) AS week,
  s.game_date,
  s.away_team || ' @ ' || s.home_team AS game,
  s.spread_line,
  s.total_line,
  c.team,
  c.pts AS team_pts,
  c.player,
  c.position,
  c.season_tds,
  round(100 * c.td_share, 1) AS td_share_pct,
  round(c.exp_tds, 3) AS exp_tds,
  -- first TD: his share of all the cards, times the chance there's a touchdown at all
  round(100 * c.exp_tds / gt.game_exp_tds * (1 - exp(-gt.game_exp_tds)), 1) AS first_td_pct,
  -- anytime: at least one of his cards in the game's draws
  round(100 * (1 - exp(-c.exp_tds)), 1) AS anytime_pct
FROM cards c
JOIN game_total gt USING (game_id)
JOIN slate s USING (game_id)
ORDER BY s.game_date, s.game_id, first_td_pct DESC
