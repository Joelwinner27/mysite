-- Sample queries across tables. Run with: python pipeline/try_queries.py
-- Each one is separated by a line with three dashes.

-- Best QBs on 3rd and long since 2015 (EPA per dropback, min 150 dropbacks)
select pl.name, count(*) as dropbacks, round(avg(p.epa), 3) as epa_per_dropback,
       round(100 * avg(p.first_down::int), 1) as first_down_pct
from nfl.plays p
join nfl.players pl on pl.player_id = p.passer_id
where p.is_pass and p.down = 3 and p.ydstogo >= 7 and p.season >= 2015
group by pl.name
having count(*) >= 150
order by epa_per_dropback desc
limit 10
---
-- Has home-field advantage shrunk? Average home margin by season (neutral sites excluded)
select season, count(*) as games, round(avg(result), 2) as avg_home_margin,
       round(100 * avg((result > 0)::int), 1) as home_win_pct
from nfl.games
where home_score is not null and not neutral_site and game_type = 'REG'
group by season
order by season
---
-- 4th-down aggression: how often teams go for it on 4th and 1-2 between the 40s
select season, count(*) as situations,
       round(100 * avg((play_type in ('pass', 'run'))::int), 1) as go_for_it_pct
from nfl.plays
where down = 4 and ydstogo <= 2 and yardline_100 between 40 and 60 and play_type <> 'no_play'
group by season
order by season
---
-- 2026 so far: offense vs defense EPA per play, with team names and divisions
with off as (select posteam as team, avg(epa) as off_epa from nfl.plays
             where season = 2026 and (is_pass or is_rush) group by 1),
     def as (select defteam as team, avg(epa) as def_epa from nfl.plays
             where season = 2026 and (is_pass or is_rush) group by 1)
select t.name, t.division, round(off_epa, 3) as off_epa, round(def_epa, 3) as def_epa,
       round(off_epa - def_epa, 3) as net
from off join def using (team) join nfl.teams t using (team)
order by net desc
limit 10
---
-- Does wind kill scoring? Actual total vs the betting total, by wind speed (outdoor games)
select case when wind < 10 then '0-9 mph' when wind < 15 then '10-14 mph'
            when wind < 20 then '15-19 mph' else '20+ mph' end as wind,
       count(*) as games, round(avg(total), 1) as avg_points,
       round(avg(total - total_line), 2) as points_vs_total_line
from nfl.games
where wind is not null and total_line is not null and home_score is not null
group by 1
order by 1
---
-- Best rookie seasons by a QB since 2010 (passing EPA), joining box scores to player bios
select pl.name, g.season, pl.draft_round, pl.draft_pick, count(*) as games,
       sum(g.passing_yards) as yards, sum(g.passing_tds) as tds, round(sum(g.passing_epa), 1) as total_epa
from nfl.player_games g
join nfl.players pl using (player_id)
where g.position = 'QB' and g.season = pl.rookie_season and g.season >= 2010 and g.season_type = 'REG'
group by all
having sum(g.attempts) >= 200
order by total_epa desc
limit 10
---
-- Reaching into the raw layer for a column the clean tables don't keep: longest drives of 2025 by time of possession
-- Raw gotchas: marker rows have no posteam, and the time is TEXT ('9:54' sorts after '10:30'), so convert it to seconds.
with drives as (
  select game_id, posteam, fixed_drive, any_value(drive_time_of_possession) as top,
         any_value(drive_play_count) as plays, any_value(fixed_drive_result) as result
  from nfl_raw.play_by_play
  where season = 2025 and posteam is not null and drive_time_of_possession is not null
  group by game_id, posteam, fixed_drive
)
select game_id, posteam, top as time_of_possession, plays, result
from drives
order by cast(split_part(top, ':', 1) as int) * 60 + cast(split_part(top, ':', 2) as int) desc
limit 5
---
-- How good is the margin_ls rating model? Pick accuracy and average miss vs Vegas, by season (weeks 4+)
select season, count(*) as games,
       round(100 * avg(correct_pick::int), 1) as picked_winner_pct,
       round(100 * avg(beat_spread::int), 1) as beat_spread_pct,
       round(avg(abs(error)), 2) as model_avg_miss,
       round(avg(abs(actual_margin - spread_line)), 2) as vegas_avg_miss
from nfl.predictions
where system = 'margin_ls' and week >= 4
group by season
order by season
---
-- When does the model become useful? Average miss by week of the season, all seasons
select week, count(*) as games,
       round(avg(abs(error)), 2) as model_avg_miss,
       round(avg(abs(actual_margin - spread_line)), 2) as vegas_avg_miss
from nfl.predictions
where system = 'margin_ls' and week <= 18
group by week
order by week
---
-- Best regular-season teams since 1999, by final regular-season rating
with last_reg as (select season, max(week) as week from nfl.ratings where stage = 'REG' group by season)
select r.season, t.name, round(r.rating, 1) as rating, r.games
from nfl.ratings r join last_reg using (season, week) join nfl.teams t using (team)
where r.system = 'margin_ls'
order by r.rating desc
limit 10
---
-- Gold: how Super Bowl winners ranked in the regular season
select season, team, wins || '-' || losses as record, rating_rank, net_epa_per_play, turnover_margin
from nfl.team_seasons
where playoff_result = 'Won Super Bowl'
order by season desc
---
-- Gold: 4th-down choices by season, 4th and 1-2 between the 40s
select season,
       round(100 * avg((choice = 'go')::int), 1) as go_pct,
       round(100 * avg(succeeded::int) filter (where choice = 'go'), 1) as converted_pct
from nfl.decisions
where situation = 'fourth_down' and ydstogo <= 2 and yardline_100 between 40 and 60
group by season
order by season
