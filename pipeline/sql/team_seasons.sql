-- nfl.team_seasons: one row per team per season.
-- Regular-season record, scoring, efficiency (EPA), turnovers and record against the spread,
-- the team's end-of-regular-season rating, and how far it went in the playoffs.
-- `team` is the code as it was that season (from games, like ratings: SD, OAK, STL);
-- plays use today's codes, so the play-based parts join on the franchise instead.

with team_game as (
    -- each completed game twice, once from each team's side
    select season, game_id, game_type, home_team as team, away_team as opp,
           home_score as pf, away_score as pa, spread_line as line
    from nfl.games where home_score is not null
    union all
    select season, game_id, game_type, away_team, home_team,
           away_score, home_score, -spread_line
    from nfl.games where home_score is not null
),
record as (
    select season, team,
           count(*) as games,
           count(*) filter (where pf > pa) as wins,
           count(*) filter (where pf < pa) as losses,
           count(*) filter (where pf = pa) as ties,
           sum(pf)::int as points_for,
           sum(pa)::int as points_against,
           -- spread from this team's side: positive = this team favored by that many
           count(*) filter (where line is not null and pf - pa > line) as ats_wins,
           count(*) filter (where line is not null and pf - pa < line) as ats_losses,
           count(*) filter (where line is not null and pf - pa = line) as ats_pushes
    from team_game where game_type = 'REG'
    group by all
),
playoffs as (
    select season, team,
           count(*) as playoff_games,
           count(*) filter (where pf > pa) as playoff_wins,
           -- the round of the team's last playoff game, and whether it won it
           arg_max(game_type, game_id) as last_round,
           arg_max(pf > pa, game_id) as won_last
    from team_game where game_type <> 'REG'
    group by all
),
seasons_with_playoffs as (
    select distinct season from nfl.games where game_type <> 'REG' and home_score is not null
),
plays as (
    select * from nfl.plays
    where season_type = 'REG' and (is_pass or is_rush) and epa is not null
),
offense as (
    select season, posteam as team,
           count(*) as off_plays,
           avg(epa) as off_epa_per_play,
           avg(epa) filter (where is_pass) as off_pass_epa,
           avg(epa) filter (where is_rush) as off_rush_epa,
           avg(success::int) as off_success_rate,
           avg(is_pass::int) as pass_rate
    from plays group by all
),
defense as (
    select season, defteam as team,
           avg(epa) as def_epa_per_play,
           avg(epa) filter (where is_pass) as def_pass_epa,
           avg(epa) filter (where is_rush) as def_rush_epa,
           avg(success::int) as def_success_rate
    from plays group by all
),
turnovers as (
    -- interceptions and lost fumbles, credited to the team that had the ball
    select season, team,
           sum(gave)::int as giveaways,
           sum(took)::int as takeaways
    from (
        select season, posteam as team, interception::int + fumble_lost::int as gave, 0 as took
        from nfl.plays where season_type = 'REG' and (interception or fumble_lost)
        union all
        select season, defteam, 0, interception::int + fumble_lost::int
        from nfl.plays where season_type = 'REG' and (interception or fumble_lost)
    )
    group by all
),
final_rating as (
    -- margin_ls rating after the last regular-season week played so far
    select r.season, r.team, r.rating, r.rank
    from nfl.ratings r
    join (select season, max(week) as week from nfl.ratings
          where system = 'margin_ls' and stage = 'REG' group by season) last using (season, week)
    where r.system = 'margin_ls'
)
select
    r.season,
    r.team,
    t.franchise,
    t.conference,
    t.division,
    r.games,
    r.wins,
    r.losses,
    r.ties,
    round((r.wins + 0.5 * r.ties) / r.games, 3) as win_pct,
    r.points_for,
    r.points_against,
    r.points_for - r.points_against as point_diff,
    round(fr.rating, 2) as rating,
    fr.rank as rating_rank,
    round(o.off_epa_per_play, 3) as off_epa_per_play,
    round(d.def_epa_per_play, 3) as def_epa_per_play,
    round(o.off_epa_per_play - d.def_epa_per_play, 3) as net_epa_per_play,
    round(o.off_pass_epa, 3) as off_pass_epa,
    round(o.off_rush_epa, 3) as off_rush_epa,
    round(d.def_pass_epa, 3) as def_pass_epa,
    round(d.def_rush_epa, 3) as def_rush_epa,
    round(o.off_success_rate, 3) as off_success_rate,
    round(d.def_success_rate, 3) as def_success_rate,
    round(o.pass_rate, 3) as pass_rate,
    coalesce(tv.giveaways, 0) as giveaways,
    coalesce(tv.takeaways, 0) as takeaways,
    coalesce(tv.takeaways, 0) - coalesce(tv.giveaways, 0) as turnover_margin,
    r.ats_wins,
    r.ats_losses,
    r.ats_pushes,
    case when sp.season is null then null else p.team is not null end as made_playoffs,
    coalesce(p.playoff_wins, case when sp.season is not null then 0 end) as playoff_wins,
    case
        when sp.season is null or p.team is null then null
        when p.last_round = 'SB' and p.won_last then 'Won Super Bowl'
        when p.won_last then 'Still alive'
        else 'Lost ' || case p.last_round when 'WC' then 'wild card' when 'DIV' then 'divisional round'
                                          when 'CON' then 'conference championship' when 'SB' then 'Super Bowl' end
    end as playoff_result
from record r
join nfl.teams t using (team)
left join final_rating fr using (season, team)
left join offense o on o.season = r.season and o.team = t.franchise
left join defense d on d.season = r.season and d.team = t.franchise
left join turnovers tv on tv.season = r.season and tv.team = t.franchise
left join playoffs p using (season, team)
left join seasons_with_playoffs sp using (season)
order by r.season, r.team
