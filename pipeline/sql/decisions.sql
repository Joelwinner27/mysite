-- nfl.decisions: every coaching decision point with a clear set of choices.
--   fourth_down:     go for it (pass or run, including fakes), punt, or kick a field goal
--   after_touchdown: kick the extra point, or go for 2
-- One row per snap, with the situation before it, the choice, and how it turned out.
-- Pre-snap penalties (no_play) and kneel-downs are left out: no choice was carried out.

select
    game_id,
    play_id,
    season,
    week,
    season_type,
    posteam,
    defteam,
    case when down = 4 then 'fourth_down' else 'after_touchdown' end as situation,
    case
        when two_point_attempt then 'go_for_2'
        when extra_point_attempt then 'kick'
        when play_type in ('pass', 'run') then 'go'
        else play_type                                  -- punt or field_goal
    end as choice,
    qtr,
    game_seconds_remaining,
    yardline_100,
    ydstogo,
    score_differential,
    wp,
    case
        when two_point_attempt then two_point_result = 'success'
        when extra_point_attempt then extra_point_result = 'good'
        when play_type = 'field_goal' then field_goal_result = 'made'
        when play_type in ('pass', 'run') then coalesce(first_down, false) or coalesce(td_team = posteam, false)
    end as succeeded,                                   -- empty for punts
    epa,
    wpa,
    description
from nfl.plays
where (down = 4 and play_type in ('pass', 'run', 'punt', 'field_goal'))
   or two_point_attempt
   or extra_point_attempt
order by season, game_id, play_id
