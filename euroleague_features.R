library(euroleaguer)
library(dplyr)
library(tidyverse)
library(lubridate)

euroleague_history = euroleaguer::getCompetitionHistory("E")

euroleague_teams_25_26 = euroleaguer:: getCompetitionTeams("E2025")

euroleague_phases_25_26 = euroleaguer:: getCompetitionPhases("E2025")

euroleague_rounds_25_26 = euroleaguer:: getCompetitionRounds("E2025")

euroleague_round_one_25_26 = euroleaguer:: getCompetitionGames("E2025", 1, phase_type = "RS")


## Trial Game - Panathinaikos v. Bayern Round 1

bayern_pan_25_26 = euroleague_round_one_25_26 |> 
  filter(GameCode == 6) |> 
  select(SeasonCode, Round, PhaseType, Identifier, GameCode, HomeCode, HomeName, HomeScore, HomeQuartersQ1, HomeQuartersQ2, HomeQuartersQ3, 
         HomeQuartersQ4, HomeQuartersOt1, HomeQuartersOt2, HomeQuartersOt3, HomeQuartersOt4, HomeQuartersOt5, AwayCode, AwayName, AwayScore,
         AwayQuartersQ1, AwayQuartersQ2, AwayQuartersQ3, AwayQuartersQ4, AwayQuartersOt1, AwayQuartersOt2, AwayQuartersOt3, AwayQuartersOt4,
         AwayQuartersOt5)

bayern_pan_pbp_list = euroleaguer:: getGamePlayByPlay("E2025", 6)

bayern_pan_pbp = bayern_pan_pbp_list$PlayByPlay

bayern_pan_plays = bayern_pan_pbp |> 
  mutate(Identifier = paste(SeasonCode, GameCode, sep = "_"),
         game_id_play = paste(Identifier, NumberOfPlay, sep = "_")) |> 
  select(Identifier, game_id_play, TeamCode, Player_ID, PlayType, PlayerName, Minute, Markertime, PlayInfo)


bayern_pan_spatial_play = euroleaguer:: getGamePoints("E2025", 6)

bayern_pan_shot_locations = bayern_pan_spatial_play |> 
  mutate(Identifier = paste(SeasonCode, GameCode, sep = "_"),
         game_id_play = paste(Identifier, NumberOfPlay, sep = "_")
         ) |> 
  select(Identifier, game_id_play, Player_ID, Player, Action_ID, Action, Points, CoordX, CoordY, Zone, Fastbreak, SecondChance, PointsOffTurnover,
         Minute, Console, PointsA, PointsB) |> 
  rename("Markertime" = Console,
         "PlayerName" = Player
         )


bayern_pan_spatial_plays = left_join(bayern_pan_plays, bayern_pan_shot_locations, by = c("Identifier", "game_id_play", "Player_ID", "PlayerName", 
                                                                                         "Minute", "Markertime")) |> 
  select(Identifier, game_id_play, TeamCode, Player_ID, PlayType, PlayerName, Minute, Markertime, Action, Points, CoordX, CoordY, Zone, Fastbreak, 
         SecondChance, PointsOffTurnover, PointsA, PointsB) |> 
  rename("pan_pts" = PointsA,
         "mun_pts" = PointsB) |> 
  mutate(
    pan_pts = replace(pan_pts, 1, 0),
    mun_pts = replace(mun_pts, 1, 0)
  ) |> 
  fill(pan_pts, mun_pts, .direction = "down")


redundant_plays = c("TOUT", "TOUT_TV", "OUT", "IN", "CCH")

bayern_pan_spatial_plays_copy = bayern_pan_spatial_plays |> 
  filter(!PlayType %in% redundant_plays)



bayern_pan_spatial_plays = bayern_pan_spatial_plays_copy |> 
  mutate(
    pan_2_fga = cumsum((PlayType == "2PA" | PlayType == "2PM") & TeamCode == "PAN"),
    pan_2_fgm = cumsum((PlayType == "2PM") & TeamCode == "PAN"),
    mun_2_fga = cumsum((PlayType == "2PA" | PlayType == "2PM") & TeamCode == "MUN"),
    mun_2_fgm = cumsum((PlayType == "2PM") & TeamCode == "MUN"),
    pan_3_fga = cumsum((PlayType == "3PA" | PlayType == "3PM") & TeamCode == "PAN"),
    pan_3_fgm = cumsum((PlayType == "3PM") & TeamCode == "PAN"),
    mun_3_fga = cumsum((PlayType == "3PA" | PlayType == "3PM") & TeamCode == "MUN"),
    mun_3_fgm = cumsum((PlayType == "3PM") & TeamCode == "MUN"),
    pan_fg_attempts = pan_2_fga + pan_3_fga,
    mun_fg_attempts = mun_2_fga + mun_3_fga, 
    pan_fg_made = pan_2_fgm + pan_3_fgm,
    mun_fg_made = mun_2_fgm + mun_3_fgm,
    pan_fg_pct = (pan_fg_made/pan_fg_attempts) * 100,
    mun_fg_pct = (mun_fg_made/mun_fg_attempts) * 100,
    pan_3fg_pct = (pan_3_fgm/pan_3_fga) * 100,
    mun_3fg_pct = (mun_3_fgm/mun_3_fga) * 100,
    pan_fta = cumsum((PlayType == "FTM" | PlayType == "FTA") & TeamCode == "PAN"),
    mun_fta = cumsum((PlayType == "FTM" | PlayType == "FTA") & TeamCode == "MUN"),
    pan_ftm = cumsum((PlayType == "FTM") & TeamCode == "PAN"),
    mun_ftm = cumsum((PlayType == "FTM") & TeamCode == "MUN"),
    pan_ft_pct = (pan_ftm/pan_fta) * 100,
    mun_ft_pct = (mun_ftm/mun_fta) * 100,
    pan_efg_pct = ((pan_fg_made + (0.5 * pan_3_fgm))/pan_fg_attempts) * 100,
    mun_efg_pct = ((mun_fg_made + (0.5 * mun_3_fgm))/mun_fg_attempts) * 100,
    pan_true_shooting_pct = (pan_pts/(2 * pan_fg_attempts + .44 * pan_fta)) * 100,
    mun_true_shooting_pct = (mun_pts/(2 * mun_fg_attempts + .44 * mun_fta)) * 100
  )

ARC_RADIUS = 675
X_CORNER = 660
Y_CORNER = sqrt((ARC_RADIUS^2) - (X_CORNER^2))

new_zones = function(x, y){
  r = sqrt(x^2 + y^2)
  phi = atan2(x, y) * 180/pi
  three = ifelse(y > Y_CORNER, r > ARC_RADIUS, abs(x) > X_CORNER)

  case_when(
    is.na(x) | is.na(y) ~ NA_character_,
    x == -1 & y == -1 ~ NA_character_,
    !three & r < 125 ~ "A",
    !three & r < 250 & phi < -30 ~ "B",
    !three & r < 250 & phi <= 30 ~ "C",
    !three & r < 250 ~ "D",
    !three & phi < -70 ~ "E",
    !three & phi < -30 ~ "F",
    !three & phi <= 30 ~ "G",
    !three & phi <= 70 ~ "H",
    !three ~ "I",
    y <= Y_CORNER & x < 0 ~ "J",
    y <= Y_CORNER ~ "N",
    phi < -30 ~ "K",
    phi <= 30 ~ "L",
    phi > 30 ~ "M",
    .default = NA_character_
  )
}

zone_levels = LETTERS[1:14]

zone_key = tribble(
  ~Zone, ~name,
  "A", "Under Basket",
  "B", "Close Left",
  "C", "Close Middle",
  "D", "Close Right",
  "E", "Mid-Range Left",
  "F", "Mid-Range Left-Center",
  "G", "Mid-Range Center",
  "H", "Mid-Range Right-Center",
  "I", "Mid-Range Right",
  "J", "Left-Corner 3",
  "K", "Left-Wing 3",
  "L", "Top of Key 3",
  "M", "Right-Wing 3",
  "N", "Right Corner 3"
)

trial_table = bayern_pan_spatial_plays |> 
  mutate(Zone = new_zones(CoordX, CoordY)) |> 
  left_join(zone_key, by = "Zone") |> 
  mutate(
    fixed_time = game_id_play == "E2025_6_202",
    Markertime = if_else(fixed_time, "07:00", Markertime),
    Minute = if_else(fixed_time, 13, Minute)
  )


trial_table_non_assist = trial_table |> 
  filter(PlayType != "AS")

trial_table_no_ft = trial_table_non_assist |> 
  filter(!PlayType %in%  c("FTM", "FTA"))

## Shot clock function

ends_with_team = c("2PM", "2PA", "3PM", "3PA", "TO", "FTA", "FTM")

shot_clock_estimate = function(clock, play, team, off_team){
  out = rep(NA_real_, length(clock))
  start_time = clock[1]
  start_shot_clock = 24
  for(i in seq_along(clock)){
    if(i > 1 && !identical(off_team[i], off_team[i - 1])){
      start_time = if(play[i] %in% "D") clock [i] 
      else clock[i - 1]
      start_shot_clock = 24
    }
    out[i] = start_shot_clock - (start_time - clock[i])
    if(play[i] %in% "O"){
      start_time = clock[i]; start_shot_clock = 14
    }
    else if (play[i] %in% c("CM", "CMU") && isTRUE(team[i] != off_team[i])){
      start_time = clock[i]; start_shot_clock = max(out[i], 14)
    }
  }
  
  out
  
}

## Possession Context Function

add_possession_context = function(df, fastbreak_secs = 8){
  df |>
    group_by(Identifier, period) |>
    mutate(
      poss_id = consecutive_id(off_team),
      prev_play = lag(PlayType),
      prev_clock = lag(clock, default = first(clock))
    ) |>
    group_by(Identifier, period, poss_id) |>
    mutate(
      poss_start_type = case_when(
        is.na(first(off_team)) ~ NA_character_,
        is.na(first(prev_play)) ~ "period_start",
        first(prev_play) == "TO" ~ "turnover",
        any(PlayType == "D" & TeamCode == off_team) ~ "def_rebound",
        .default = "other"),
      poss_start_clock = if_else(first(PlayType) == "D", first(clock), first(prev_clock)),
      secs_into_poss = poss_start_clock - clock,
      off_turnover = poss_start_type == "turnover",
      second_chance = lag(cumsum(PlayType == "O"), default = 0) > 0,
      fastbreak = poss_start_type %in% c("turnover", "def_rebound") &
        secs_into_poss <= fastbreak_secs & !second_chance
    ) |>
    ungroup() |>
    select(-prev_play, -prev_clock)
}


experimental_set = trial_table |> 
  filter(!PlayType %in% c("RV", "AS")) |>
  mutate(
    no_loc = CoordX == -1 & CoordY == -1,
    CoordX = if_else(no_loc, NA, CoordX),
    CoordY = if_else(no_loc, NA, CoordY),
    shot_distance = round(sqrt(CoordX^2 + CoordY^2) / 30.48, 2),
    row = row_number(),
    period_start = PlayType %in% "BP" | Markertime %in% "10:00" | (Markertime %in% "5:00" & Minute >= 40),
    period = case_when(
      period_start ~ NA,
      Minute <= 40 ~ ceiling(Minute/10),
      .default = 4 + ceiling((Minute - 40)/5))
      ) |>
  group_by(Identifier) |> 
  fill(period, .direction = "up") |> 
  ungroup() |> 
  mutate(
    no_time = is.na(Markertime) | Markertime == "",
    Markertime = case_when(
      no_time & PlayType %in% "BP" & period <= 4 ~ "10:00",
      no_time & PlayType %in% "BP" ~ "05:00",
      .default = Markertime),
    sec_left = period_to_seconds(ms(Markertime))
  ) |> 
  arrange(Identifier, row) |> 
  group_by(Identifier, period) |> 
  mutate(
    clock = cummin(coalesce(sec_left, if_else(period <= 4, 600, 300))),
    bad_time = sec_left > clock,
    seconds_passed = lag(sec_left, default = first(sec_left)) - sec_left
    ) |> 
  ungroup() |>
  mutate(off_team = if_else(PlayType %in% ends_with_team, TeamCode, NA)) |> 
  group_by(Identifier, period) |> 
  fill(off_team, .direction = "up") |> 
  mutate(shot_clock = shot_clock_estimate(clock, PlayType, TeamCode, off_team)) |> 
  ungroup() |> 
  add_possession_context() |> 
  select(Identifier, game_id_play, poss_id, off_turnover, second_chance, fastbreak, TeamCode, Player_ID, PlayType, PlayerName, period,
         Minute, Markertime, Action, Points, shot_clock,
         shot_distance, Zone, name, pan_pts, mun_pts,
         pan_fg_made, pan_fg_attempts, mun_fg_made, mun_fg_attempts, pan_fg_pct, mun_fg_pct,
         pan_3fg_pct, mun_3fg_pct, pan_efg_pct, mun_efg_pct, bad_time)

experimental_set = left_join(experimental_set, player_zone_performance, by= c("Player_ID", "PlayerName", "TeamCode", "Zone", "name"))

## Limiting to Shots Only

mun_pan_shots = experimental_set |> 
  filter(PlayType %in% c("2PM", "2PA", "3PM", "3PA")) |> 
  filter(!is.na(Zone))





## Player data collection

regular_season = euroleague_rounds_25_26 |> 
  filter(PhaseTypeCode == "RS") |> 
  select(SeasonCode, PhaseTypeCode, Round)

regular_season_games = euroleaguer::getCompetitionGames(season_code = "E2025", round = regular_season$Round) |> 
  select(SeasonCode, Identifier, GameCode)

regular_season_pbp_list = euroleaguer:: getGamePlayByPlay("E2025", regular_season_games$GameCode)

regular_season_pbp = regular_season_pbp_list$PlayByPlay |> 
  mutate(Identifier = paste(SeasonCode, GameCode, sep = "_"),
         game_id_play = paste(Identifier, NumberOfPlay, sep = "_")) |> 
  select(Identifier, game_id_play, TeamCode, Player_ID, PlayType, PlayerName, Minute, Markertime, PlayInfo)

regular_season_shots = euroleaguer::getGamePoints(season_code = "E2025", game_code = regular_season_games$GameCode)

regular_season_shots_copy = regular_season_shots |> 
  mutate(Zone = new_zones(CoordX, CoordY)) |> 
  left_join(zone_key, by = "Zone")
  
regular_season_shots = regular_season_shots_copy |> 
  mutate(Identifier = paste(SeasonCode, GameCode, sep = "_"),
         game_id_play = paste(Identifier, NumberOfPlay, sep = "_")
  ) |> 
  select(Identifier, game_id_play, Player_ID, Player, Action_ID, Action, Points, CoordX, CoordY, Zone, Fastbreak, SecondChance, PointsOffTurnover,
         Minute, Console, PointsA, PointsB, name.x) |> 
  rename("Markertime" = Console,
         "PlayerName" = Player,
         "name" = name.x
  )

regular_season_spatial_plays = left_join(regular_season_pbp, regular_season_shots, by = c("Identifier", "game_id_play", "Player_ID", "PlayerName", 
                                                                                             "Minute", "Markertime")) |> 
  select(Identifier, game_id_play, TeamCode, Player_ID, PlayType, PlayerName, Minute, Markertime, Action, Points, CoordX, CoordY, Zone, name, Fastbreak, 
         SecondChance, PointsOffTurnover, PointsA, PointsB) |> 
  fill(PointsA, PointsB, .direction = "down")


player_zone_performance = regular_season_spatial_plays |> 
  filter(PlayType %in% c("2PM", "2PA", "3PM", "3PA"), !is.na(Zone)) |> 
  mutate(
    made = as.integer(PlayType %in% c("2PM", "3PM")),
    attempted = as.integer(PlayType %in% c("2PM", "2PA", "3PM", "3PA"))
  ) |> 
  group_by(Player_ID, PlayerName, TeamCode, Zone, name) |> 
  summarise(
    zone_shots_made = sum(made),
    zone_shots_attempted = sum(attempted),
    zone_fg_pct = (zone_shots_made/zone_shots_attempted) * 100
  ) |> 
    ungroup()













