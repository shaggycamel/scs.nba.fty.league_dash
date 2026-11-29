forecast_stat_map <- c(
  fga = "pred_fga",
  fgm = "pred_fgm",
  fg3_a = "pred_fg3a",
  fg3_m = "pred_fg3m",
  fta = "pred_fta",
  ftm = "pred_ftm",
  oreb = "pred_oreb",
  dreb = "pred_dreb",
  ast = "pred_ast",
  stl = "pred_stl",
  blk = "pred_blk",
  tov = "pred_tov",
  pf = "pred_pf",
  pts = "pred_pts",
  reb = "pred_reb"
)


forecast_box_score_stats <- function(forecast) {
  forecast |>
    rename(all_of(forecast_stat_map)) |>
    rename(min = minutes_if_plays) |>
    select(player_id, any_of("game_id"), min, all_of(names(forecast_stat_map)))
}


next_game_forecast <- function(forecast) {
  forecast |>
    filter(!is.na(game_date)) |>
    slice_min(game_date, by = player_id, with_ties = FALSE)
}


blank_non_forecast_stats <- function(df, player_ids) {
  stat_cols <- names(df)[vapply(df, is.numeric, logical(1))] |>
    setdiff(c("player_id", "team_id"))

  df |>
    mutate(
      across(all_of(stat_cols), \(x) if_else(player_id %in% player_ids, x, NA_real_))
    )
}


latest_forecast_per_game <- function(forecast) {
  forecast |>
    slice_max(prediction_date, by = c(player_id, game_id), with_ties = FALSE)
}


forecast_box_score_log <- function(forecast) {
  forecast |>
    rename(all_of(forecast_stat_map)) |>
    rename(min = minutes_if_plays) |>
    select(player_id, game_date, opponent, min, all_of(names(forecast_stat_map)))
}


player_forecast_log <- function(forecast) {
  log <- forecast |>
    forecast_box_score_log() |>
    arrange(player_id, game_date)

  split(select(log, -player_id), as.character(log$player_id))
}
