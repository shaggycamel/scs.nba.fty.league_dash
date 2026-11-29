test_that("forecast stats map onto the box-score vocabulary", {
  forecast <- tibble(
    player_id = 1L,
    game_id = 10L,
    minutes_if_plays = 30,
    pred_fga = 12,
    pred_fgm = 6,
    pred_fg3a = 5,
    pred_fg3m = 2,
    pred_fta = 4,
    pred_ftm = 3,
    pred_oreb = 1,
    pred_dreb = 4,
    pred_ast = 5,
    pred_stl = 1,
    pred_blk = 0,
    pred_tov = 2,
    pred_pf = 3,
    pred_pts = 17,
    pred_reb = 5
  )

  out <- forecast_box_score_stats(forecast)

  expect_equal(
    names(out),
    c(
      "player_id",
      "game_id",
      "min",
      "fga",
      "fgm",
      "fg3_a",
      "fg3_m",
      "fta",
      "ftm",
      "oreb",
      "dreb",
      "ast",
      "stl",
      "blk",
      "tov",
      "pf",
      "pts",
      "reb"
    )
  )
  expect_equal(out$min, 30)
  expect_equal(out$fg3_a, 5)
  expect_equal(out$fg3_m, 2)
  expect_equal(out$pts, 17)
})

test_that("the latest forecast wins when a fixture date changed", {
  forecast <- tibble(
    player_id = c(1L, 1L, 2L),
    game_id = c(10L, 10L, 11L),
    game_date = as.Date(c("2026-12-02", "2026-12-03", "2026-12-02")),
    prediction_date = as.Date(c("2026-11-28", "2026-11-27", "2026-11-28")),
    min = c(30, 30, 20)
  )

  out <- latest_forecast_per_game(forecast)

  expect_equal(nrow(out), 2)
  expect_equal(out$game_date[out$player_id == 1L], as.Date("2026-12-02"))
})

test_that("next game forecast keeps each player's earliest game", {
  forecast <- tibble(
    player_id = c(1L, 1L, 2L, 2L, 3L),
    game_date = as.Date(c("2026-12-03", "2026-12-01", "2026-12-02", "2026-12-04", "2026-12-05")),
    min = c(30, 28, 20, 22, 10)
  )

  out <- next_game_forecast(forecast)

  expect_equal(nrow(out), 3)
  expect_equal(out$game_date[out$player_id == 1L], as.Date("2026-12-01"))
  expect_equal(out$game_date[out$player_id == 2L], as.Date("2026-12-02"))
})

test_that("next game forecast ignores missing dates", {
  forecast <- tibble(
    player_id = c(1L, 1L, 2L),
    game_date = as.Date(c(NA, "2026-12-02", NA)),
    min = c(30, 28, 20)
  )

  out <- next_game_forecast(forecast)

  expect_equal(out$player_id, 1L)
  expect_equal(out$game_date, as.Date("2026-12-02"))
})

test_that("player forecast log keeps future games per player", {
  forecast <- tibble(
    player_id = c(1L, 1L, 2L),
    game_id = c(10L, 11L, 12L),
    game_date = as.Date(c("2026-12-03", "2026-12-01", "2026-12-02")),
    opponent = c("BOS", "NYK", "LAL"),
    minutes_if_plays = c(30, 28, 20),
    pred_fga = 10,
    pred_fgm = 5,
    pred_fg3a = 4,
    pred_fg3m = 2,
    pred_fta = 3,
    pred_ftm = 2,
    pred_oreb = 1,
    pred_dreb = 3,
    pred_ast = 4,
    pred_stl = 1,
    pred_blk = 0,
    pred_tov = 2,
    pred_pf = 1,
    pred_pts = 14,
    pred_reb = 4
  )

  out <- player_forecast_log(forecast)

  expect_named(out, c("1", "2"))
  expect_equal(out[["1"]]$game_date, as.Date(c("2026-12-01", "2026-12-03")))
  expect_false("player_id" %in% names(out[["1"]]))
  expect_equal(out[["2"]]$opponent, "LAL")
})

test_that("non-forecast players keep their row with blank stats", {
  df <- tibble(
    player_id = c(1L, 2L),
    team_id = c(10L, 11L),
    team = c("A", "B"),
    min = c(30, 25),
    pts = c(20, 15),
    free_agent = c(TRUE, NA)
  )

  out <- blank_non_forecast_stats(df, 1L)

  expect_equal(out$player_id, c(1L, 2L))
  expect_equal(out$team_id, c(10L, 11L))
  expect_equal(out$team, c("A", "B"))
  expect_equal(out$free_agent, c(TRUE, NA))
  expect_equal(out$min, c(30, NA_real_))
  expect_equal(out$pts, c(20, NA_real_))
})
