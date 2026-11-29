# Package-data consistency: for a points league, each competitor's standings
# points total is the sum of their weighted category points from the drill-down.
# Both sides trace back to ESPN's own score (fty.matchup_result_vw), so they must
# agree once the season has been built.

test_that("a points league's standings reconcile with its weighted category totals", {
  pkg <- as.environment("package:league")
  needed <- c("dfs_fty_standings", "dfs_fty_standings_cats")
  skip_if_not(all(rlang::env_has(pkg, needed)), "package data not built")

  standings_all <- pkg[["dfs_fty_standings"]]
  cats_all <- pkg[["dfs_fty_standings_cats"]]

  # group_modify fills points_for with NA for the leagues that score by category,
  # so presence of the column is not enough to call a league a points league.
  points_leagues <- keep(names(standings_all), \(lg) {
    "points_for" %in% names(standings_all[[lg]]) && any(!is.na(standings_all[[lg]]$points_for))
  })
  skip_if(length(points_leagues) == 0, "no points-league standings to reconcile")

  for (lg in points_leagues) {
    reconcile <- cats_all[[lg]] |>
      summarise(total = sum(fantasy_points, na.rm = TRUE), .by = competitor_id) |>
      inner_join(
        select(standings_all[[lg]], competitor_id, points_for),
        by = join_by(competitor_id)
      )

    expect_equal(reconcile$total, reconcile$points_for, tolerance = 0.01)
  }
})

# SQL RANK() over the standings sort key (wins desc, losses asc, pct desc):
# a competitor's rank is 1 + the number of strictly better records, so tied
# records share a rank and the next rank skips the tie block.
expected_standings_rank <- function(df) {
  map_int(seq_len(nrow(df)), \(i) {
    better <- with(
      df,
      wins > wins[i] |
        (wins == wins[i] & losses < losses[i]) |
        (wins == wins[i] & losses == losses[i] & pct > pct[i])
    )
    sum(better %in% TRUE) + 1L
  })
}

test_that("standings rank competitors with SQL RANK semantics", {
  pkg <- as.environment("package:league")
  skip_if_not(rlang::env_has(pkg, "dfs_fty_standings"), "package data not built")

  for (df in pkg[["dfs_fty_standings"]]) {
    expect_equal(df$rank, expected_standings_rank(df))

    for (div in split(df, df$division_id)) {
      expect_equal(div$division_rank, expected_standings_rank(div))
    }
  }
})

test_that("divided standings rank competitors within each division", {
  pkg <- as.environment("package:league")
  skip_if_not(rlang::env_has(pkg, "dfs_fty_standings"), "package data not built")

  standings_all <- pkg[["dfs_fty_standings"]]
  divided <- keep(standings_all, \(df) {
    all(c("division_id", "division_name", "division_rank") %in% names(df)) &&
      any(!is.na(df$division_name))
  })
  skip_if(length(divided) == 0, "no divided leagues")

  for (df in divided) {
    expect_false(any(is.na(df$division_name)))
    expect_equal(min(df$rank), 1L)
    expect_true(max(df$rank) <= nrow(df))

    for (ranks in split(df$division_rank, df$division_id)) {
      expect_equal(min(ranks), 1L)
      expect_true(max(ranks) <= length(ranks))
    }
  }
})

test_that("player comparison has one row per player", {
  pkg <- as.environment("package:league")
  skip_if_not(rlang::env_has(pkg, "dfs_player_comparison"), "package data not built")

  duplicate_counts <- pkg[["dfs_player_comparison"]] |>
    purrr::map(\(windows) {
      purrr::map_int(windows, \(df) sum(duplicated(df$player_id)))
    }) |>
    unlist(use.names = FALSE)

  expect_true(all(duplicate_counts == 0L))
})

test_that("prediction windows keep every player from the 7-day window", {
  pkg <- as.environment("package:league")
  skip_if_not(rlang::env_has(pkg, "dfs_player_comparison"), "package data not built")

  comparisons <- pkg[["dfs_player_comparison"]]

  for (lg in names(comparisons)) {
    ids <- comparisons[[lg]][["7"]]$player_id
    expect_setequal(comparisons[[lg]][["predicted"]]$player_id, ids)

    if ("next" %in% names(comparisons[[lg]])) {
      expect_setequal(comparisons[[lg]][["next"]]$player_id, ids)
    }
  }
})

test_that("player comparison includes every scored league category", {
  pkg <- as.environment("package:league")
  needed <- c("dfs_player_comparison", "ls_lo_lg_cats")
  skip_if_not(all(rlang::env_has(pkg, needed)), "package data not built")

  comparisons <- pkg[["dfs_player_comparison"]]
  cats_all <- pkg[["ls_lo_lg_cats"]]

  for (lg in names(comparisons)) {
    available <- names(comparisons[[lg]][["7"]])
    requested <- c(
      unname(cats_all[[lg]][["Categories"]]),
      unname(cats_all[[lg]][["Z Scores"]])
    ) |>
      purrr::discard(\(x) stringr::str_like(x, "%_pct"))

    expect_length(setdiff(requested, available), 0)
  }
})

test_that("player game logs only contain completed games from the last 30 days", {
  pkg <- as.environment("package:league")
  needed <- c("ls_player_game_log", "cur_date")
  skip_if_not(all(rlang::env_has(pkg, needed)), "package data not built")

  game_dates <- pkg[["ls_player_game_log"]] |>
    purrr::map(\(df) df$game_date) |>
    unlist()

  skip_if(length(game_dates) == 0, "no games in the log window")

  expect_true(all(game_dates < pkg[["cur_date"]]))
  expect_true(all(game_dates >= pkg[["cur_date"]] - 30))
})

test_that("every built league has free-agent future games", {
  pkg <- as.environment("package:league")
  skip_if_not(rlang::env_has(pkg, "dfs_h2h_future"), "package data not built")

  future <- pkg[["dfs_h2h_future"]]
  for (lg in names(future)) {
    windows <- purrr::pluck(future, lg, "free_agent", "free_agent")
    expected <- c("7", "15", "30", "predicted")
    expect_type(windows, "list")
    expect_true(all(expected %in% names(windows)))
    for (window in expected) {
      expect_gt(nrow(windows[[window]]), 0)
      expect_true(all(windows[[window]]$matchup_start <= windows[[window]]$matchup_end))
    }
  }
})

test_that("h2h past rows all trace to a roster spot on the competitor's roster", {
  pkg <- as.environment("package:league")
  needed <- c("dfs_h2h_past", "dfs_fty_roster")
  skip_if_not(all(rlang::env_has(pkg, needed)), "package data not built")

  past <- flatten_h2h_past(pkg[["dfs_h2h_past"]])
  skip_if(nrow(past) == 0, "no past games built yet")

  # The two-day lookahead re-tags a game onto the previous matchup period, but it
  # keeps the roster date, so match on that rather than on the period.
  expect_false(any(is.na(past$player_id)))
  expect_false(any(is.na(past$game_date)))

  roster <- pkg[["dfs_fty_roster"]] |>
    purrr::list_rbind(names_to = "league_id") |>
    dplyr::mutate(league_id = as.integer(league_id)) |>
    dplyr::select(league_id, competitor_id, player_id, assigned_date)

  unmatched <- dplyr::anti_join(
    past,
    roster,
    by = dplyr::join_by(league_id, competitor_id, player_id, game_date == assigned_date)
  )

  expect_equal(nrow(unmatched), 0)
})
