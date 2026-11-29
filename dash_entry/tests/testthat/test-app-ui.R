test_that("the post-login league chooser cannot be dismissed", {
  leagues <- data.frame(
    platform = "ESPN",
    league_id = 1L,
    league_name = "Test League"
  )

  locked <- htmltools::renderTags(league_chooser_modal(leagues, easy_close = FALSE))$html
  expect_match(locked, 'data-bs-backdrop="static"', fixed = TRUE)
  expect_match(locked, 'data-bs-keyboard="false"', fixed = TRUE)

  dismissible <- htmltools::renderTags(league_chooser_modal(leagues))$html
  expect_false(grepl('data-bs-backdrop="static"', dismissible, fixed = TRUE))
  expect_false(grepl('data-bs-keyboard="false"', dismissible, fixed = TRUE))
})

test_that("the login form cannot be dismissed", {
  html <- htmltools::renderTags(login_modal())$html
  expect_match(html, 'data-bs-backdrop="static"', fixed = TRUE)
  expect_match(html, 'data-bs-keyboard="false"', fixed = TRUE)
})

test_that("entry UI heartbeats itself and the embedded league on activity", {
  head <- as.character(htmltools::renderTags(app_ui(NULL))$head)

  expect_match(head, "window.nbaHeartbeat", fixed = TRUE)
  expect_match(head, "league_frame", fixed = TRUE)
  expect_match(head, "mode: 'no-cors'", fixed = TRUE)
  expect_match(head, "'pointermove'", fixed = TRUE)
  expect_match(head, "THROTTLE_MS = 30000", fixed = TRUE)
  expect_false(grepl("setInterval", head, fixed = TRUE))
  expect_false(grepl("keepalive.txt", head, fixed = TRUE))
})
