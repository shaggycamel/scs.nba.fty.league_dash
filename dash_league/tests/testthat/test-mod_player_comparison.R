testServer(
  mod_player_comparison_server,
  # Add here your module params
  args = list(),
  {
    ns <- session$ns
    expect_true(
      inherits(ns, "function")
    )
    expect_true(
      grepl(id, ns(""))
    )
    expect_true(
      grepl("test", ns("test"))
    )
    # Here are some examples of tests you can
    # run on your module
    # - Testing the setting of inputs
    # session$setInputs(x = 1)
    # expect_true(input$x == 1)
    # - If ever your input updates a reactiveValues
    # - Note that this reactiveValues must be passed
    # - to the testServer function via args = list()
    # expect_true(r$x == 1)
    # - Testing output
    # expect_true(inherits(output$tbl$html, "html"))
  }
)

test_that("module ui works", {
  ui <- mod_player_comparison_ui(id = "test")
  golem::expect_shinytaglist(ui)
  # Check that formals have not been removed
  fmls <- formals(mod_player_comparison_ui)
  for (i in c("id")) {
    expect_true(i %in% names(fmls))
  }
})

test_that("points leagues default to fantasy points descending", {
  expect_equal(
    comparison_default_sort(c("player", "fty_pts", "min", "pts")),
    list(fty_pts = "desc")
  )
})

test_that("category leagues default to minutes descending", {
  expect_equal(
    comparison_default_sort(c("player", "min", "pts", "ast")),
    list(min = "desc")
  )
})

test_that("a saved sort wins when its column still exists", {
  expect_equal(
    comparison_default_sort(c("player", "fty_pts", "min"), list(min = "asc")),
    list(min = "asc")
  )
})

test_that("a saved sort is dropped when its column is gone", {
  expect_equal(
    comparison_default_sort(c("player", "min", "pts"), list(fty_pts = "desc")),
    list(min = "desc")
  )
})

test_that("the window selector offers predicted and next-game modes", {
  html <- htmltools::renderTags(mod_player_comparison_ui("test"))$html

  expect_match(html, ">P<", fixed = TRUE)
  expect_match(html, 'value="predicted"', fixed = TRUE)
  expect_match(html, ">PN<", fixed = TRUE)
  expect_match(html, 'value="next"', fixed = TRUE)
})

test_that("a detail click payload yields the player id", {
  expect_equal(detail_click_player_id("12345|1760000000000"), 12345L)
  expect_true(is.na(detail_click_player_id(NA)))
})

test_that("the detail click handler targets the namespaced input with a nonce", {
  js <- detail_click_js("player_comparison_1-detail_click")

  expect_match(js, "player_comparison_1-detail_click", fixed = TRUE)
  expect_match(js, "rowInfo.row.player_id", fixed = TRUE)
  expect_match(js, "Date.now()", fixed = TRUE)
})
