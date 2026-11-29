comparison_default_sort <- function(columns, saved_sort = NULL) {
  saved_sort <- saved_sort[names(saved_sort) %in% columns]

  if (length(saved_sort) > 0) {
    return(saved_sort)
  }

  if ("fty_pts" %in% columns) {
    list(fty_pts = "desc")
  } else {
    list(min = "desc")
  }
}

# reactable calls onClick per body cell, so header clicks still sort. The nonce
# makes a repeat click on the same player a new input value.
detail_click_js <- function(input_id) {
  JS(sprintf(
    "function(rowInfo, column) {\n  Shiny.setInputValue('%s', rowInfo.row.player_id + '|' + Date.now(), {priority: 'event'});\n}",
    input_id
  ))
}

detail_click_player_id <- function(value) {
  as.integer(str_split_i(as.character(value), "\\|", 1))
}


#' player_comparison UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#'
mod_player_comparison_ui <- function(id) {
  ns <- NS(id)
  tagList(
    layout_sidebar(
      sidebar = sidebar(
        layout_columns(
          switchInput(
            ns("team_player_switch"),
            value = TRUE,
            onLabel = "Team",
            offLabel = "Player",
            size = "small"
          ),
          checkboxInput(ns("free_agent_filter"), "FA", value = TRUE),
          col_widths = c(10, 2),
          gap = "1px"
        ),
        selectInput(ns("team_player_names"), NULL, choices = ls_nba_teams, multiple = TRUE),
        selectizeInput(
          ns("excels_at_filter"),
          "Excels at",
          choices = character(0),
          options = list(maxItems = 5, onInitialize = I('function() { this.setValue(""); }'))
        ),
        radioButtons(
          ns("window"),
          "Window",
          choices = c("7" = "7", "15" = "15", "30" = "30", "P" = "predicted", "PN" = "next"),
          inline = TRUE
        ),
        sliderInput(ns("minute_filter"), "Minute Filter", min = 0, max = 50, value = 10, round = TRUE)
      ),
      card(
        full_screen = TRUE,
        shinycssloaders::withSpinner(reactableOutput(ns("comparison_table")), type = 1, color = "#133DEF"),
        tags$p("Click a player to open details.", class = "small text-muted")
      ),
      fillable = TRUE
    )
  )
}

#' player_comparison Server Functions
#'
#' @noRd
#'
mod_player_comparison_server <- function(id, rv_carry_thru, rv_copy_teams) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    comparison_columns <- reactive({
      dfs_player_comparison |>
        pluck(as.character(rv_carry_thru$league_id), "7", .default = tibble()) |>
        names()
    })

    comparison_category_choices <- reactive({
      pluck(
        ls_lo_lg_cats,
        as.character(rv_carry_thru$league_id),
        "Categories",
        .default = character()
      ) |>
        unname() |>
        intersect(comparison_columns())
    })

    cats <- reactive({
      requested <- ls_lo_lg_cats |>
        pluck(as.character(rv_carry_thru$league_id), .default = list()) |>
        discard_at(\(x) x == "Overall") |>
        unlist(use.names = FALSE) |>
        discard(\(x) str_like(x, "%_pct"))

      intersect(requested, comparison_columns())
    })

    cat_weights_pc <- reactive({
      req(rv_carry_thru$fty_parameters_met)
      df_fty_cat_weights |>
        filter(league_id == as.integer(rv_carry_thru$league_id))
    })

    is_points_league <- reactive(any(!is.na(cat_weights_pc()$points)))

    # Widget operation -------------------------------------------------------

    # On load...
    observe({
      req(rv_carry_thru$fty_parameters_met)

      updateSwitchInput(session, "team_player_switch", value = TRUE)
      updateSelectInput(session, "team_player_names", selected = NULL, choices = ls_nba_teams)
      updateRadioButtons(session, "window", selected = "7")
      updateSliderInput(session, "minute_filter", value = 10)
      updateSelectizeInput(
        session,
        "excels_at_filter",
        choices = comparison_category_choices()
      )
    }) |>
      bindEvent(rv_carry_thru$fty_parameters_met, rv_carry_thru$league_id, rv_carry_thru$competitor_id)

    # On team player switch...
    observe({
      req(rv_carry_thru$fty_parameters_met)

      chs <- if (input$team_player_switch) {
        # When switch on Team
        ls_nba_teams
      } else {
        # When switch on Player
        ls <- dfs_player_comparison |>
          pluck(
            as.character(rv_carry_thru$league_id),
            as.character(input$window)
          )
        req(ls)
        ls <- ls |>
          filter(!is.na(player_id), !is.na(player_name)) |>
          arrange(desc(min))

        if (input$free_agent_filter) {
          ls <- filter(ls, free_agent)
        }

        ls |>
          select(player_name, player_id) |>
          deframe() |>
          as.list()
      }

      updateSelectInput(session, "team_player_names", choices = chs)
    }) |>
      bindEvent(input$team_player_switch, input$free_agent_filter)

    observe({
      req(rv_copy_teams())
      teams <- unname(ls_nba_teams[rv_copy_teams()])
      updateSwitchInput(session, "team_player_switch", value = TRUE)
      later(\() updateSelectInput(session, "team_player_names", selected = teams), delay = 0.3)
    }) |>
      bindEvent(rv_copy_teams())

    # Data reactivity --------------------------------------------------------

    df_comparison <- reactive({
      df <- dfs_player_comparison |>
        pluck(as.character(rv_carry_thru$league_id), as.character(input$window))
      req(df)
      df <- df |>
        filter(min >= input$minute_filter)

      if (input$free_agent_filter) {
        df <- filter(df, free_agent)
      }

      # FILTER TEAM OR PLAYER
      if (!is_null(input$team_player_names)) {
        if (input$team_player_switch) {
          df <- filter(df, team_id %in% input$team_player_names)
        } else {
          df <- filter(df, player_id %in% input$team_player_names)
        }
      }

      # calc excel at here
      df <- df |>
        left_join(
          df |>
            pivot_longer(cols = any_of(cats()), names_to = "category") |>
            mutate(
              rank = case_when(
                category == "tov" ~ percent_rank(-value),
                .default = percent_rank(value)
              ),
              .by = category
            ) |>
            select(player_id, category, rank) |>
            filter(rank >= 0.9) |>
            arrange(player_id, desc(rank)) |>
            summarise(`Excels At` = paste0(category, " (", round(rank, 2), ")", collapse = "\n"), .by = player_id),
          by = join_by(player_id)
        )

      # Excels at filter
      if (!is_null(input$excels_at_filter)) {
        df <- filter(df, str_detect(`Excels At`, paste0(input$excels_at_filter, collapse = "|"))) |>
          mutate(xl_at_count = map_int(`Excels At`, \(x) sum(str_detect(x, input$excels_at_filter))))
      } else {
        df <- mutate(df, xl_at_count = 0)
      }

      df
    })

    # Comparison table -------------------------------------------------------

    # Table state
    rv_tbl_sort_order <- reactiveVal()
    cur_tbl_sort_order <- reactive(getReactableState("comparison_table", "sorted", session = session))
    observe(rv_tbl_sort_order(cur_tbl_sort_order())) |>
      bindEvent(cur_tbl_sort_order())
    observe(rv_tbl_sort_order(NULL)) |>
      bindEvent(rv_carry_thru$league_id, ignoreInit = TRUE)

    output$comparison_table <- renderReactable({
      # df creation
      df <- df_comparison()
      show_fty_pts <- is_points_league() && "fty_pts" %in% names(df)
      stat_cols <- c("min", cats())
      if (show_fty_pts) {
        stat_cols <- c("fty_pts", stat_cols)
      }

      df <- df |>
        select(
          team,
          player_id,
          player = player_name,
          all_of(stat_cols),
          `Excels At`,
          `Weak At`,
          inj_status,
          xl_at_count
        )

      # Column formatting
      col_fmt <- map(set_names(stat_cols), \(x) {
        colDef(style = function(value) {
          vals <- df[[x]][is.finite(df[[x]])]
          if (is.finite(value) && length(vals) > 0 && value == if (x == "tov") min(vals) else max(vals)) {
            list(background = "lightgreen", fontWeight = "bold")
          }
        })
      })
      if (show_fty_pts) {
        col_fmt[["fty_pts"]][["name"]] <- "FTY Pts"
      }
      col_fmt[["xl_at_count"]] <- colDef(show = FALSE)
      col_fmt[["Weak At"]] <- colDef(style = list(fontSize = "80%", whiteSpace = "pre-line"))
      col_fmt[["Excels At"]] <- colDef(style = \(val, ix) {
        xl_at <- df$xl_at_count[ix]
        if (xl_at == 1) {
          list(background = "#00CDCD", fontSize = "80%", whiteSpace = "pre-line")
        } else if (xl_at == 2) {
          list(background = "#8DEEEE", fontSize = "80%", whiteSpace = "pre-line")
        } else if (xl_at == 3) {
          list(background = "#00FFFF", fontSize = "80%", whiteSpace = "pre-line")
        } else {
          list(fontSize = "80%", whiteSpace = "pre-line")
        }
      })
      col_fmt[["inj_status"]] <- colDef(show = FALSE)
      col_fmt[["player_id"]] <- colDef(show = FALSE)
      col_fmt[["player"]] <- colDef(style = \(value, index) {
        status <- replace_na(df[["inj_status"]][index], "Available")
        if (status == "Out") {
          list(background = "#f51e1eff")
        } else if (status == "Questionable") {
          list(background = "#ffa87fff")
        } else if (status == "Probable") {
          list(background = "#fbff7fff")
        } else {
          list(background = "#ffffffff")
        }
      })

      reactable(
        df,
        pagination = FALSE,
        bordered = TRUE,
        highlight = TRUE,
        defaultSorted = comparison_default_sort(names(df), rv_tbl_sort_order()),
        defaultSortOrder = "desc",
        defaultColDef = colDef(
          align = "left",
          minWidth = 120,
          headerStyle = list(background = "#cce5ff"),
          format = colFormat(digits = 1)
        ),
        columns = col_fmt,
        onClick = detail_click_js(ns("detail_click")),
        rowStyle = list(cursor = "pointer")
      )
    })

    observeEvent(input$detail_click, {
      player_id <- detail_click_player_id(input$detail_click)
      row <- df_comparison() |>
        filter(player_id == .env$player_id) |>
        slice(1)
      req(nrow(row) == 1)

      dialog <- modalDialog(
        title = str_c(row$player_name, " - ", row$team),
        comparison_details_tabs(
          player_name = row$player_name,
          team = row$team,
          player_id = row$player_id,
          window = input$window,
          cats = cats(),
          cat_weights = cat_weights_pc(),
          is_points_league = is_points_league(),
          compact = TRUE
        ),
        size = "xl",
        easyClose = TRUE,
        footer = modalButton("Close")
      )

      showModal(htmltools::tagAppendAttributes(dialog, class = "comparison-detail-modal"))
    })
  })
}
## To be copied in the UI
# mod_player_comparison_ui("player_comparison_1")

## To be copied in the server
# mod_player_comparison_server("player_comparison_1")

# library(shiny)
# library(bslib)
# library(reactable)
# library(stringr)
# library(rlang)
# library(purrr)
# library(dplyr)
# library(tibble)
# library(tidyr)
# library(shinyWidgets)
# library(later)
# library(glue)

# load("data/dfs_player_comparison.rda")
# load("data/ls_lo_lg_cats.rda")
# load("data/ls_nba_teams.rda")
# load("data/ls_injuries.rda")
# load("data/ls_player_game_log.rda")

# ui <- page_fluid(
#   mod_player_comparison_ui("player_comparison_1")
# )

# server <- function(input, output, session) {
#   rv_carry_thru <- reactiveValues(
#     fty_parameters_met = TRUE,
#     platform = "ESPN",
#     league_id = 1382487116,
#     competitor_id = 6,
#     competitor_name = "britney_spears",
#     cur_matchup_period = 11
#   )

#   mod_player_comparison_server("player_comparison_1", rv_carry_thru, reactiveVal(c("ATL" = 1610612737)))
# }

# shinyApp(ui, server)
