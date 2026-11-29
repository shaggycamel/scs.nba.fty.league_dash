#' alter_team_modal UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_modal_alter_team_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fluidPage(ns("blank_page"))
  )
}

#' alter_team_modal Server Functions
#'
#' @noRd
mod_modal_alter_team_server <- function(id, rv_alter_team, rv_alter_team_modal_vals, rv_alter_team_trigger) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Modal Scaffolding ------------------------------------------------------

    modal_message <- reactiveVal(NULL)
    output$message <- renderText(modal_message())

    observe({
      modal_message(NULL)

      showModal(
        modalDialog(
          # Select Date and Player Pool
          div(
            style = "display: flex; align-items: center; gap: 12px;",
            div(
              style = "flex: 0 0 33.333%;",
              dateInput(
                ns("action_date"),
                label = NULL,
                value = rv_alter_team_modal_vals$ui_date,
                min = rv_alter_team_modal_vals$ui_date,
                max = rv_alter_team_modal_vals$mup_end_date,
                weekstart = 1,
                width = "100%"
              )
            ),
            checkboxInput(ns("free_agent_filter"), "FA", value = TRUE, width = "auto")
          ),

          # Select Players
          layout_columns(
            col_widths = c(6, 6),
            div(
              h5("Add"),
              selectizeInput(
                ns("player_add"),
                NULL,
                choices = rv_alter_team_modal_vals$free_agents,
                multiple = TRUE
              )
            ),
            div(
              h5("Exclude"),
              selectizeInput(ns("player_ex"), NULL, choices = rv_alter_team_modal_vals$roster, multiple = TRUE)
            )
          ),

          # Footer
          footer = tagList(
            span(textOutput(ns("message")), style = "color:red"), # Align left somehow
            tags$button(
              type = "button",
              class = "btn btn-danger",
              style = "color:#FFF; background-color:#CD3333; border-color:#CD3333",
              title = "Dismiss",
              `data-dismiss` = "modal",
              `data-bs-dismiss` = "modal",
              icon("square-xmark")
            ),
            actionButton(
              ns("proceed"),
              "Kobeee!",
              style = "color:#FFF; background-color:#337AB7; border-color:#2E6DA4"
            )
          ),

          # Overall size
          size = "l",
          easyClose = TRUE
        )
      )
    }) |>
      bindEvent(rv_alter_team_trigger(), ignoreInit = TRUE)

    # Reactive player lists --------------------------------------------------

    add_choices <- reactive({
      if (isFALSE(input$free_agent_filter)) {
        rv_alter_team_modal_vals$all_players
      } else {
        rv_alter_team_modal_vals$free_agents
      }
    })

    exclude_choices <- reactive({
      rv_alter_team_modal_vals$roster
    })

    observe({
      updateSelectInput(inputId = "player_add", choices = add_choices(), selected = character(0))
    }) |>
      bindEvent(input$free_agent_filter, ignoreInit = TRUE)

    # Proceed button ---------------------------------------------------------

    observe({
      modal_message(NULL)

      add_ids <- input$player_add
      add_ids <- add_ids[add_ids != ""]
      ex_ids <- input$player_ex
      ex_ids <- ex_ids[ex_ids != ""]

      if (length(add_ids) == 0 && length(ex_ids) == 0) {
        modal_message("Select a player...")
        return()
      }

      action_date <- as.character(input$action_date)
      if (length(action_date) != 1 || is.na(action_date) || !nzchar(action_date)) {
        modal_message("Select a date...")
        return()
      }

      add_selected <- add_choices()[add_choices() %in% add_ids]
      ex_selected <- exclude_choices()[exclude_choices() %in% ex_ids]

      if (length(add_selected) == 0 && length(ex_selected) == 0) {
        modal_message("Select a player...")
        return()
      }

      current <- rv_alter_team()

      if (length(add_selected) > 0) {
        current[paste0("add-", names(add_selected))] <- map2(add_selected, names(add_selected), \(id, nm) {
          lst(
            action = "add",
            action_date = action_date,
            player_id = as.integer(id),
            player_name = nm
          )
        })
      }

      if (length(ex_selected) > 0) {
        current[paste0("ex-", names(ex_selected))] <- map2(ex_selected, names(ex_selected), \(id, nm) {
          lst(
            action = "ex",
            action_date = action_date,
            player_id = as.integer(id),
            player_name = nm
          )
        })
      }

      # Close before the H2H recalculation so the modal never waits on the server.
      removeModal()
      later(function() rv_alter_team(current))
    }) |>
      bindEvent(input$proceed)
  })
}

## To be copied in the UI
# mod_modal_alter_team_ui("modal_alter_team_1")

## To be copied in the server
# mod_modal_alter_team_server("modal_alter_team_1")

# library(shiny)
# library(bslib)
# library(shinyWidgets)
# library(reactable)
# library(plotly)
# library(stringr)
# library(purrr)
# library(tibble)
# library(dplyr)
# library(tidyr)
# library(scales)
# library(lubridate)

# load("data/cur_date.rda")
# load("data/dfs_h2h_future.rda")

# ui <- page_fluid(
#   mod_modal_alter_team_ui("modal_alter_team_1")
# )

# server <- function(input, output, session) {
#   rv_alter_team_trigger <- reactiveVal(0L)
#   rv_alter_team = reactiveValues()
#   rv_alter_team_modal_vals <- reactiveValues(
#     roster = pluck(dfs_h2h_future, "1382487116", "11", "6", "7") |>
#       distinct(player_name, player_id) |>
#       arrange(player_name) |>
#       deframe(),
#     free_agents = pluck(dfs_h2h_future, "1382487116", "free_agent", "free_agent", "7") |>
#       arrange(desc(min)) |>
#       distinct(player_name, player_id) |>
#       deframe(),
#     mup_end_date = as.Date("2026-01-04")
#   )

#   mod_modal_alter_team_server(
#     "modal_alter_team_1",
#     rv_alter_team,
#     rv_alter_team_modal_vals,
#     rv_alter_team_trigger
#   )
# }

# shinyApp(ui, server)
