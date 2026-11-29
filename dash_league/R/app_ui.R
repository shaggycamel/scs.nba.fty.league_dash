#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @importFrom bslib page_navbar nav_spacer nav_panel nav_menu nav_item bs_theme
#' @importFrom shinyjs useShinyjs
#' @noRd
app_ui <- function(request) {
  tagList(
    golem_add_external_resources(),
    useShinyjs(),
    tags$head(
      tags$style(HTML(
        "/* Let d3 outputs fill their fillable card even when wrapped by {shinycssloaders}. */
       .card-body > .shiny-spinner-output-container {
         flex: 1 1 auto; min-height: 0;
         display: flex; flex-direction: column;
       }
       .shiny-spinner-output-container > .r2d3,
       .shiny-spinner-output-container > .reactable {
         flex: 1 1 auto; min-height: 0;
       }
       .r2d3 > svg {
         display: block;
       }
       .bslib-card.d3-plot-card,
       .bslib-card.d3-plot-card .card-body {
         overflow: hidden;
       }
       .navbar .nav-last-update {
         font-size: 0.7rem; font-weight: 400; opacity: 0.85;
         margin-left: 2rem; white-space: nowrap;
       }
       .details-table-scroll {
         overflow-x: auto;
       }
       .details-table-scroll::-webkit-scrollbar {
         -webkit-appearance: none;
         height: 8px;
       }
       .details-table-scroll::-webkit-scrollbar-thumb {
         background: #c3ccd6; border-radius: 4px;
       }
       .modal.comparison-detail-modal .modal-dialog {
         max-width: min(95vw, 1800px);
       }
       .modal.comparison-detail-modal .modal-body {
         height: min(70vh, 800px);
         overflow-y: auto;
       }"
      )),
      tags$script(HTML(sprintf(
        "window.NBA_ENTRY_ORIGIN = %s;",
        jsonlite::toJSON(sub("/+$", "", Sys.getenv("NBA_ENTRY_URL")), auto_unbox = TRUE)
      ))),
      tags$script(HTML(
        "(function () {
           var THROTTLE_MS = 30000;
           var lastPing = 0;
           function ping(url) {
             fetch(url + '/?heartbeat=' + Date.now(), { mode: 'no-cors', cache: 'no-store' }).catch(function () {});
           }
           function beat(force) {
             var now = Date.now();
             if (!force && now - lastPing < THROTTLE_MS) return;
             lastPing = now;
             ping(location.origin);
             var entry = '';
             try {
               entry = window.NBA_ENTRY_ORIGIN ? new URL(window.NBA_ENTRY_ORIGIN).origin : '';
             } catch (e) {
               entry = '';
             }
             if (entry && entry !== location.origin) ping(entry);
           }
           ['pointerdown', 'keydown', 'scroll', 'touchstart', 'pointermove'].forEach(function (name) {
             document.addEventListener(name, function () { beat(false); }, { passive: true, capture: true });
           });
           beat(true);
         })();"
      ))
    ),
    page_navbar(
      id = "title_container",
      window_title = "NBA Fantasy",
      title = uiOutput("navbar_title"),
      nav_spacer(),
      nav_panel("Overview", mod_league_overview_ui("league_overview_1")),
      nav_panel("H2H", mod_h2h_ui("h2h_1")),
      nav_panel("Schedule", mod_schedule_table_ui("schedule_table_1")),
      nav_panel("Player Comparison", mod_player_comparison_ui("player_comparison_1")),
      nav_item(actionButton(
        "fty_league_competitor_switch",
        "League",
        icon = icon("right-from-bracket"),
        width = "150px",
        style = "color:#FFF; background-color:#337AB7; border-color:#2E6DA4"
      )),
      theme = core::nba_theme()
    )
  )
}

#' Add external Resources to the Application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )

  tags$head(
    favicon(),
    bundle_resources(
      path = app_sys("app/www"),
      app_title = "league"
    )
    # Add here other external resources
    # for example, you can add shinyalert::useShinyalert()
  )
}
