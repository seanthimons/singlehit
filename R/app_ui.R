#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @noRd
app_ui <- function(request) {
  shiny::tagList(
    app_external_resources(),
    # A pulse bar across the top while the server is busy, and spinners on
    # outputs that are recalculating. R is single threaded, so a long fit or a
    # run starting can make the app unresponsive; this says why.
    shiny::useBusyIndicators(),
    bslib::page_navbar(
      id = "main",
      title = "singlehit",
      bslib::nav_panel(
        "Data",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            shiny::tags$img(src = "www/logo.png", alt = "singlehit logo", class = "d-block mx-auto", width = 120),
            mod_upload_ui("upload")
          ),
          mod_upload_table_ui("upload")
        )
      ),
      bslib::nav_panel("Library", mod_library_ui("library")),
      bslib::nav_panel("Pooling", mod_pooling_ui("pooling")),
      bslib::nav_panel(
        "Fit",
        bslib::layout_sidebar(sidebar = bslib::sidebar(mod_fit_ui("fit")), mod_fit_results_ui("fit"))
      ),
      bslib::nav_panel("Compare", mod_compare_ui("compare")),
      bslib::nav_panel("Bootstrap", mod_bootstrap_ui("bootstrap")),
      bslib::nav_panel("Plots", mod_figures_ui("figures")),
      bslib::nav_panel("Explore", mod_explore_ui("explore"))
    )
  )
}

#' Add external resources to the app
#'
#' Serves `inst/app/www` under `www/` and links the favicon and stylesheet.
#'
#' @noRd
app_external_resources <- function() {
  shiny::addResourcePath("www", system.file("app", "www", package = "singlehit"))
  shiny::tags$head(
    shiny::tags$link(rel = "icon", type = "image/x-icon", href = "www/favicon.ico"),
    shiny::tags$link(rel = "stylesheet", type = "text/css", href = "www/custom.css")
  )
}
