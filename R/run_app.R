#' Run the singlehit Shiny app
#'
#' Opens a point-and-click interface to the same analysis in your web browser:
#' load data or browse the QMRA wiki library, fit and compare models, bootstrap
#' confidence intervals, and plot the curves.
#'
#' The app needs a few packages that a console-only analysis does not (shiny,
#' bslib, plotly, esquisse, readxl, and mirai). If any are missing or outdated,
#' `run_app()` offers to install them.
#'
#' Bootstraps run on a shared pool of background workers, by default 75% of the
#' physical cores and at most 8. Set `options(singlehit.app_workers = n)` before
#' starting the app to choose another number.
#'
#' @inheritParams shiny::shinyApp
#' @return A Shiny app object. Printing it, as happens when you call
#'   `run_app()` at the console, starts the app; from a script, use
#'   `shiny::runApp(run_app())`.
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
#' @export
run_app <- function(
  onStart = NULL,
  options = list(),
  enableBookmarking = NULL,
  uiPattern = "/"
) {
  rlang::check_installed(
    c("shiny", "bslib", "plotly", "esquisse", "readxl", "mirai"),
    reason = "to run the singlehit app.",
    version = c(NA, NA, NA, "2.1.0", NA, "2.5.0")
  )
  user_on_start <- onStart
  shiny::shinyApp(
    ui = app_ui,
    server = app_server,
    # The bootstrap workers start lazily on the first run, so a deployment that
    # never bootstraps never claims them; this only makes sure they stop with
    # the app.
    onStart = function() {
      shiny::onStop(stop_bootstrap_workers)
      if (is.function(user_on_start)) {
        user_on_start()
      }
    },
    options = options,
    enableBookmarking = enableBookmarking,
    uiPattern = uiPattern
  )
}
