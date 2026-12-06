# Run the app against the source in this checkout, so edits are picked up on
# every run without reinstalling. Run from the repository root:
#
#   source("dev/run_app.R")   # or: Rscript dev/run_app.R
#
# export_all = FALSE matches an installed package: only exported functions are
# visible at the console.
options(shiny.port = httpuv::randomPort())
pkgload::load_all(".", export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
# run_app() only builds the app object. Calling runApp() on it launches the app
# however this file is run: source() does not print the returned object, so a
# bare run_app() would silently do nothing.
shiny::runApp(run_app())
