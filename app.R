# Deployment entry point (shinyapps.io, Posit Connect, Shiny Server). Deploy
# from the repository root; it loads singlehit from this checkout. Deployment
# uploads every file in the folder, ignoring .gitignore, so move local-only files
# (QMRA wiki workbooks, dev/logo/) out or list them in an .rscignore first.

# The app's packages are Suggests in DESCRIPTION, which deployment tools skip
# when they collect dependencies. Naming them here makes them part of the
# bundle; this block never runs.
if (FALSE) {
  library(bslib)
  library(esquisse)
  library(mirai)
  library(plotly)
  library(readxl)
  library(shiny)
}

pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
# Shiny uses the last value in this file as the app.
run_app()
