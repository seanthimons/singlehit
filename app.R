# Deployment entry point (Posit Connect Cloud, Posit Connect, shinyapps.io,
# Shiny Server). It loads singlehit from this checkout, so deploy from the
# repository root.
#
# Posit Connect Cloud deploys from GitHub and installs the R version and
# packages recorded in manifest.json. Regenerate that file whenever a dependency
# changes or a file under R/, inst/, or data/ is added or removed. Run this from
# a clean checkout, because local-only files (QMRA wiki workbooks) would
# otherwise be listed in the manifest:
#   rsconnect::writeManifest(appPrimaryDoc = "app.R", appMode = "shiny")
# .rscignore keeps development files and their dependencies out of the
# manifest. Deploying from your machine with rsconnect::deployApp() also honours
# .rscignore, but uploads any untracked local-only files.

# A hosted container can report the host's cores rather than its own, so cap
# the bootstrap workers unless the deployment sets its own number.
if (is.null(getOption("singlehit.app_workers"))) {
  options(singlehit.app_workers = 2L)
}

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
