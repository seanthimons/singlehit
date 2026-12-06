# This file's presence stops shiny::runApp() from sourcing every file in R/ into
# the global environment when app.R starts the app, since app.R loads the whole
# package with pkgload::load_all(). R skips files whose names start with "_", so
# the package never loads this one.
