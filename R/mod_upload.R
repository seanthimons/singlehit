#' Upload module UI
#'
#' Sidebar inputs for choosing a delimited file, the QMRA wiki workbook, or the
#' bundled examples, with an optional column-mapping panel.
#'
#' @param id Module id.
#' @noRd
mod_upload_ui <- function(id) {
  ns <- shiny::NS(id)
  auto <- c("Auto-detect" = "")
  shiny::tagList(
    shiny::fileInput(
      ns("file"),
      "Dose-response file or QMRA wiki workbook",
      accept = c(".csv", ".tsv", ".txt", ".xlsx")
    ),
    shiny::p(
      class = "text-muted small",
      "A delimited file is one experiment and goes straight to Fit. An .xlsx workbook is browsed on the Library tab,",
      "where you choose an experiment to send here."
    ),
    shiny::actionButton(ns("example"), "Use Ward rotavirus example data"),
    shiny::p(class = "text-muted small mt-1", "Ward et al. (1986) human rotavirus challenge study."),
    shiny::actionButton(ns("sample_workbook"), "Use QMRA wiki sample workbook"),
    shiny::p(
      class = "text-muted small mt-1",
      "18 experiments cut down from the QMRA wiki workbook, for demos and testing. Data compiled from the ",
      shiny::a("QMRA wiki", href = "https://qmrawiki.org", target = "_blank"),
      "; see each row's reference."
    ),
    bslib::accordion(
      id = ns("mapping_panel"),
      open = FALSE,
      class = "mt-3",
      bslib::accordion_panel(
        "Column mapping (optional)",
        shiny::p(
          class = "text-muted small",
          "Only needed when a delimited file's column names are not recognized automatically."
        ),
        shiny::selectInput(ns("dose"), "Dose column", choices = auto),
        shiny::selectInput(ns("positive"), "Positive-response column", choices = auto),
        shiny::selectInput(ns("negative"), "Negative-response column", choices = auto)
      )
    )
  )
}

#' Upload module table UI
#'
#' Main-panel output showing the loaded workbook, then the standardized data
#' or the import error.
#'
#' @param id Module id.
#' @noRd
mod_upload_table_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("workbook_status")),
    shiny::uiOutput(ns("error")),
    shiny::uiOutput(ns("origin")),
    shiny::uiOutput(ns("summary")),
    shiny::tableOutput(ns("table"))
  )
}

#' Upload module server
#'
#' Holds two independent things: the current dataset, which Fit analyses, and
#' the QMRA wiki workbook, which the Library tab explores. A delimited file is
#' read with [singlehit::read_dose_response()] and a data frame sent from the
#' Library tab with [singlehit::as_dose_response()]; both standardize and
#' validate the grouped counts. An `.xlsx` file is read as a workbook with
#' `read_qmra_workbook()` and leaves the current dataset alone.
#'
#' @param id Module id.
#' @param incoming Reactive returning `NULL` or a list with `data` (a data frame
#'   of dose groups), `label` (where it came from), optionally `source` and
#'   `components` (per-experiment dose groups for pooled data), and `sent` (a
#'   counter, so sending the same experiment again reloads it).
#' @return A list of reactives: `data`, the standardized data or `NULL`;
#'   `workbook`, the workbook rows or `NULL`; `workbook_name`, where it came
#'   from; `components`, the per-experiment dose groups that came with pooled
#'   data from the Pooling tab, or `NULL`; and `workbook_loaded`, a counter
#'   that changes each time a workbook loads successfully.
#' @noRd
mod_upload_server <- function(id, incoming = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    fields <- c("dose", "positive", "negative")
    no_mapping <- list(dose = NULL, positive = NULL, negative = NULL)
    # list(path, label) for a file, or list(data, label) sent from the Library tab.
    loaded <- shiny::reactiveVal(NULL)
    mapping <- shiny::reactiveVal(no_mapping)
    # A failed workbook read keeps the previous workbook and reports the error.
    workbook <- shiny::reactiveVal(NULL)
    workbook_name <- shiny::reactiveVal(NULL)
    workbook_error <- shiny::reactiveVal(NULL)
    workbook_loaded <- shiny::reactiveVal(0L)

    load_workbook <- function(path, name) {
      rows <- tryCatch(read_qmra_workbook(path), error = function(e) e)
      if (inherits(rows, "error")) {
        workbook_error(sprintf("Could not read %s: %s", name, conditionMessage(rows)))
        return(invisible())
      }
      workbook_error(NULL)
      workbook(rows)
      workbook_name(name)
      workbook_loaded(workbook_loaded() + 1L)
    }

    # A new source starts from auto-detection. The mapping is reset here, in the
    # same step as the source, so the new data are never parsed with the
    # previous source's column choices.
    load_source <- function(value) {
      # A failed workbook read is stale once something else loads.
      workbook_error(NULL)
      mapping(no_mapping)
      for (field in fields) {
        shiny::updateSelectInput(session, field, selected = "")
      }
      loaded(value)
    }

    shiny::observeEvent(input$file, {
      name <- input$file$name
      if (is.null(name)) {
        name <- basename(input$file$datapath)
      }
      if (tolower(tools::file_ext(name)) == "xlsx") {
        load_workbook(input$file$datapath, name)
      } else {
        load_source(list(path = input$file$datapath, label = name))
      }
    })
    shiny::observeEvent(
      input$example,
      load_source(list(
        path = system.file("extdata", "Ward_rotavirus.txt", package = "singlehit"),
        label = "Ward rotavirus example data"
      ))
    )
    shiny::observeEvent(
      input$sample_workbook,
      load_workbook(
        system.file("extdata", "qmra-wiki-sample.xlsx", package = "singlehit"),
        "the QMRA wiki sample workbook"
      )
    )
    shiny::observeEvent(incoming(), {
      sent <- incoming()
      from <- if (is.null(sent$source)) "Library tab" else sent$source
      load_source(list(
        data = sent$data,
        label = paste0(sent$label, " (from the ", from, ")"),
        components = sent$components
      ))
    })

    # Same reader settings as singlehit::read_dose_response(), so the offered
    # names match what the real read sees.
    columns <- shiny::reactive({
      shiny::req(loaded())
      if (!is.null(loaded()$data)) {
        return(names(loaded()$data))
      }
      tryCatch(
        names(readr::read_delim(loaded()$path, n_max = 0L, show_col_types = FALSE, progress = FALSE, trim_ws = TRUE)),
        error = function(e) character()
      )
    })

    shiny::observeEvent(columns(), {
      named <- columns()
      names(named) <- named
      choices <- c("Auto-detect" = "", named)
      for (field in fields) {
        shiny::updateSelectInput(session, field, choices = choices, selected = "")
      }
    })

    shiny::observeEvent(list(input$dose, input$positive, input$negative), {
      pick <- function(value) if (is.null(value) || !nzchar(value)) NULL else value
      mapping(list(dose = pick(input$dose), positive = pick(input$positive), negative = pick(input$negative)))
    })

    parsed <- shiny::reactive({
      shiny::req(loaded())
      chosen <- mapping()
      read <- if (!is.null(loaded()$data)) {
        function() singlehit::as_dose_response(loaded()$data, chosen$dose, chosen$positive, chosen$negative)
      } else {
        function() {
          singlehit::read_dose_response(
            loaded()$path,
            dose = chosen$dose,
            positive = chosen$positive,
            negative = chosen$negative
          )
        }
      }
      tryCatch(read(), error = function(e) e)
    })

    output$origin <- shiny::renderUI({
      shiny::req(loaded())
      shiny::h6(class = "mt-2", "Current dataset: ", loaded()$label)
    })

    output$workbook_status <- shiny::renderUI({
      shiny::tagList(
        if (!is.null(workbook_error())) shiny::div(class = "alert alert-danger", workbook_error()),
        if (!is.null(workbook())) {
          shiny::div(
            class = "alert alert-info py-2",
            sprintf(
              "Workbook loaded: %d experiments from %s. Explore them and pick one to analyse on the Library tab.",
              length(unique(workbook()$experiment_key)),
              workbook_name()
            )
          )
        }
      )
    })

    output$error <- shiny::renderUI({
      if (inherits(parsed(), "error")) {
        shiny::div(class = "alert alert-danger", conditionMessage(parsed()))
      }
    })
    output$summary <- shiny::renderUI({
      shiny::req(!inherits(parsed(), "error"))
      data <- parsed()
      shiny::p(class = "text-muted", sprintf("%d dose groups, %d subjects in total.", nrow(data), sum(data$total)))
    })
    output$table <- shiny::renderTable({
      shiny::req(!inherits(parsed(), "error"))
      data_preview(parsed())
    })

    list(
      data = shiny::reactive(if (inherits(parsed(), "error")) NULL else parsed()),
      workbook = shiny::reactive(workbook()),
      workbook_name = shiny::reactive(workbook_name()),
      components = shiny::reactive(loaded()$components),
      workbook_loaded = shiny::reactive(workbook_loaded())
    )
  })
}
