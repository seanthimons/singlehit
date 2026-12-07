#' Explore module UI
#'
#' Hosts esquisse so plots can be built by dragging variables onto aesthetics.
#' plotly is required by run_app()'s install check so esquisse finds it: without
#' it esquisse prints a failed requireNamespace() message at startup and shows a
#' "Use {plotly}" switch that does nothing. With it the switch gives hover and
#' zoom on the plots.
#' The header keeps only "show data": importing replaces the validated data,
#' the close button would stop the whole app, the editing buttons change a local
#' copy that the next analysis silently discards, and opening Settings resets
#' the aesthetics list this module sets.
#'
#' @param id Module id.
#' @noRd
mod_explore_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::conditionalPanel(
      "output.has_data != 'yes'",
      ns = ns,
      shiny::p(
        class = "text-muted",
        "Run the analysis on the Fit tab, or load a QMRA wiki workbook on the Data tab, to explore the data."
      )
    ),
    shiny::conditionalPanel(
      "output.has_data == 'yes'",
      ns = ns,
      shiny::div(
        class = "mb-3",
        shiny::div(
          class = "d-flex flex-wrap align-items-end gap-3 mb-2",
          shiny::selectInput(ns("dataset"), "Data to explore", choices = explore_dataset_choices, width = "320px"),
          shiny::conditionalPanel(
            "output.has_bands == 'yes'",
            ns = ns,
            shiny::actionButton(
              ns("bands_preset"),
              "Draw confidence bands",
              icon = shiny::icon("chart-area"),
              class = "btn-outline-primary mb-3"
            )
          )
        ),
        shiny::p(
          class = "text-muted small mb-0",
          paste(
            "Drag variables onto the slots to build a plot. For a log dose axis, open Axes and set the X-axis",
            "transform to log10. Confidence bands (Fitted curves, once a bootstrap has been run): use the Draw",
            "confidence bands button, or map lower to ymin and upper to ymax, choose the Ribbon geometry, and split",
            "by model and level, for example facet by model and fill by level."
          )
        ),
        shiny::p(
          class = "text-muted small mb-0",
          paste(
            "Once a QMRA wiki workbook is loaded, its dose groups, preferred-model curves, and experiments can be",
            "explored too, for example faceted by pathogen or host. Map experiment_key to group so each experiment",
            "gets its own curve, and facet or filter by dose_unit: dose units differ between studies."
          )
        )
      ),
      # container = NULL: esquisse's default container injects a global
      # `html, body { overflow: visible !important }` rule that would leak into
      # the other tabs. `flex: 0 0 auto` stops the fillable navbar page from
      # shrinking this wrapper below esquisse's 400px plot minimum, which would
      # let its control bar cover the bottom of the plot.
      shiny::div(
        style = "height: 700px; flex: 0 0 auto;",
        esquisse::esquisse_ui(
          ns("esquisse"),
          header = esquisse::esquisse_header(
            import_data = FALSE,
            update_variable = FALSE,
            create_column = FALSE,
            cut_variable = FALSE,
            update_factor = FALSE,
            settings = FALSE,
            close = FALSE
          ),
          container = NULL
        )
      )
    )
  )
}

#' Explore module server
#'
#' @param id Module id.
#' @param analysis Reactive returning a `qdr_analysis`, or `NULL`.
#' @param components Reactive returning the per-experiment dose groups of
#'   pooled data, or `NULL`. Used only when they add up to the analysed data.
#' @param workbook `NULL`, or a list of reactives for the QMRA wiki workbook:
#'   `rows` (from `read_qmra_workbook()`, `NULL` until one is loaded), and the
#'   Library tab's `experiments` and `curves` built from them.
#' @return A reactive returning the data frame being explored.
#' @noRd
mod_explore_server <- function(id, analysis, components = shiny::reactive(NULL), workbook = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    # Judged on the rows alone: the Library tables are only built when a
    # workbook dataset is explored.
    has_workbook <- shiny::reactive(!is.null(workbook) && !is.null(workbook$rows()))
    output$has_data <- shiny::renderText(if (is.null(analysis()) && !has_workbook()) "no" else "yes")
    shiny::outputOptions(output, "has_data", suspendWhenHidden = FALSE)

    matched_components <- shiny::reactive({
      if (!is.null(analysis()) && components_match(components(), analysis()$data)) components()
    })
    analysis_datasets <- shiny::reactive({
      if (!is.null(analysis())) explore_datasets(analysis(), matched_components())
    })
    workbook_datasets <- shiny::reactive({
      if (has_workbook()) explore_workbook_datasets(workbook$rows(), workbook$experiments(), workbook$curves())
    })

    # Offer what is loaded, keeping the selection while it is still offered and
    # falling back to the first choice otherwise. With nothing loaded the panel
    # is hidden; keep the analysis choices the UI starts with.
    # A reactiveVal ignores a set to the same value, so re-running the analysis
    # does not touch the dataset input (which would upset a pending preset).
    # The update is registered before the observer that sets `offered`, so a
    # value set in the first flush still reaches the input.
    offered <- shiny::reactiveVal(explore_dataset_choices)
    shiny::observeEvent(
      offered(),
      {
        selected <- shiny::isolate(input$dataset)
        if (is.null(selected) || !selected %in% offered()) {
          selected <- offered()[[1L]]
        }
        shiny::updateSelectInput(session, "dataset", choices = offered(), selected = selected)
      },
      ignoreInit = TRUE
    )
    shiny::observe({
      has_analysis <- !is.null(analysis())
      offered(explore_choices(!is.null(matched_components()), has_workbook(), has_analysis || !has_workbook()))
    })
    # Judged on the data, not on whether a bootstrap is attached: a bootstrap
    # with too few converged replicates gives bare curves with no bands to draw.
    output$has_bands <- shiny::renderText({
      has_bands <- !is.null(analysis()) && any(!is.na(analysis_datasets()$curves$lower))
      if (has_bands) "yes" else "no"
    })
    shiny::outputOptions(output, "has_bands", suspendWhenHidden = FALSE)
    # Read only the source the chosen dataset comes from, so a re-run analysis
    # or a finished bootstrap does not hand esquisse new data (and reset the
    # plot) while a workbook dataset is being explored, and the reverse.
    dataset <- shiny::reactive({
      shiny::req(input$dataset)
      source <- if (input$dataset %in% explore_workbook_choices) workbook_datasets() else analysis_datasets()
      shiny::req(input$dataset %in% names(source))
      source[[input$dataset]]
    })

    # ymin/ymax are not esquisse defaults but are what enables its ribbon geom.
    esquisse::esquisse_server(
      "esquisse",
      data_rv = dataset,
      name = shiny::reactive(if (is.null(input$dataset)) "data" else input$dataset),
      default_aes = c("color", "fill", "size", "group", "facet", "ymin", "ymax"),
      import_from = NULL
    )

    # Pre-fill esquisse's slots. Its drag-and-drop, geometry and axis pickers are
    # ordinary shiny inputs, so they can be driven with their public update
    # functions, but each step has to wait for esquisse to react to the one before
    # it: choosing the dataset rebuilds the variable list, and every change to the
    # mapping makes esquisse re-pick the geometry. `preset` records which step is
    # being waited for. Messages go out from onFlushed() so they follow whatever
    # esquisse sent in the same flush.
    preset <- shiny::reactiveVal(NULL)
    reported_mapping <- shiny::reactive(input[[esquisse_ids$aesthetics]]$target)

    set_geometry_and_axis <- function() {
      preset(NULL)
      session$onFlushed(
        function() {
          esquisse::updateDropInput(session, esquisse_ids$geom, selected = bands_preset$geom)
          shiny::updateSelectizeInput(session, esquisse_ids$x_transform, selected = bands_preset$x_transform)
        },
        once = TRUE
      )
    }
    set_aesthetics <- function() {
      if (mapping_matches(reported_mapping(), bands_preset$aesthetics)) {
        return(set_geometry_and_axis())
      }
      preset("aesthetics")
      session$onFlushed(
        function() {
          esquisse::updateDragulaInput(session, esquisse_ids$aesthetics, selected = bands_preset$aesthetics)
        },
        once = TRUE
      )
    }

    shiny::observeEvent(input$bands_preset, {
      if (identical(input$dataset, "curves")) {
        set_aesthetics()
      } else {
        preset("data")
        shiny::updateSelectInput(session, "dataset", selected = "curves")
      }
    })
    # Drop a pending preset whose conditions no longer hold, so it cannot fire
    # later when the user happens to build the same mapping by hand.
    shiny::observeEvent(analysis(), preset(NULL), ignoreInit = TRUE)
    shiny::observeEvent(input$dataset, if (!identical(input$dataset, "curves")) preset(NULL))
    shiny::observeEvent(dataset(), {
      if (identical(preset(), "data") && identical(input$dataset, "curves")) set_aesthetics()
    })
    shiny::observeEvent(reported_mapping(), {
      # The dataset change also reports its own (stale) mapping first; only act
      # once esquisse reports the mapping that was sent.
      if (identical(preset(), "aesthetics") && mapping_matches(reported_mapping(), bands_preset$aesthetics)) {
        set_geometry_and_axis()
      }
    })

    dataset
  })
}
