#' Compare module UI
#'
#' @param id Module id.
#' @noRd
mod_compare_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::uiOutput(ns("empty")),
    shiny::uiOutput(ns("decision"))
  )
}

#' Compare module server
#'
#' Shows the primary model decision (absolute fit plus the chi-squared deviance
#' comparison) first, then the experimental consensus vote.
#'
#' @param id Module id.
#' @param analysis Reactive returning a `qdr_analysis`, or `NULL`.
#' @noRd
mod_compare_server <- function(id, analysis) {
  shiny::moduleServer(id, function(input, output, session) {
    output$empty <- shiny::renderUI({
      if (is.null(analysis())) {
        shiny::p(class = "text-muted", "Run the analysis on the Fit tab to see the model comparison.")
      }
    })

    output$decision <- shiny::renderUI({
      shiny::req(analysis())
      headline <- headline_decision(analysis()$assessment)
      ns <- session$ns
      shiny::tagList(
        shiny::div(
          class = paste("alert", if (headline$status == "recommended") "alert-success" else "alert-warning"),
          if (headline$status == "recommended") {
            shiny::tags$strong(paste0("Recommended model: ", headline$model, ". "))
          },
          headline$text
        ),
        bslib::card(
          bslib::card_header("Model assessment"),
          shiny::tableOutput(ns("assessment")),
          shiny::uiOutput(ns("assessment_note"))
        ),
        bslib::card(
          bslib::card_header("Consensus selection ", shiny::span(class = "badge text-bg-warning", "Experimental")),
          shiny::uiOutput(ns("consensus_text")),
          shiny::tableOutput(ns("consensus"))
        )
      )
    })

    output$assessment <- shiny::renderTable(assessment_table(analysis()$assessment))
    output$assessment_note <- shiny::renderUI({
      note <- assessment_note(analysis()$assessment)
      if (!is.null(note)) {
        shiny::p(class = "text-muted small", note)
      }
    })

    consensus <- shiny::reactive({
      tryCatch(singlehit::consensus_model_decision(analysis()), error = function(e) NULL)
    })
    output$consensus_text <- shiny::renderUI({
      if (is.null(consensus())) {
        return(shiny::p(class = "text-muted", "A consensus vote needs at least two models."))
      }
      shiny::p(class = "text-muted", consensus()$conclusion[[1L]])
    })
    output$consensus <- shiny::renderTable({
      shiny::req(consensus())
      consensus_table(consensus())
    })
  })
}
