#' Datasets offered on the Explore tab
#'
#' The values are valid R identifiers because esquisse uses them in the plot
#' code it generates. `model_residuals` avoids shadowing `stats::residuals`.
#' @noRd
explore_dataset_choices <- c(
  "Observed dose groups" = "observed",
  "Fitted curves" = "curves",
  "Residuals" = "model_residuals"
)

#' Data frames behind the Explore tab
#'
#' - `observed`: the standardized dose groups.
#' - `curves`: fitted dose-response curves per model (`estimate`). With a
#'   bootstrap attached there is one row per dose and confidence level, with
#'   `lower`/`upper` bounds and `level` as a factor (widest interval first); otherwise they are `NA`.
#' - `model_residuals`: observed groups with fitted values and deviance
#'   residuals per model.
#' - `substudies` (pooled data only): each experiment's dose groups with its
#'   metadata and the pooled model's fitted probability at that dose, one row
#'   per experiment, dose, and model.
#'
#' @param analysis A `qdr_analysis`.
#' @param components Per-experiment dose groups of pooled data that match the
#'   analysis (see `pool_components()`), or `NULL`.
#' @return A named list of data frames.
#' @noRd
explore_datasets <- function(analysis, components = NULL) {
  fits <- analysis$fits
  models <- names(fits)

  curves <- do.call(
    rbind,
    lapply(models, function(name) {
      fit <- fits[[name]]
      # A bootstrap with too few converged replicates cannot give bands; fall back
      # to the bare curve instead of breaking the whole tab.
      curve <- tryCatch(
        singlehit::prediction_curve(fit, bootstrap = analysis$bootstraps[[name]]),
        error = function(e) singlehit::prediction_curve(fit)
      )
      cbind(model = model_label_ui(name), as.data.frame(curve), stringsAsFactors = FALSE)
    })
  )
  # Widest interval first: ggplot draws later groups on top, so the 99% band must
  # come before the 95% band or it hides it (singlehit's own plots do the same).
  levels <- sort(unique(curves$level), decreasing = TRUE)
  # paste0() on a zero-length vector still returns "%", which would add a stray
  # level to an all-NA column when there is no bootstrap.
  labels <- if (length(levels) > 0L) paste0(format(100 * levels, trim = TRUE), "%") else character()
  curves$level <- factor(curves$level, levels = levels, labels = labels)

  model_residuals <- do.call(
    rbind,
    lapply(models, function(name) {
      cbind(
        model = model_label_ui(name),
        as.data.frame(generics::augment(fits[[name]])),
        stringsAsFactors = FALSE
      )
    })
  )

  out <- list(
    observed = as.data.frame(analysis$data),
    curves = curves,
    model_residuals = model_residuals
  )
  if (!is.null(components)) {
    out$substudies <- do.call(
      rbind,
      lapply(models, function(name) {
        cbind(
          components,
          model = model_label_ui(name),
          fitted = stats::predict(fits[[name]], newdata = components$dose),
          stringsAsFactors = FALSE
        )
      })
    )
  }
  out
}

#' Datasets offered on the Explore tab once a QMRA wiki workbook is loaded
#'
#' The `workbook_` prefix tells the Explore module which source a choice comes
#' from.
#' @noRd
explore_workbook_choices <- c(
  "Workbook dose groups" = "workbook_doses",
  "Workbook preferred-model curves" = "workbook_curves",
  "Workbook experiments" = "workbook_experiments"
)

#' Data frames behind the Explore tab for a QMRA wiki workbook
#'
#' - `workbook_doses`: one row per dose group with counts, with the normalised
#'   metadata and `total` and `response` (the observed proportion, `NA` for a
#'   group with no subjects), named as in the analysed data. Experiments that
#'   report only parameters have no dose groups and are left out.
#' - `workbook_curves`: each experiment's preferred-model curve with its
#'   metadata, so curves can be faceted and coloured like the dose groups.
#' - `workbook_experiments`: one row per experiment.
#'
#' @param rows Output of `read_qmra_workbook()`.
#' @param experiments Output of `library_experiments()` for `rows`.
#' @param curves Output of `library_curves()` for `rows`.
#' @return A named list of data frames.
#' @noRd
explore_workbook_datasets <- function(rows, experiments, curves) {
  doses <- rows[stats::complete.cases(rows[c("dose", "positive", "negative")]), , drop = FALSE]
  # `model` repeats `model_label` and `parameters` is free text: neither is
  # anything to plot.
  doses <- doses[setdiff(names(doses), c("model", "parameters"))]
  doses$total <- doses$positive + doses$negative
  doses$response <- ifelse(doses$total > 0, doses$positive / doses$total, NA_real_)
  rownames(doses) <- NULL

  metadata <- c(
    "experiment_key",
    "experiment_id",
    "pathogen",
    "category",
    "response_type",
    "outcome_group",
    "dose_unit",
    "host_group",
    "route_group",
    "strain",
    "model_label",
    "wiki_pooled"
  )
  matched <- experiments[match(curves$experiment_key, experiments$experiment_key), metadata, drop = FALSE]
  workbook_curves <- cbind(matched, curves[c("dose", "estimate", "source")])
  rownames(workbook_curves) <- NULL

  list(workbook_doses = doses, workbook_curves = workbook_curves, workbook_experiments = experiments)
}

#' Explore dataset choices for what is loaded
#'
#' @param has_substudies Whether the analysed data are pooled and come with
#'   their sub-study observations.
#' @param has_workbook Whether a QMRA wiki workbook is loaded.
#' @param has_analysis Whether to offer the analysis datasets.
#' @noRd
explore_choices <- function(has_substudies, has_workbook = FALSE, has_analysis = TRUE) {
  c(
    if (has_analysis) explore_dataset_choices,
    if (has_analysis && has_substudies) c("Sub-study observations (pooled data)" = "substudies"),
    if (has_workbook) explore_workbook_choices
  )
}

#' Input ids inside esquisse's module, relative to the Explore module
#' @noRd
esquisse_ids <- list(
  aesthetics = "esquisse-geomaes-aes_1-dragvars",
  geom = "esquisse-geomaes-geom_1",
  x_transform = "esquisse-controls-axes-transX"
)

#' What the "Draw confidence bands" button fills in on the Fitted curves data
#' @noRd
bands_preset <- list(
  aesthetics = list(xvar = "dose", yvar = "estimate", ymin = "lower", ymax = "upper", fill = "level", facet = "model"),
  geom = "ribbon",
  x_transform = "log10"
)

#' Does esquisse's reported drag-and-drop mapping contain the given variables?
#'
#' @param target The `target` element of the dragula input value: a list keyed
#'   by slot name.
#' @param wanted Named list: slot name to variable name.
#' @noRd
mapping_matches <- function(target, wanted) {
  all(vapply(
    names(wanted),
    function(slot) {
      identical(as.character(unlist(target[[slot]])), wanted[[slot]])
    },
    logical(1)
  ))
}
