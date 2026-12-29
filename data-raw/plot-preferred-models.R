# Run from the package root:
# Rscript data-raw/plot-preferred-models.R workbook.xlsx overview.png [facet-mode] [--outcomes=3]
# facet-mode (optional, one of):
#   --facet-outcome        outcome rows only
#   --facet-group-outcome  outcome rows x pathogen group columns
#   --facet-host-outcome   outcome rows x host columns, coloured by pathogen group
#   --facet-taxa-outcome   outcome rows x bacterial taxa split + other groups
#   --facet-taxa-genus     as above, coloured by genus
# --outcomes=3 uses the original three outcome rows (infection or detection merged); default is four (--outcomes=4).
args <- commandArgs(trailingOnly = TRUE)
modes <- c(
  "--facet-outcome",
  "--facet-group-outcome",
  "--facet-host-outcome",
  "--facet-taxa-outcome",
  "--facet-taxa-genus"
)
three_outcomes <- "--outcomes=3" %in% args
args <- setdiff(args, c("--outcomes=3", "--outcomes=4"))
if (length(args) < 2L || length(args) > 3L || (length(args) == 3L && !args[[3L]] %in% modes)) {
  stop("Usage: workbook.xlsx output.png [", paste(modes, collapse = " | "), "] [--outcomes=3]")
}
mode <- if (length(args) == 3L) args[[3L]] else ""
facet_outcome <- mode == "--facet-outcome"
facet_taxa <- mode %in% c("--facet-taxa-outcome", "--facet-taxa-genus")
color_genus <- mode == "--facet-taxa-genus"
facet_host <- mode == "--facet-host-outcome"
facet_grid <- mode == "--facet-group-outcome" || facet_taxa || facet_host

pkgload::load_all(".", quiet = TRUE)
raw <- readxl::read_excel(args[[1L]], sheet = "raw data", .name_repair = "minimal")
raw$experiment_id <- library_fill_experiment_ids(raw)
key <- paste(raw$experiment_id, raw$pathogen, raw[["Response type"]], raw[["Preferred model"]], sep = "|")
experiments <- split(raw, key)
skipped <- character()
parameter <- function(text, name) {
  pattern <- paste0(name, "[^=]*=\\s*([0-9]+(?:\\.[0-9]+)?(?:[Ee][+-]?[0-9]+)?)")
  match <- regmatches(text, regexec(pattern, text, ignore.case = TRUE, perl = TRUE))[[1L]]
  if (length(match) < 2L) NA_real_ else as.numeric(match[[2L]])
}

curves <- purrr::map_dfr(names(experiments), function(study_key) {
  experiment <- experiments[[study_key]]
  preferred <- tolower(trimws(experiment[["Preferred model"]][[1L]]))
  model <- switch(preferred, "exponential" = "exponential", "beta-poisson" = "beta_poisson", NULL)
  if (is.null(model)) {
    skipped[[study_key]] <<- paste("unsupported model:", preferred)
    return(NULL)
  }

  data <- data.frame(
    dose = suppressWarnings(as.numeric(experiment$Dose)),
    positive = suppressWarnings(as.numeric(experiment$Positive)),
    negative = suppressWarnings(as.numeric(experiment$Negative))
  )
  data <- stats::na.omit(data)
  fit <- tryCatch(fit_dose_response(data, model), error = function(e) e)
  if (inherits(fit, "error") || fit$convergence != 0L) {
    parameters <- experiment[["Optimized parameters"]][[1L]]
    k <- parameter(parameters, "k")
    alpha <- parameter(parameters, "(?:a|α)")
    n50 <- parameter(parameters, "N50")
    median_dose <- if (model == "exponential") log(2) / k else n50
    if (!is.finite(median_dose) || median_dose <= 0 || (model == "beta_poisson" && (!is.finite(alpha) || alpha <= 0))) {
      skipped[[study_key]] <<- "no usable fit or workbook parameters"
      return(NULL)
    }
    # ponytail: parameter-only curves use a 100x ID50 window; use study dose ranges if recovered.
    dose <- exp(seq(log(median_dose / 100), log(median_dose * 100), length.out = 100L))
    estimate <- if (model == "exponential") exponential_response(dose, k) else beta_poisson_response(dose, alpha, n50)
    return(tibble::tibble(
      dose = dose,
      estimate = estimate,
      study_key = study_key,
      pathogen = experiment$pathogen[[1L]],
      group = tools::toTitleCase(tolower(experiment$pathogen_category[[1L]])),
      outcome = experiment[["Response type"]][[1L]],
      host = library_host_group(experiment[["Host type"]][[1L]]),
      source = "Workbook parameters"
    ))
  }

  range <- range(fit$data$dose)
  prediction_curve(fit, points = 100L, dose_range = range) |>
    dplyr::mutate(
      study_key = study_key,
      pathogen = experiment$pathogen[[1L]],
      group = tools::toTitleCase(tolower(experiment$pathogen_category[[1L]])),
      outcome = experiment[["Response type"]][[1L]],
      host = library_host_group(experiment[["Host type"]][[1L]]),
      source = "Refit from counts"
    )
})

if (nrow(curves) == 0L) {
  stop("No preferred models could be plotted.")
}
if (!all(is.finite(curves$estimate))) {
  stop("A curve contains invalid probabilities.")
}
outcome <- tolower(curves$outcome)
curves$outcome_group <- dplyr::case_when(
  grepl("death|mortality|stillbirth", outcome) ~ "Death or mortality",
  grepl("culture|isolation|shedding", outcome) ~ if (three_outcomes) {
    "Infection or detection"
  } else {
    "Detection or shedding"
  },
  grepl("infection|invasion|antibody", outcome) ~ if (three_outcomes) "Infection or detection" else "Infection",
  TRUE ~ "Illness or clinical signs"
)
outcome_levels <- if (three_outcomes) {
  c("Infection or detection", "Illness or clinical signs", "Death or mortality")
} else {
  c("Infection", "Detection or shedding", "Illness or clinical signs", "Death or mortality")
}
curves$outcome_group <- factor(curves$outcome_group, levels = outcome_levels)
curves$genus <- sub("\\s.*$", "", curves$pathogen)
if (facet_taxa) {
  # ponytail: hand-mapped genus -> panel; unmapped bacteria land in "Other bacteria" (swap for NCBI via taxizedb if the list grows).
  taxa <- c(
    Escherichia = "Enterobacterales",
    Salmonella = "Enterobacterales",
    Shigella = "Enterobacterales",
    Yersinia = "Enterobacterales",
    Vibrio = "Other Gammaproteobacteria",
    Pseudomonas = "Other Gammaproteobacteria",
    Legionella = "Other Gammaproteobacteria",
    Coxiella = "Other Gammaproteobacteria",
    Francisella = "Other Gammaproteobacteria",
    Rickettsia = "Other Proteobacteria",
    Burkholderia = "Other Proteobacteria",
    Campylobacter = "Other Proteobacteria",
    Bacillus = "Firmicutes",
    Listeria = "Firmicutes",
    Staphylococcus = "Firmicutes",
    Mycobacterium = "Actinobacteria"
  )
  panel <- unname(taxa[curves$genus])
  panel[is.na(panel) & curves$group == "Bacteria"] <- "Other bacteria"
  curves$group <- ifelse(is.na(panel), curves$group, panel)
}
groups <- sort(unique(curves$group))
colors <- c(Bacteria = "#C65D00", Virus = "#0066A1", Protozoa = "#008C6A", Prion = "#6A1B9A")
if (facet_taxa) {
  colors <- c(
    Enterobacterales = "#C65D00",
    "Other Gammaproteobacteria" = "#E69F00",
    "Other Proteobacteria" = "#9C4A1A",
    Firmicutes = "#7A3B00",
    Actinobacteria = "#D55E8A",
    "Other bacteria" = "#999999",
    Virus = "#0066A1",
    Protozoa = "#008C6A",
    Prion = "#6A1B9A"
  )
}
counts <- table(curves$group[!duplicated(curves$study_key)])
labels <- paste0(groups, " (", counts[groups], ")")
names(labels) <- groups

plot <- ggplot2::ggplot(
  curves,
  ggplot2::aes(
    x = .data$dose,
    y = .data$estimate,
    group = .data$study_key,
    color = .data[[if (color_genus) "genus" else "group"]]
  )
) +
  ggplot2::geom_line(alpha = 0.55, linewidth = 0.55) +
  (if (color_genus) {
    ggplot2::scale_color_hue()
  } else {
    ggplot2::scale_color_manual(values = colors, breaks = groups, labels = labels)
  }) +
  ggplot2::guides(color = ggplot2::guide_legend(override.aes = list(alpha = 1))) +
  ggplot2::scale_x_log10(labels = scales::label_log(base = 10)) +
  ggplot2::scale_y_continuous(limits = c(0, 1)) +
  ggplot2::labs(
    title = "Preferred dose-response models across pathogens",
    subtitle = sprintf(
      "%d experiments with preferred exponential or beta-Poisson models",
      length(unique(curves$study_key))
    ),
    x = "Recorded dose (log10 scale; study-specific units)",
    y = "Probability of reported outcome",
    color = if (color_genus) "Genus" else "Pathogen group",
    caption = "Curves use observed dose ranges where available; otherwise 0.01–100 × ID50. Dose units and outcomes vary."
  ) +
  ggplot2::theme_minimal(base_size = 11)
if (facet_outcome) {
  plot <- plot + ggplot2::facet_wrap(ggplot2::vars(.data$outcome_group), ncol = 1)
}
if (facet_grid) {
  plot <- plot +
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data$outcome_group),
      cols = ggplot2::vars(.data[[if (facet_host) "host" else "group"]]),
      labeller = ggplot2::labeller(group = ggplot2::label_wrap_gen(14))
    )
}

ggplot2::ggsave(
  args[[2L]],
  plot,
  width = if (facet_taxa) {
    15
  } else if (facet_grid) {
    12
  } else {
    10
  },
  height = if (facet_grid) {
    3.5 * length(outcome_levels)
  } else if (facet_outcome) {
    2.75 * length(outcome_levels)
  } else {
    6
  },
  dpi = 160
)
cat(sprintf("Plotted %d of %d experiments.\n", length(unique(curves$study_key)), length(experiments)))
print(table(curves$source[!duplicated(curves$study_key)]))
print(table(curves$outcome_group[!duplicated(curves$study_key)]))
if (length(skipped)) {
  print(table(skipped))
}
