#' Fit pooled dose-response models to several datasets
#'
#' Fits each requested model once to the stacked dose groups of several
#' datasets, the pooled fit that [poolability_test()] compares against separate
#' fits. Rows are stacked, not merged, so a dose shared by two datasets remains
#' two binomial observations.
#'
#' @inheritParams poolability_test
#'
#' @return A `qdr_model_set` with one `qdr_fit` per model. Each fit's `data` holds
#'   the stacked rows, and the set carries them as its `data` attribute. Use
#'   [bootstrap_dose_response_models()] to bootstrap the pooled fits; refits
#'   resample the stacked rows and do not merge shared doses. Use
#'   [plot_dose_response()] with a fit and its bootstrap to draw bands, because a
#'   pooled fit is not a `qdr_analysis`.
#' @details The datasets are not tested for poolability here; run
#'   [poolability_test()] first. Datasets that carry `dose_unit` metadata must
#'   share one unit (see [poolability_test()]); host and endpoint are not
#'   checked. Single-dataset input is allowed and fits that dataset alone.
#' @examples
#' path <- system.file("extdata", "pooling-example.csv", package = "singlehit")
#' raw <- readr::read_csv(path, show_col_types = FALSE)
#' trials <- split(raw, raw$study_id)
#' pooled <- fit_pooled_dose_response(trials[c("A", "B")], models = "exponential")
#' pooled$exponential
#' nrow(pooled$exponential$data)
#' @export
fit_pooled_dose_response <- function(datasets, models = c("exponential", "beta_poisson")) {
  standardized <- standardize_datasets(datasets)
  models <- validate_model_set(models)
  stacked <- dplyr::bind_rows(standardized)
  fits <- stats::setNames(lapply(models, function(model) fit_core(stacked, model)), models)
  structure(fits, class = c("qdr_model_set", "list"), data = stacked)
}

#' Test whether dose-response datasets are statistically poolable
#'
#' Runs the poolability likelihood-ratio test (Haas, Rose & Gerba): for each
#' model, fit every dataset separately (unpooled) and the stacked combination
#' (pooled), then compare the deviance difference to a chi-squared distribution.
#' Datasets are poolable when the pooled model does not fit significantly worse
#' than the separate models, i.e. one shared parameter set is adequate.
#'
#' Datasets are combined by stacking their rows (each dataset's dose groups are
#' kept as separate binomial observations); they are not aggregated, so repeated
#' doses across datasets are preserved.
#'
#' @param datasets A named list of dose-response data frames (accepted by
#'   [as_dose_response()]) or already-standardized tibbles. Unnamed elements are
#'   named `dataset_1`, `dataset_2`, and so on.
#' @param models Character vector of models, a subset of `"exponential"`,
#'   `"beta_poisson"`, and `"exact_beta_poisson"`.
#' @param alpha Significance level for the chi-squared test.
#'
#' @return A tibble with one row per model: `model`, `n_datasets`,
#'   `deviance_pooled`, `deviance_unpooled`, `lrt_statistic`, `df`,
#'   `chi_square_critical`, `p_value`, `poolable`, `converged`, and a
#'   human-readable `conclusion`.
#' @details Doses are only comparable within one unit, so `dose_unit` is
#' enforced: when any dataset carries a `dose_unit` column, every dataset must
#' carry one and all must name the same unit, compared without regard to case
#' or surrounding spaces ("CFU" and "cfu" match; "CFU" and "log10 CFU" do
#' not). Otherwise an error names each dataset's unit. Within one dataset,
#' [as_dose_response()] requires a single exact value. Datasets without a
#' `dose_unit` column are not checked. Hosts and endpoints are not enforced;
#' check that they match before testing.
#' `poolable = TRUE` means the test did not detect a significantly worse pooled
#' fit at `alpha`; it does not prove equivalence or adequate absolute fit.
#' Inspect `converged` before interpreting the result.
#' @examples
#' path <- system.file("extdata", "pooling-example.csv", package = "singlehit")
#' raw <- readr::read_csv(path, show_col_types = FALSE)
#' trials <- split(raw, raw$study_id)
#' result <- poolability_test(trials[c("A", "B")])
#' result[c("model", "p_value", "poolable", "converged", "conclusion")]
#' # A and B pass under both models. This test covers only the supplied set.
#' @export
poolability_test <- function(datasets, models = c("exponential", "beta_poisson"), alpha = 0.05) {
  standardized <- standardize_datasets(datasets)
  if (length(standardized) < 2L) {
    stop("`datasets` must contain at least two datasets to test for pooling.", call. = FALSE)
  }
  models <- validate_model_set(models)
  validate_alpha(alpha)
  pool_test_rows(fit_cache(standardized), seq_along(standardized), models, alpha)
}

# The poolability test for the datasets at positions `idx`, drawing fits from a
# shared `fit_cache()` so callers testing many subsets fit each one once.
pool_test_rows <- function(fit, idx, models, alpha) {
  m <- length(idx)
  result <- purrr::map_dfr(models, function(model) {
    k <- length(model_parameters(model))
    fits <- lapply(idx, function(i) fit(model, i))
    pooled <- fit(model, idx)
    deviance_unpooled <- sum(vapply(fits, function(fit) fit$deviance, numeric(1)))
    lrt <- max(pooled$deviance - deviance_unpooled, 0)
    df <- k * (m - 1L)
    critical <- stats::qchisq(1 - alpha, df = df)
    poolable <- lrt < critical
    converged <- pooled$convergence == 0L &&
      all(vapply(fits, function(fit) fit$convergence == 0L, logical(1)))
    tibble::tibble(
      model = model,
      n_datasets = m,
      deviance_pooled = pooled$deviance,
      deviance_unpooled = deviance_unpooled,
      lrt_statistic = lrt,
      df = df,
      chi_square_critical = critical,
      p_value = stats::pchisq(lrt, df = df, lower.tail = FALSE),
      poolable = poolable,
      converged = converged,
      conclusion = pool_conclusion(model, poolable)
    )
  })

  if (!all(result$converged)) {
    warning(
      sprintf(
        "Some model fits did not converge; poolability may be unreliable: %s.",
        paste(vapply(result$model[!result$converged], model_label, character(1)), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  result
}

#' Report poolability for every combination of datasets
#'
#' Tests every subset containing at least two datasets, separately for each
#' model. For three datasets A, B, and C, reports A+B, A+C, B+C, and A+B+C.
#' Singletons need no pooling test. Results describe candidate combinations;
#' overlapping combinations are allowed and no final grouping is selected.
#' These are exploratory, unadjusted tests. A passing test does not establish
#' equivalence, and results with `converged = FALSE` may be unreliable.
#'
#' @inheritParams poolability_test
#' @param max_datasets Maximum collection size, default six. The number of
#'   combinations grows exponentially (`2^n - n - 1`).
#' @return A tibble with `combination` (a readable label), `datasets` (a list
#'   column of exact dataset names), and all columns from [poolability_test()].
#'   Each row describes one combination under one model.
#' @details A passing pair need not remain poolable after another dataset is
#' added. Inspect the row for the complete combination you intend to pool.
#' Datasets must share one `dose_unit` when they carry one, as in
#' [poolability_test()]; hosts and endpoints are not checked.
#' Use [group_datasets()] to choose non-overlapping groups from these trials.
#' @examples
#' path <- system.file("extdata", "pooling-example.csv", package = "singlehit")
#' raw <- readr::read_csv(path, show_col_types = FALSE)
#' trials <- split(raw, raw$study_id)
#' report <- poolability_combinations(trials)
#' report[c("combination", "model", "p_value", "poolable", "converged")]
#' # A+B passes; A+C, B+C, and A+B+C fail under both models.
#' # Keep C separate when considering A and B for pooling.
#' @export
poolability_combinations <- function(
  datasets,
  models = c("exponential", "beta_poisson"),
  alpha = 0.05,
  max_datasets = 6L
) {
  standardized <- standardize_datasets(datasets)
  n <- length(standardized)
  if (
    !is.numeric(max_datasets) ||
      length(max_datasets) != 1L ||
      !is.finite(max_datasets) ||
      max_datasets < 2 ||
      max_datasets != floor(max_datasets)
  ) {
    stop("`max_datasets` must be a whole number of at least two.", call. = FALSE)
  }
  if (n < 2L || n > max_datasets) {
    stop(
      sprintf("Combination reporting requires between two and %d datasets (got %d).", max_datasets, n),
      call. = FALSE
    )
  }
  models <- validate_model_set(models)
  validate_alpha(alpha)
  subsets <- unlist(lapply(2:n, function(size) utils::combn(n, size, simplify = FALSE)), recursive = FALSE)
  fit <- fit_cache(standardized)
  purrr::map_dfr(subsets, function(idx) {
    labels <- names(standardized)[idx]
    result <- pool_test_rows(fit, idx, models, alpha)
    dplyr::bind_cols(
      tibble::tibble(
        combination = rep(paste(labels, collapse = " + "), nrow(result)),
        datasets = rep(list(labels), nrow(result))
      ),
      result
    )
  })
}

#' Group dose-response datasets into mutually poolable sets
#'
#' Assigns datasets to groups such that the datasets within a group are
#' statistically poolable (via the [poolability_test()] likelihood-ratio test)
#' with one selected non-overlapping grouping. This does not imply that every
#' cross-group subset fails the pooling test. Grouping is performed per model,
#' because poolability can differ between the exponential and beta-Poisson
#' models.
#'
#' @inheritParams poolability_test
#' @param method Grouping strategy. `"agglomerative"` (default) starts from
#'   singletons and repeatedly merges the most compatible poolable pair until no
#'   pair is poolable; it scales to many datasets. `"exhaustive"` enumerates all
#'   set partitions and picks the coarsest one whose every group is poolable; it
#'   is limited to `max_exhaustive` datasets.
#' @param max_exhaustive Maximum number of datasets allowed for the exhaustive
#'   method (the number of set partitions grows super-exponentially).
#'
#' @return A long tibble with columns `dataset`, `model`, and integer `group`.
#'   The per-model matrix of pairwise pooling p-values is attached as the
#'   `"pairwise"` attribute. With `method = "exhaustive"`, a per-model tibble of
#'   every set partition is attached as the `"partitions"` attribute: `partition`
#'   (a readable label), `groups` (a list column of dataset names per group),
#'   `n_groups`, `min_p_value` (the smallest within-group pooling p-value),
#'   `all_groups_poolable`, `delta_aic`, `aic_weight`, and `selected`. Neither
#'   attribute is attached for a single dataset.
#' @details Group numbers are labels within a model, not rankings. This function
#' returns assignments, not pooled datasets or fitted models. Use
#' [poolability_combinations()] to inspect overlapping candidate combinations.
#' Datasets must share one `dose_unit` when they carry one, as in
#' [poolability_test()]; hosts and endpoints are not checked.
#'
#' The `"partitions"` AIC weights are a diagnostic, not the selection rule.
#' Each partition fits one parameter set per group, so its AIC is the summed
#' group deviance plus twice the number of parameters; `aic_weight` is the
#' relative support for that partition among all of them. A weight spread over
#' several partitions means the data do not single out one grouping. Selecting
#' by minimum AIC would split datasets more readily than the likelihood-ratio
#' rule: its penalty per extra group (`2k`) is a lower bar than the chi-squared
#' critical value at `alpha` (2 versus 3.84 for the exponential model at 0.05),
#' and the search gives it many partitions to choose from.
#' @examples
#' path <- system.file("extdata", "pooling-example.csv", package = "singlehit")
#' raw <- readr::read_csv(path, show_col_types = FALSE)
#' trials <- split(raw, raw$study_id)
#' groups <- group_datasets(trials, method = "exhaustive")
#' groups
#' # For both models, A and B share group 1; C is in group 2.
#' attr(groups, "pairwise")
#' # A + B | C carries most of the AIC weight; A | B | C is the runner-up.
#' attr(groups, "partitions")$exponential[c("partition", "selected", "aic_weight")]
#' @export
group_datasets <- function(
  datasets,
  models = c("exponential", "beta_poisson"),
  alpha = 0.05,
  method = c("agglomerative", "exhaustive"),
  max_exhaustive = 6L
) {
  standardized <- standardize_datasets(datasets)
  models <- validate_model_set(models)
  validate_alpha(alpha)
  method <- match.arg(method)
  m <- length(standardized)
  dataset_labels <- names(standardized)

  if (m == 1L) {
    return(purrr::map_dfr(models, function(model) {
      tibble::tibble(dataset = dataset_labels, model = model, group = 1L)
    }))
  }
  if (method == "exhaustive" && m > max_exhaustive) {
    stop(
      sprintf(
        "Exhaustive grouping is limited to %d datasets (got %d); use method = \"agglomerative\".",
        max_exhaustive,
        m
      ),
      call. = FALSE
    )
  }

  fit <- fit_cache(standardized)
  pairwise <- list()
  partitions <- list()
  result <- purrr::map_dfr(models, function(model) {
    pairwise[[model]] <<- pairwise_pooling_matrix(fit, model, dataset_labels)
    groups <- if (method == "agglomerative") {
      agglomerative_groups(fit, m, model, alpha)
    } else {
      partitions[[model]] <<- exhaustive_partitions(fit, model, dataset_labels, alpha)
      chosen <- partitions[[model]]$groups[[which(partitions[[model]]$selected)]]
      group_assignment(lapply(chosen, match, dataset_labels), m)
    }
    tibble::tibble(dataset = dataset_labels, model = model, group = groups)
  })
  attr(result, "pairwise") <- pairwise
  if (method == "exhaustive") {
    attr(result, "partitions") <- partitions
  }
  result
}

# ---- internal helpers -------------------------------------------------------

standardize_datasets <- function(datasets) {
  if (!is.list(datasets) || is.data.frame(datasets) || length(datasets) == 0L) {
    stop("`datasets` must be a non-empty list of dose-response datasets.", call. = FALSE)
  }
  names(datasets) <- dataset_names(datasets)
  standardized <- purrr::imap(datasets, function(dataset, name) {
    tryCatch(
      as_dose_response(dataset),
      error = function(cnd) {
        stop(sprintf("Dataset '%s': %s", name, conditionMessage(cnd)), call. = FALSE)
      }
    )
  })
  check_shared_dose_unit(standardized)
  standardized
}

# Doses in different units are not comparable, so pooled or jointly tested
# datasets must share one. Datasets without unit metadata are not checked.
check_shared_dose_unit <- function(standardized) {
  has_unit <- vapply(standardized, function(dataset) "dose_unit" %in% names(dataset), logical(1))
  if (!any(has_unit)) {
    return(invisible(standardized))
  }
  if (!all(has_unit)) {
    stop(
      sprintf(
        "Only some datasets record `dose_unit` (missing from %s). Add `dose_unit` to every dataset or remove it from all of them.",
        paste0("'", names(standardized)[!has_unit], "'", collapse = ", ")
      ),
      call. = FALSE
    )
  }
  units <- vapply(standardized, function(dataset) as.character(dataset$dose_unit[[1L]]), character(1))
  if (length(unique(tolower(trimws(units)))) > 1L) {
    stop(
      sprintf(
        "Datasets record different dose units, so their doses are not comparable: %s. Pool only datasets that share a unit.",
        paste0("'", names(standardized), "' (", units, ")", collapse = ", ")
      ),
      call. = FALSE
    )
  }
  invisible(standardized)
}

dataset_names <- function(datasets) {
  labels <- names(datasets)
  if (is.null(labels)) {
    labels <- rep("", length(datasets))
  }
  blank <- !nzchar(labels)
  labels[blank] <- paste0("dataset_", seq_along(datasets))[blank]
  make.unique(labels)
}

validate_alpha <- function(alpha) {
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    stop("`alpha` must be one number between zero and one.", call. = FALSE)
  }
  invisible(alpha)
}

pool_conclusion <- function(model, poolable) {
  label <- model_label(model)
  if (poolable) {
    paste0("The datasets are poolable under the ", label, " model.")
  } else {
    paste0("The datasets are not poolable under the ", label, " model.")
  }
}

# Memoised fit_core() for one top-level call: each model and subset of
# datasets is fitted once, stacked in index order, however many tests or
# partitions reuse it.
fit_cache <- function(standardized) {
  fits <- new.env(parent = emptyenv())
  function(model, idx) {
    idx <- sort(idx)
    key <- paste(model, paste(idx, collapse = ","))
    if (is.null(fits[[key]])) {
      data <- if (length(idx) == 1L) standardized[[idx]] else dplyr::bind_rows(standardized[idx])
      fits[[key]] <- fit_core(data, model)
    }
    fits[[key]]
  }
}

# p-value for pooling the datasets at positions `idx`. A singleton is trivially
# poolable (no test), returning 1.
pool_p_value <- function(fit, model, idx) {
  size <- length(idx)
  if (size < 2L) {
    return(1)
  }
  k <- length(model_parameters(model))
  deviance_individual <- vapply(idx, function(i) fit(model, i)$deviance, numeric(1))
  lrt <- max(fit(model, idx)$deviance - sum(deviance_individual), 0)
  stats::pchisq(lrt, df = k * (size - 1L), lower.tail = FALSE)
}

pairwise_pooling_matrix <- function(fit, model, labels) {
  m <- length(labels)
  matrix_out <- matrix(NA_real_, m, m, dimnames = list(labels, labels))
  diag(matrix_out) <- 1
  for (i in seq_len(m - 1L)) {
    for (j in (i + 1L):m) {
      p <- pool_p_value(fit, model, c(i, j))
      matrix_out[i, j] <- p
      matrix_out[j, i] <- p
    }
  }
  matrix_out
}

# Greedy agglomerative grouping: merge the most compatible poolable pair of
# groups until none remain poolable.
agglomerative_groups <- function(fit, m, model, alpha) {
  groups <- as.list(seq_len(m))
  repeat {
    n <- length(groups)
    if (n < 2L) {
      break
    }
    best_p <- alpha
    best_pair <- NULL
    for (i in seq_len(n - 1L)) {
      for (j in (i + 1L):n) {
        p <- pool_p_value(fit, model, c(groups[[i]], groups[[j]]))
        if (p > best_p) {
          best_p <- p
          best_pair <- c(i, j)
        }
      }
    }
    if (is.null(best_pair)) {
      break
    }
    merged <- c(groups[[best_pair[1L]]], groups[[best_pair[2L]]])
    groups <- c(groups[-best_pair], list(merged))
  }
  group_assignment(groups, m)
}

# Exhaustive grouping: keep every set partition whose groups are all poolable,
# then choose the coarsest (fewest groups), tie-broken by the largest minimum
# within-group pooling p-value. Returns one row per partition. AIC weights are
# reported alongside as a diagnostic; they do not drive the choice. The
# all-singletons partition always passes, so a partition is always selected.
exhaustive_partitions <- function(fit, model, labels, alpha) {
  k <- length(model_parameters(model))
  partitions <- set_partitions(length(labels))
  min_p <- vapply(
    partitions,
    function(partition) min(vapply(partition, function(idx) pool_p_value(fit, model, idx), numeric(1))),
    numeric(1)
  )
  deviance <- vapply(
    partitions,
    function(partition) sum(vapply(partition, function(idx) fit(model, idx)$deviance, numeric(1))),
    numeric(1)
  )
  n_groups <- lengths(partitions)
  poolable <- min_p > alpha
  coarsest <- which(poolable & n_groups == min(n_groups[poolable]))
  # fit_core() deviance is relative to the saturated model, which every
  # partition shares, so AIC differences are exact.
  delta_aic <- deviance + 2 * k * n_groups
  delta_aic <- delta_aic - min(delta_aic)
  weight <- exp(-delta_aic / 2)
  groups <- lapply(partitions, function(partition) lapply(partition, function(idx) labels[idx]))
  tibble::tibble(
    partition = vapply(
      groups,
      function(g) paste(vapply(g, paste, character(1), collapse = " + "), collapse = " | "),
      character(1)
    ),
    groups = groups,
    n_groups = n_groups,
    min_p_value = min_p,
    all_groups_poolable = poolable,
    delta_aic = delta_aic,
    aic_weight = weight / sum(weight),
    selected = seq_along(partitions) == coarsest[which.max(min_p[coarsest])]
  )
}

# Turn a list of index vectors into a deterministic integer group id per dataset
# (groups labelled 1.. in order of their smallest member).
group_assignment <- function(groups, m) {
  groups <- groups[order(vapply(groups, min, integer(1)))]
  assignment <- integer(m)
  for (g in seq_along(groups)) {
    assignment[groups[[g]]] <- g
  }
  assignment
}

# All set partitions of {1..n} as a list of partitions, each a list of index
# vectors, from partitions::setparts(). Ordered by their group labels (first
# member's group is 1, and so on) so the exhaustive tie-break is stable. Grows
# as the Bell number, so callers cap n (see `max_exhaustive`).
set_partitions <- function(n) {
  labels <- apply(partitions::setparts(n), 2L, function(x) match(x, unique(x)), simplify = FALSE)
  labels <- labels[do.call(order, as.data.frame(do.call(rbind, labels)))]
  lapply(labels, function(x) unname(split(seq_len(n), x)))
}
