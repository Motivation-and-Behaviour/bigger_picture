#' A family's estimate without each of its datasets in turn
#'
#' The leave-one-dataset-out analysis of the headline estimates: for each
#' exposure and family, the family estimate (L0 of `pool_tree()`) pooled
#' again from the slopes of all but one dataset, once for every dataset
#' that gives the family a slope. It reuses the stage 1 slopes, so it adds
#' no stage 1 fitting.
#'
#' @param estimates Stage 1 rows for any number of exposures.
#' @param outcome_registry The outcome registry.
#' @param correlations See `tree_covariance()`.
#' @param settings From `analysis_settings()`.
#' @return One row per exposure, family and dataset left out: `exposure`,
#'   `family`, `left_out` (the dataset's ID), then the family row of
#'   `pool_tree()` without it.
pool_leave_one_out <- function(
  estimates,
  outcome_registry,
  correlations = NULL,
  settings = default_analysis_settings()
) {
  effects <- tree_effects(estimates, outcome_registry, settings)
  effects <- effects[effects$pools, ]
  if (nrow(effects) == 0) {
    return(tibble::tibble())
  }
  fitted <- estimates[
    paste(estimates$exposure, estimates$outcome, estimates$unit) %in%
      paste(effects$exposure, effects$outcome, effects$unit),
  ]
  fitted$family <- tree_place(fitted$outcome, outcome_registry)$family
  groups <- split(fitted, paste(fitted$exposure, fitted$family, sep = "\r"))
  out <- lapply(groups, function(rows) {
    datasets <- sort(unique(rows$dataset_id))
    dplyr::bind_rows(lapply(datasets, function(dataset) {
      tree <- pool_tree(
        rows[rows$dataset_id != dataset, names(estimates)],
        outcome_registry,
        correlations,
        settings
      )
      if (nrow(tree) == 0) {
        return(NULL)
      }
      row <- tree[tree$level %in% "L0", ]
      row$left_out <- rep(dataset, nrow(row))
      row
    }))
  })
  out <- dplyr::bind_rows(out)
  if (nrow(out) == 0) {
    return(tibble::tibble())
  }
  out$level <- NULL
  out$node <- NULL
  out$informant <- NULL
  dplyr::relocate(out, "exposure", "family", "left_out")
}

#' How far each headline estimate moves when one dataset is left out
#'
#' Sets the leave-one-dataset-out estimates beside the estimate from every
#' dataset, family by family.
#'
#' An interval is called clear of zero where the estimate is pooled and its
#' 95% interval excludes zero. That is not the results table's criterion
#' for a finding, which is a q-value: the estimates without a dataset are
#' not tests of their own and have no q-value.
#'
#' Leaving a dataset out can do more than move the estimate. It can leave
#' too few studies to say, take a specific outcome under the minimum
#' number of datasets so the family becomes an average of fewer specific
#' outcomes, or change whether the specific outcomes disagree. Each is
#' counted on its own, so a move in the estimate can be told from a change
#' in what is averaged.
#'
#' @param left_out Rows of `pool_leave_one_out()`.
#' @param tree Rows of `pool_tree()` from the same slopes.
#' @param sizes A table of `dataset_id` and `participants`, as the data
#'   manifest gives them, for the datasets' sizes.
#' @param largest How many of the largest datasets, by participants, to
#'   mark.
#' @return One row per exposure and family: the full estimate with its
#'   interval, `status`, `headline` and `interval_clear`; `k_left_out`, the
#'   datasets left out in turn, which can exceed `k_datasets` because a
#'   dataset whose slopes are all in specific outcomes that do not pool is
#'   left out too; and, each a count of the datasets left out:
#'
#'   - `not_pooled`: the estimate could not be pooled or has too few
#'     studies to say;
#'   - `nodes_changed`: the family is an average of a different number of
#'     specific outcomes;
#'   - `headline_changes`: whether the specific outcomes disagree changes;
#'   - `sign_changes` and `interval_changes`: among the estimates still
#'     pooled, the sign differs from the full estimate's, or whether the
#'     interval is clear of zero does.
#'
#'   Then `estimate_min` and `estimate_max` among the estimates without
#'   one dataset; `most_influential`, the dataset whose removal moves the
#'   estimate furthest, with `largest_shift`, the move in the full
#'   estimate's standard errors, and `most_influential_is_large`; and
#'   `largest_in_family`, how many of the largest datasets give the family
#'   a slope, with `largest_changes`, how many of those change the status
#'   or whether the interval is clear when left out. The counts of changes
#'   are NA where there is no full estimate to compare with, and
#'   `largest_changes` is NA where none of the largest datasets is in the
#'   family.
summarise_leave_one_out <- function(left_out, tree, sizes, largest = 5L) {
  if (is.null(left_out) || nrow(left_out) == 0) {
    return(tibble::tibble())
  }
  big <- utils::head(
    sizes$dataset_id[order(sizes$participants, decreasing = TRUE)],
    largest
  )
  clear <- function(rows) {
    rows$status %in%
      "pooled" &
      !is.na(rows$ci_low) &
      (rows$ci_low > 0 | rows$ci_high < 0)
  }
  full <- tree[tree$level %in% "L0", ]
  full$interval_clear <- clear(full)
  at <- match(
    paste(left_out$exposure, left_out$family),
    paste(full$exposure, full$family)
  )
  pooled <- left_out$status %in% "pooled"
  compared <- pooled & !is.na(full$estimate[at])
  left_out$not_pooled <- !pooled
  # Element by element, with two missing values counted as the same.
  differs <- function(a, b) {
    !((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b))
  }
  left_out$nodes_changed <- differs(left_out$k_nodes, full$k_nodes[at])
  left_out$headline_changed <- differs(left_out$headline, full$headline[at])
  left_out$sign_changed <- compared &
    sign(left_out$estimate) != sign(full$estimate[at])
  left_out$interval_changed <- compared &
    clear(left_out) != full$interval_clear[at]
  left_out$shift <- abs(left_out$estimate - full$estimate[at]) / full$se[at]
  left_out$large <- left_out$left_out %in% big
  left_out$large_changed <- left_out$large &
    (differs(left_out$status, full$status[at]) | left_out$interval_changed)
  left_out$has_full <- !is.na(full$estimate[at])
  count <- function(flag, has_full) {
    if (any(has_full)) sum(flag, na.rm = TRUE) else NA_integer_
  }
  summary <- dplyr::summarise(
    dplyr::group_by(left_out, .data$exposure, .data$family),
    k_left_out = dplyr::n(),
    not_pooled = sum(.data$not_pooled),
    nodes_changed = count(.data$nodes_changed, .data$has_full),
    headline_changes = count(.data$headline_changed, .data$has_full),
    sign_changes = count(.data$sign_changed, .data$has_full),
    interval_changes = count(.data$interval_changed, .data$has_full),
    estimate_min = min_or_na(.data$estimate),
    estimate_max = max_or_na(.data$estimate),
    most_influential = if (all(is.na(.data$shift))) {
      NA_character_
    } else {
      .data$left_out[which.max(.data$shift)]
    },
    largest_shift = max_or_na(.data$shift),
    largest_in_family = sum(.data$large),
    largest_changes = if (any(.data$large) && any(.data$has_full)) {
      sum(.data$large_changed, na.rm = TRUE)
    } else {
      NA_integer_
    },
    .groups = "drop"
  )
  summary$most_influential_is_large <- ifelse(
    is.na(summary$most_influential),
    NA,
    summary$most_influential %in% big
  )
  out <- dplyr::inner_join(
    full[c(
      "exposure",
      "family",
      "k_datasets",
      "estimate",
      "se",
      "ci_low",
      "ci_high",
      "status",
      "headline",
      "interval_clear"
    )],
    summary,
    by = c("exposure", "family")
  )
  dplyr::relocate(out, "most_influential_is_large", .after = "largest_shift")
}

min_or_na <- function(x) {
  if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
}

max_or_na <- function(x) {
  if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
}
