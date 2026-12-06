#' Whether the data can support the comparison of school with any location
#'
#' H4 compares a row asked about school with the same row asked about any
#' location on weekdays, of the same children (DR-0021), and is reported
#' as insufficient evidence where fewer than the minimum number of
#' datasets have both. This counts, from the cell counts and with no
#' model, the datasets that have a unit where both rows could be fitted to
#' the same outcome row, for each school row and outcome family.
#'
#' The contrast itself is not built while no family reaches the minimum:
#' the function stops when one does, so that it cannot pass unnoticed when
#' datasets are added.
#'
#' @param cell_counts The `cells` table of `count_cells()`, every dataset.
#' @param model_cells From `expand_model_cells()`.
#' @param outcome_registry The outcome registry.
#' @param settings From `analysis_settings()`.
#' @return One row per model, school row and family the model's cells
#'   hold: `k_datasets` and `k_units` with both rows, and `status`, in the
#'   columns of a pooled row at L0.
location_support <- function(
  cell_counts,
  model_cells,
  outcome_registry,
  settings = default_analysis_settings()
) {
  cells <- model_cells[
    model_cells$model_name %in%
      c("moderation_location", "moderation_location_other"),
  ]
  if (nrow(cells) == 0) {
    return(tibble::tibble())
  }
  rows <- outcome_registry$rows
  cells$family <- rows$prereg_family[match(cells$outcome, rows$variable_name)]
  usable <- cell_counts[is.na(cell_counts$not_usable), ]
  key <- function(table, exposure) {
    paste(table$unit, exposure, table$outcome, sep = "\r")
  }
  have <- key(usable, usable$exposure)
  # A school row and its any-location weekday partner in the same unit,
  # for the same outcome row.
  both <- usable[
    grepl("_school$", usable$exposure) &
      key(usable, sub("_school$", "_wd", usable$exposure)) %in% have,
  ]
  both$family <- rows$prereg_family[match(both$outcome, rows$variable_name)]
  groups <- dplyr::distinct(cells[c("model_name", "exposure", "family")])
  out <- lapply(seq_len(nrow(groups)), function(i) {
    in_model <- cells$outcome[
      cells$model_name == groups$model_name[i] &
        cells$exposure == groups$exposure[i] &
        cells$family %in% groups$family[i]
    ]
    found <- both[
      both$exposure == groups$exposure[i] & both$outcome %in% in_model,
    ]
    k_datasets <- dplyr::n_distinct(found$dataset_id)
    tibble::tibble(
      model_name = groups$model_name[i],
      exposure = groups$exposure[i],
      level = "L0",
      family = groups$family[i],
      moderator = "location",
      k_datasets = k_datasets,
      k_units = dplyr::n_distinct(found$unit),
      status = if (k_datasets == 0) "no data" else "insufficient data"
    )
  })
  out <- dplyr::bind_rows(out)
  enough <- nrow(out) > 0 & out[["k_datasets"]] >= settings$min_datasets
  if (any(enough)) {
    stop(
      "location_support(): ",
      paste(unique(out$exposure[enough]), collapse = ", "),
      " now has the minimum number of datasets with its any-location ",
      "partner, so the location contrast (DR-0021) must be built.",
      call. = FALSE
    )
  }
  out
}

#' The binary outcome rows that are rare, and whether they can be pooled
#'
#' A binary row is rare for an exposure where more than half the units
#' that measure both, with at least the minimum number of rows, have fewer
#' than ten rows in one class. Such a row takes a one-stage logistic model
#' with stratified intercepts as its primary model (`rare_binary_total`,
#' `rare_binary_content`). This lists those rows from the cell counts,
#' with no model, and the datasets that measure each.
#'
#' The one-stage model is not built while no rare row is measured by the
#' minimum number of datasets: the function stops when one is, because
#' the two-stage estimate of that row would otherwise go on being
#' reported as its primary result.
#'
#' @param cell_counts The `cells` table of `count_cells()`, every dataset.
#' @param model_cells From `expand_model_cells()`.
#' @param settings From `analysis_settings()`.
#' @return One row per rare exposure and outcome row: `k_datasets` and
#'   `k_units` that measure it, `k_units_rare`, and `status`, in the
#'   columns of a pooled cell. No rows where none is rare.
rare_binary_support <- function(
  cell_counts,
  model_cells,
  settings = default_analysis_settings()
) {
  # Each rare-binary model takes the exposures and outcome rows of the
  # two-stage model it replaces.
  sources <- c(
    rare_binary_total = "tier1_total",
    rare_binary_content = "tier2_content"
  )
  out <- lapply(names(sources), function(model) {
    cells <- model_cells[model_cells$model_name %in% sources[[model]], ]
    counted <- cell_counts[
      cell_counts$model %in%
        "logistic" &
        paste(cell_counts$exposure, cell_counts$outcome) %in%
          paste(cells$exposure, cells$outcome) &
        cell_counts$n_rows >= settings$min_unit_rows,
    ]
    if (nrow(counted) == 0) {
      return(NULL)
    }
    counted$rare <- counted$not_usable %in% "fewer than 10 rows in one class"
    summary <- dplyr::summarise(
      counted,
      k_datasets = dplyr::n_distinct(.data$dataset_id),
      k_units = dplyr::n(),
      k_units_rare = sum(.data$rare),
      .by = c("exposure", "outcome")
    )
    summary <- summary[summary$k_units_rare > summary$k_units / 2, ]
    if (nrow(summary) == 0) {
      return(NULL)
    }
    summary$model_name <- rep(model, nrow(summary))
    summary$status <- rep("insufficient data", nrow(summary))
    dplyr::relocate(summary, "model_name")
  })
  out <- dplyr::bind_rows(out)
  enough <- nrow(out) > 0 & out[["k_datasets"]] >= settings$min_datasets
  if (any(enough)) {
    stop(
      "rare_binary_support(): ",
      paste(unique(out$outcome[enough]), collapse = ", "),
      " is a rare binary row measured by the minimum number of datasets, ",
      "so the one-stage logistic model must be built for it.",
      call. = FALSE
    )
  }
  out
}
