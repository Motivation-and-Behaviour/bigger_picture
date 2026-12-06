#' Stage 1 curves within groups of a unit's children
#'
#' The threshold duration by a moderator (RQ5): each unit's curve is fitted
#' again within each group of its children, with `fit_stage1_curves()` on
#' the group's rows, so every rule of the main curve applies to a group on
#' its own rows. The pooled curve of each group is then read as the main
#' curve is (`pool_curve_strata()`).
#'
#' The groups (`curve_strata()`):
#'
#' - `sex`: girls and boys; a child recorded as another sex or none is in
#'   neither;
#' - `ses`: the lowest, middle and highest categories of the unit's
#'   socioeconomic measure, the one the second covariate tier uses in that
#'   unit (DR-0021). Curves are fitted on recorded values, so a child
#'   whose category is not recorded is in none;
#' - `school_stage`: the NSW school stage of the child's age.
#'
#' An outcome keeps the scale of the whole unit: a score the preparation
#' step standardised stays as it is, and an ordinal score treated as a
#' number is standardised over the unit before the groups are taken, so
#' that the groups' curves are in the same SD.
#'
#' @param prepared Output of `prepare_analysis_data()` for one dataset.
#' @param cells A tibble of `exposure` and `outcome` rows to fit.
#' @param outcome_registry The outcome registry.
#' @param dataschema The dataschema, for the level order of ordinal rows.
#' @param settings From `analysis_settings()`.
#' @param by `"sex"`, `"ses"` or `"school_stage"`.
#' @return The rows of `fit_stage1_curves()` for each group, with `by` and
#'   `stratum`. NULL when the dataset is not included, holds no cell or
#'   has no group.
fit_stage1_curves_by <- function(
  prepared,
  cells,
  outcome_registry,
  dataschema,
  settings = default_analysis_settings(),
  by
) {
  if (is.null(prepared) || nrow(prepared$base) == 0) {
    return(NULL)
  }
  strata <- curve_strata(prepared$base, by, settings)
  if (all(is.na(strata))) {
    return(NULL)
  }
  # An ordinal score treated as a number has no standardised column, and
  # `fit_stage1_curves()` would standardise it over the rows it is given:
  # the whole unit's scale is settled here.
  registry <- outcome_registry$rows
  for (outcome in intersect(unique(cells$outcome), names(prepared$outcomes))) {
    score_type <- registry$score_type[match(outcome, registry$variable_name)]
    model <- stage1_model_type(
      score_type,
      schema_level_count(outcome, dataschema)
    )
    if (model == "linear" && !outcome %in% names(prepared$outcomes_z)) {
      prepared$outcomes_z[[outcome]] <- standardise_within(
        prepared$outcomes[[outcome]],
        prepared$base$unit,
        settings$min_unit_rows
      )
    }
  }
  tables <- c("base", "exposures", "outcomes", "outcomes_z")
  # The marker of excluded values is one row per child too, where it has
  # any column.
  if (!is.null(prepared$excluded) && ncol(prepared$excluded) > 0) {
    tables <- c(tables, "excluded")
  }
  fits <- lapply(levels(strata), function(stratum) {
    rows <- strata %in% stratum
    if (!any(rows)) {
      return(NULL)
    }
    part <- prepared
    for (table in tables) {
      part[[table]] <- prepared[[table]][rows, , drop = FALSE]
    }
    out <- fit_stage1_curves(
      part,
      cells,
      outcome_registry,
      dataschema,
      settings
    )
    if (is.null(out)) {
      return(NULL)
    }
    out$stratum <- rep(stratum, nrow(out))
    out
  })
  out <- dplyr::bind_rows(fits)
  if (nrow(out) == 0) {
    return(NULL)
  }
  out$by <- rep(by, nrow(out))
  dplyr::relocate(out, "by", "stratum", .after = "outcome")
}

#' The group each row of a prepared base table belongs to
#'
#' @param base The base table of `prepare_analysis_data()`.
#' @param by `"sex"`, `"ses"` or `"school_stage"`.
#' @param settings From `analysis_settings()`.
#' @return A factor along the rows, its levels the groups in order, NA
#'   where a row is in none.
curve_strata <- function(base, by, settings = default_analysis_settings()) {
  if (by == "sex") {
    sex <- if ("sex" %in% names(base)) as.character(base$sex) else NA
    groups <- c(Female = "girls", Male = "boys")
    return(factor(unname(groups[sex]), levels = unname(groups)))
  }
  if (by == "school_stage") {
    if (is.null(settings$school_stage_labels)) {
      stop("curve_strata(): the settings name no school stages.", call. = FALSE)
    }
    return(factor(
      as.character(base$school_stage),
      levels = settings$school_stage_labels
    ))
  }
  if (by != "ses") {
    stop("curve_strata(): unknown grouping ", by, call. = FALSE)
  }
  labels <- c("lowest", "middle", "highest")
  frame <- stage1_frame(base)
  out <- rep(NA_character_, nrow(frame))
  for (rows in split(seq_len(nrow(frame)), frame$unit)) {
    groups <- stage1_moderator(frame[rows, ], "ses", settings)
    if (is.na(groups$status)) {
      out[rows] <- labels[groups$score + 2]
    }
  }
  factor(out, levels = labels)
}

#' Pooled curves for each group of a table of stage 1 curves
#'
#' Pools each group's curves on their own, as `pool_curve_cells()` pools
#' the main curves, so a group's curve and threshold duration follow every
#' rule of the main ones. Each cell's summary says how many of its groups
#' have any curve (`strata`), how many gave a pooled curve
#' (`strata_pooled`), and whether the groups can be read side by side
#' (`comparable`): every group named in `compare` has a pooled curve, or,
#' where none is named, at least two groups have. Thresholds are read
#' across groups only where that holds, and never without the curves and
#' their intervals (DR-0016).
#'
#' @param curves Rows of `fit_stage1_curves()` with `stratum`.
#' @param settings From `analysis_settings()`.
#' @param outcome_registry The outcome registry, for each row's direction.
#' @param compare The groups that must each have a pooled curve for a
#'   cell's groups to be read side by side, or NULL for any two.
#' @return A list of `curves` and `summaries`, as `pool_curve_cells()`
#'   gives, each with `stratum`.
pool_curve_strata <- function(
  curves,
  settings = default_analysis_settings(),
  outcome_registry = NULL,
  compare = NULL
) {
  empty <- list(curves = tibble::tibble(), summaries = tibble::tibble())
  if (is.null(curves) || nrow(curves) == 0) {
    return(empty)
  }
  curves <- curves[!is.na(curves$stratum), ]
  if (nrow(curves) == 0) {
    return(empty)
  }
  pooled <- lapply(split(curves, curves$stratum), function(part) {
    out <- pool_curve_cells(part, settings, outcome_registry)
    label <- function(table) {
      table$stratum <- rep(part$stratum[1], nrow(table))
      dplyr::relocate(table, "stratum", .after = "outcome")
    }
    list(curves = label(out$curves), summaries = label(out$summaries))
  })
  summaries <- dplyr::bind_rows(lapply(pooled, function(part) part$summaries))
  cell <- paste(summaries$exposure, summaries$outcome)
  summaries$strata <- as.integer(stats::ave(
    seq_along(cell),
    cell,
    FUN = length
  ))
  summaries$strata_pooled <- as.integer(stats::ave(
    as.numeric(summaries$status %in% "pooled"),
    cell,
    FUN = sum
  ))
  is_pooled <- summaries$status %in% "pooled"
  summaries$comparable <- if (is.null(compare)) {
    summaries$strata_pooled >= 2
  } else {
    as.logical(
      stats::ave(
        as.numeric(is_pooled & summaries$stratum %in% compare),
        cell,
        FUN = sum
      ) ==
        length(compare)
    )
  }
  list(
    curves = dplyr::bind_rows(lapply(pooled, function(part) part$curves)),
    summaries = summaries
  )
}

#' Give each unit's curve the group its unit belongs to
#'
#' For a comparison of curves between kinds of unit, such as how screen
#' use was measured: the curves are the main ones, and only the pooling is
#' done within groups.
#'
#' @param curves Rows of `fit_stage1_curves()`.
#' @param units Per-unit descriptions with `unit` and the column named.
#' @param column The column of `units` that holds the group.
#' @return `curves` with `by` and `stratum`.
label_curve_units <- function(curves, units, column) {
  if (is.null(curves) || nrow(curves) == 0) {
    return(curves)
  }
  curves$by <- rep(column, nrow(curves))
  curves$stratum <- as.character(units[[column]][match(
    curves$unit,
    units$unit
  )])
  curves
}

#' Name the model each pooled curve belongs to
#'
#' @param pooled The list of `curves` and `summaries` a curve pooling
#'   function gives.
#' @param model_cells From `expand_model_cells()`.
#' @param models The models the curves may belong to; they must not share
#'   a cell.
#' @return `pooled` with `model_name` in both tables, less any curve in
#'   none of the models' cells.
label_curve_models <- function(pooled, model_cells, models) {
  lapply(pooled, label_models, model_cells = model_cells, models = models)
}
