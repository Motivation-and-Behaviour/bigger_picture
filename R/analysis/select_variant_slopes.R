#' The stage 1 slopes a sensitivity analysis keeps
#'
#' Several sensitivity analyses are the main model pooled again from a
#' subset of the slopes already fitted, so they add no stage 1 fitting:
#'
#' - `total_partial_excluded`: the derived total without the units whose
#'   total is a partial item standing in for one, or a sum standing in for
#'   a partial item (`total_source` of `dedicated_partial` or
#'   `summed_for_partial`; DR-0013);
#' - `total_dedicated_only`: the derived total in the units whose total is
#'   a dedicated item covering all screen use (`total_source` of
#'   `dedicated`; a partial item is not taken as a total, DR-0013);
#' - `other_partial_excluded`: the adjusted content model without the
#'   slopes whose rest of screen use is a partial item less the class
#'   (`other_from` starting `dedicated_partial`; DR-0013);
#' - `binary_rows_excluded`: only the slopes in SD per hour, so binary and
#'   short ordinal rows, whose slopes are log odds, are left out.
#'
#' Slopes of other exposures than the variant is about are returned
#' unchanged for the two variants of the total. A fitted slope whose unit
#' is not described, or that has no effect measure, is an error, not a
#' slope quietly left out.
#'
#' @param estimates Stage 1 rows, from `fit_stage1()`.
#' @param variant One of `bp_slope_variants()`.
#' @param units Per-unit descriptions, as the `units` table of
#'   `describe_dataset()`, for the variants that read a unit's
#'   `total_source`.
#' @return The rows of `estimates` the variant keeps.
select_variant_slopes <- function(estimates, variant, units = NULL) {
  fail <- function(...) {
    stop("select_variant_slopes(): ", ..., call. = FALSE)
  }
  if (!variant %in% bp_slope_variants()) {
    fail("unknown variant `", variant, "`.")
  }
  fitted <- estimates$status %in% "fitted"
  total <- estimates$exposure %in% bp_total_exposure()
  total_source <- function() {
    if (is.null(units)) {
      fail("`", variant, "` needs `units`.")
    }
    at <- match(estimates$unit, units$unit)
    source <- as.character(units$total_source[at])
    if (any(fitted & total & is.na(source))) {
      fail("a fitted slope of the total is in a unit with no `total_source`.")
    }
    source
  }
  keep <- switch(
    variant,
    total_partial_excluded = !total |
      total_source() %in% c("dedicated", "summed"),
    total_dedicated_only = !total | total_source() %in% "dedicated",
    other_partial_excluded = !grepl("^dedicated_partial", estimates$other_from),
    binary_rows_excluded = {
      if (any(fitted & is.na(estimates$effect_measure))) {
        fail("a fitted slope has no `effect_measure`.")
      }
      !estimates$effect_measure %in% "log_odds_per_hour"
    }
  )
  estimates[keep, ]
}

#' The sensitivity analyses that pool a subset of the fitted slopes
#'
#' @return The `variant` values of `models.csv` that
#'   `select_variant_slopes()` knows.
bp_slope_variants <- function() {
  c(
    "total_partial_excluded",
    "total_dedicated_only",
    "other_partial_excluded",
    "binary_rows_excluded"
  )
}

#' Pool a sensitivity analysis's slopes up the outcome tree
#'
#' `pool_tree()` on the slopes the variant keeps
#' (`select_variant_slopes()`). A family, specific outcome or informant
#' group that the main model has and the variant leaves with no slope gets
#' a row with the status `no slope left`, so that what the variant could
#' not estimate is on record beside what it could.
#'
#' @param estimates Stage 1 rows, from `fit_stage1()`.
#' @param variant One of `bp_slope_variants()`.
#' @param main Rows of `pool_tree()` on all of `estimates`.
#' @param units,outcome_registry,correlations,settings As for
#'   `select_variant_slopes()` and `pool_tree()`.
#' @return Rows as `pool_tree()` gives them.
pool_variant_tree <- function(
  estimates,
  variant,
  main,
  units,
  outcome_registry,
  correlations = NULL,
  settings = default_analysis_settings()
) {
  tree <- pool_tree(
    select_variant_slopes(estimates, variant, units),
    outcome_registry,
    correlations,
    settings
  )
  keys <- c("exposure", "level", "family", "node", "informant")
  if (is.null(main) || nrow(main) == 0) {
    return(tree)
  }
  gone <- if (nrow(tree) == 0) {
    main[keys]
  } else {
    dplyr::anti_join(main[keys], tree[keys], by = keys)
  }
  if (nrow(gone) == 0) {
    return(tree)
  }
  gone$status <- "no slope left"
  gone$k_datasets <- 0L
  gone$k_units <- 0L
  out <- dplyr::bind_rows(tree, gone)
  attr(out, "left_out") <- attr(tree, "left_out")
  out
}
