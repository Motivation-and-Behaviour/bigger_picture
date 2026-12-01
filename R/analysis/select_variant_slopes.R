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
#'   short ordinal rows, whose slopes are log odds, are left out;
#' - `compatible_only`: only the slopes whose outcome row and exposure row
#'   the dataset maps as `compatible`. The derived total has no mapping of
#'   its own, and counts where every row it was built from in the unit is
#'   mapped as compatible. An outcome row the analysis derives from other
#'   rows has no mapping either, and counts on the same rule: where the
#'   dataset maps every row it is derived from as compatible;
#' - `year_fallback_excluded`: without the datasets whose collection year
#'   is a publication's (`read_publication_years()`).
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
#' @param mapping_status A tibble of `dataset_id`, `target_variable` and
#'   `status`, from `list_mapping_status()`, for `compatible_only`.
#' @param total_items A tibble of `unit` and `total_rows`, from
#'   `list_total_items()`, for `compatible_only`.
#' @param derivations The derivation rules, from `read_derivations()`, for
#'   `compatible_only`; NULL where no outcome row is derived.
#' @param excluded_datasets The dataset IDs to leave out, for
#'   `year_fallback_excluded`.
#' @return The rows of `estimates` the variant keeps.
select_variant_slopes <- function(
  estimates,
  variant,
  units = NULL,
  mapping_status = NULL,
  total_items = NULL,
  derivations = NULL,
  excluded_datasets = NULL
) {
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
  compatible <- function() {
    if (is.null(mapping_status) || is.null(total_items)) {
      fail("`compatible_only` needs `mapping_status` and `total_items`.")
    }
    mapped <- paste(mapping_status$dataset_id, mapping_status$target_variable)
    is_compatible <- function(dataset_id, variable) {
      mapping_status$status[match(paste(dataset_id, variable), mapped)] %in%
        "compatible"
    }
    items <- total_items$total_rows[match(estimates$unit, total_items$unit)]
    if (any(fitted & total & is.na(items))) {
      fail("a fitted slope of the total is in a unit with no `total_rows`.")
    }
    exposure_ok <- is_compatible(estimates$dataset_id, estimates$exposure)
    exposure_ok[total] <- vapply(
      which(total),
      function(i) {
        rows <- strsplit(items[i], "|", fixed = TRUE)[[1]]
        !anyNA(rows) && all(is_compatible(estimates$dataset_id[i], rows))
      },
      logical(1)
    )
    # A derived outcome row: the rule for the dataset, or the general one.
    sources_of <- function(dataset_id, outcome) {
      if (is.null(derivations) || nrow(derivations) == 0) {
        return(NULL)
      }
      rule <- derivations[
        derivations$target %in%
          outcome &
          (is.na(derivations$dataset_id) |
            derivations$dataset_id %in% dataset_id),
      ]
      if (nrow(rule) == 0) {
        return(NULL)
      }
      rule <- rule[order(is.na(rule$dataset_id)), ]
      strsplit(rule$sources[1], "|", fixed = TRUE)[[1]]
    }
    outcome_ok <- is_compatible(estimates$dataset_id, estimates$outcome)
    unmapped <- which(
      !paste(estimates$dataset_id, estimates$outcome) %in% mapped
    )
    pairs <- unique(estimates[unmapped, c("dataset_id", "outcome")])
    for (i in seq_len(nrow(pairs))) {
      sources <- sources_of(pairs$dataset_id[i], pairs$outcome[i])
      ok <- !is.null(sources) &&
        all(is_compatible(pairs$dataset_id[i], sources))
      outcome_ok[
        estimates$dataset_id == pairs$dataset_id[i] &
          estimates$outcome == pairs$outcome[i]
      ] <- ok
    }
    exposure_ok & outcome_ok
  }
  keep <- switch(
    variant,
    compatible_only = compatible(),
    year_fallback_excluded = {
      if (is.null(excluded_datasets)) {
        fail("`year_fallback_excluded` needs `excluded_datasets`.")
      }
      !estimates$dataset_id %in% as.character(excluded_datasets)
    },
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
    "binary_rows_excluded",
    "compatible_only",
    "year_fallback_excluded"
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
#' `min_datasets` raises the number of datasets a specific outcome needs
#' for one variant: one with fewer is reported as `insufficient data` and
#' is not part of its family's average.
#'
#' @param estimates Stage 1 rows, from `fit_stage1()`.
#' @param variant One of `bp_slope_variants()`.
#' @param main Rows of `pool_tree()` on all of `estimates`.
#' @param units,mapping_status,total_items,derivations,excluded_datasets,outcome_registry,correlations,settings
#'   As for `select_variant_slopes()` and `pool_tree()`.
#' @param min_datasets The fewest datasets a specific outcome is pooled
#'   from, where the variant asks for more than the tree's own minimum.
#' @return Rows as `pool_tree()` gives them.
pool_variant_tree <- function(
  estimates,
  variant,
  main,
  units,
  outcome_registry,
  correlations = NULL,
  settings = default_analysis_settings(),
  mapping_status = NULL,
  total_items = NULL,
  min_datasets = NULL,
  derivations = NULL,
  excluded_datasets = NULL
) {
  if (!is.null(min_datasets)) {
    settings$min_datasets <- min_datasets
  }
  tree <- pool_tree(
    select_variant_slopes(
      estimates,
      variant,
      units,
      mapping_status,
      total_items,
      derivations,
      excluded_datasets
    ),
    outcome_registry,
    correlations,
    settings
  )
  mark_rows_gone(tree, main)
}

#' Put on record the rows of the main model a variant has no slope for
#'
#' @param tree Rows of `pool_tree()` for the variant.
#' @param main Rows of `pool_tree()` for the model it varies.
#' @return `tree` with a row of status `no slope left` for each exposure,
#'   level and group that `main` has and `tree` does not.
mark_rows_gone <- function(tree, main) {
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
