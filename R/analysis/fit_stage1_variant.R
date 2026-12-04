#' Stage 1 under a sensitivity analysis that changes the prepared tables
#'
#' Applies the variant (`vary_prepared()`) and fits the first tier's models
#' on each imputation asked for, as `fit_stage1_imputations()` does for the
#' main analysis, with the dataset's stored imputations of its covariates:
#' the variants keep the rows, so those imputations still apply, and each
#' model's screen use is imputed afresh on the changed data. Where the
#' variant changes nothing in the dataset, nothing is fitted and the result
#' says so, and `combine_stage1_variant()` takes the main model's slopes.
#'
#' @param prepared Output of `prepare_analysis_data()` for one dataset.
#' @param variant One of `bp_prepared_variants()`.
#' @param exceptions The dataset's analysis exceptions.
#' @param imputed,review,indexes,cells,outcome_registry,dataschema,settings
#'   As for `fit_stage1_imputations()`.
#' @param exposure_registry The exposure registry.
#' @param over_limit The dataset's `list_over_limit()`, for the variant
#'   that keeps implausible values; NULL for the others.
#' @return A list of `unchanged`, TRUE where the variant changes nothing in
#'   the dataset, and `fits`, the rows of `fit_stage1_imputations()` (NULL
#'   where nothing was fitted).
fit_stage1_variant <- function(
  prepared,
  variant,
  exceptions,
  imputed,
  review,
  indexes,
  cells,
  outcome_registry,
  exposure_registry,
  dataschema,
  settings = default_analysis_settings(),
  over_limit = NULL
) {
  varied <- vary_prepared(
    prepared,
    variant,
    exposure_registry,
    outcome_registry,
    exceptions,
    settings,
    over_limit
  )
  if (is.null(varied) || !varied$changed) {
    return(list(unchanged = TRUE, fits = NULL))
  }
  varied$changed <- NULL
  fits <- fit_stage1_imputations(
    varied,
    imputed,
    review,
    indexes,
    cells,
    outcome_registry,
    dataschema,
    settings,
    tiers = 1L
  )
  list(unchanged = FALSE, fits = fits)
}

#' Combine a dataset's fits under a variant, or take the main model's
#'
#' @param groups A list of `fit_stage1_variant()` results, one per group
#'   of imputations.
#' @param indexes The imputation numbers there should be.
#' @param main The dataset's combined main fits (`stage1_imputed`).
#' @param cells The variant's cells, to pick the main fits it would have
#'   fitted.
#' @return The combined rows of the first tier with `refitted`: TRUE for
#'   slopes fitted under the variant, FALSE for the main model's slopes of
#'   a dataset the variant does not change. NULL where there is none.
combine_stage1_variant <- function(groups, indexes, main, cells) {
  unchanged <- vapply(
    groups,
    function(group) isTRUE(group$unchanged),
    logical(1)
  )
  if (length(unique(unchanged)) > 1) {
    stop(
      "combine_stage1_variant(): the variant changed the dataset for some ",
      "groups of imputations and not for others.",
      call. = FALSE
    )
  }
  if (length(unchanged) > 0 && all(unchanged)) {
    if (is.null(main) || nrow(main) == 0) {
      return(NULL)
    }
    out <- main[
      main$tier %in%
        1L &
        paste(main$exposure, main$outcome) %in%
          paste(cells$exposure, cells$outcome),
    ]
    if (nrow(out) == 0) {
      return(NULL)
    }
    out$refitted <- FALSE
    return(out)
  }
  out <- combine_stage1_imputations(
    lapply(groups, function(group) group$fits),
    indexes
  )
  if (is.null(out)) {
    return(NULL)
  }
  out$refitted <- TRUE
  out
}

#' The sensitivity analyses fitted on changed prepared tables
#'
#' @return A tibble of `short` (the name in target names), `variant` (as
#'   in `models.csv` and `vary_prepared()`) and `model_name`.
bp_refit_variants <- function() {
  tibble::tribble(
    ~short        , ~variant                   , ~model_name                   ,
    "over24"      , "total_over_24_excluded"   , "sens_total_over_24_excluded" ,
    "unweighted"  , "unweighted"               , "sens_unweighted"             ,
    "continuous"  , "continuous_exposure_only" , "sens_continuous_exposure"    ,
    "weekday"     , "weekday_rows"             , "sens_weekday_only"           ,
    "madx"        , "mad_exposure"             , "sens_mad_exposure"           ,
    "mady"        , "mad_outcome"              , "sens_mad_outcome"            ,
    "topband"     , "top_band_scoring"         , "sens_top_band"               ,
    "implausible" , "implausible_retained"     , "sens_implausible_retained"
  )
}
