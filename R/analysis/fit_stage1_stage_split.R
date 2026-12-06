#' Split each stage 1 unit into its school-stage bands
#'
#' Moderation by age (H5a, registered as exploratory) is read from units
#' split into NSW school-stage bands: a unit's children in one band are a
#' unit of their own, so that a dataset spanning several bands compares
#' them on one instrument and one sample.
#'
#' Only the unit labels change. An outcome keeps the scale of the whole
#' unit: a score the preparation step standardised stays as it is, and an
#' ordinal score treated as a number is standardised over the whole unit
#' here, before the bands are taken. A row with no school stage (no age)
#' is in no band; the models leave such a row out anyway.
#'
#' @param prepared Output of `prepare_analysis_data()` for one dataset.
#' @param cells The cells to be fitted, for the ordinal scores to settle.
#' @param outcome_registry The outcome registry.
#' @param dataschema The dataschema.
#' @param settings From `analysis_settings()`.
#' @return `prepared` with `unit` naming the band as well, the whole unit
#'   kept in `parent_unit`, and `changed`: whether any unit of the dataset
#'   has children in more than one band. NULL for a dataset not included.
split_units_by_stage <- function(
  prepared,
  cells,
  outcome_registry,
  dataschema,
  settings = default_analysis_settings()
) {
  if (is.null(prepared) || nrow(prepared$base) == 0) {
    return(NULL)
  }
  base <- prepared$base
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
        base$unit,
        settings$min_unit_rows
      )
    }
  }
  stage <- as.character(base$school_stage)
  bands <- tapply(stage, base$unit, dplyr::n_distinct, na.rm = TRUE)
  prepared$base$parent_unit <- base$unit
  prepared$base$unit <- ifelse(
    is.na(stage),
    paste(base$unit, "no stage", sep = "|"),
    paste(base$unit, stage, sep = "|")
  )
  prepared$changed <- any(bands > 1)
  prepared
}

#' Stage 1 with each unit split into its school-stage bands
#'
#' Fits the first tier's models on the dataset with its units split
#' (`split_units_by_stage()`), on each imputation asked for, with the
#' dataset's stored imputations of its covariates: the rows are the same,
#' so those imputations still apply. Where no unit of the dataset spans
#' two bands nothing is fitted, and `combine_stage_split()` takes the main
#' model's slopes.
#'
#' @inheritParams fit_stage1_imputations
#' @return A list of `unchanged`, `fits` (the rows of
#'   `fit_stage1_imputations()`, NULL where nothing was fitted) and
#'   `bands`, one row per band of a unit with its `parent_unit`,
#'   `school_stage`, rows and median age.
fit_stage1_stage_split <- function(
  prepared,
  imputed,
  review,
  indexes,
  cells,
  outcome_registry,
  dataschema,
  settings = default_analysis_settings()
) {
  split <- split_units_by_stage(
    prepared,
    cells,
    outcome_registry,
    dataschema,
    settings
  )
  if (is.null(split)) {
    return(list(unchanged = TRUE, fits = NULL, bands = NULL))
  }
  bands <- dplyr::summarise(
    split$base,
    parent_unit = .data$parent_unit[1],
    school_stage = as.character(.data$school_stage[1]),
    rows = dplyr::n(),
    age_median = stats::median(as.numeric(.data$age_years), na.rm = TRUE),
    .by = "unit"
  )
  if (!split$changed) {
    return(list(unchanged = TRUE, fits = NULL, bands = bands))
  }
  split$changed <- NULL
  fits <- fit_stage1_imputations(
    split,
    imputed,
    review,
    indexes,
    cells,
    outcome_registry,
    dataschema,
    settings,
    tiers = 1L
  )
  list(unchanged = FALSE, fits = fits, bands = bands)
}

#' Combine a dataset's fits by school-stage band, or take the main model's
#'
#' @param groups A list of `fit_stage1_stage_split()` results, one per
#'   group of imputations.
#' @param indexes The imputation numbers there should be.
#' @param main The dataset's combined main fits (`stage1_imputed`).
#' @param cells The model's cells.
#' @return The combined first-tier rows, one per band of a unit, with
#'   `parent_unit`, `school_stage`, `age_median` (the band's) and
#'   `refitted`: FALSE for the main model's slopes of a dataset whose
#'   units each sit in one band. NULL where there is none.
combine_stage_split <- function(groups, indexes, main, cells) {
  out <- combine_stage1_variant(groups, indexes, main, cells)
  if (is.null(out)) {
    return(NULL)
  }
  bands <- groups[[1]]$bands
  if (all(out$refitted)) {
    at <- match(out$unit, bands$unit)
  } else {
    # The main model's units, each of which is one band.
    whole <- bands[!grepl("\\|no stage$", bands$unit), ]
    at <- match(out$unit, whole$parent_unit)
    bands <- whole
  }
  out$parent_unit <- bands$parent_unit[at]
  out$school_stage <- bands$school_stage[at]
  out$age_median <- bands$age_median[at]
  out
}
