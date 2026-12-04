#' The screen-time values a dataset has over the plausibility limit
#'
#' The preparation step sets screen use over the limit to missing
#' (DR-0011). The sensitivity analysis that keeps those values needs them
#' back, so they are listed here from the harmonised rows, by the row of
#' the prepared tables they belong to, with nothing else kept. A value at
#' a wave where an analysis exception leaves its row out is not listed:
#' the exception still applies.
#'
#' @param harmonised A dataset's harmonised tibble.
#' @param info The dataset's row from `analysis_dataset_info()`.
#' @param exposure_registry The exposure registry.
#' @param exceptions The dataset's analysis exceptions.
#' @param settings From `analysis_settings()`.
#' @return A tibble of `row` (the row of the dataset's prepared tables),
#'   `variable` and `value`, with `rows`, the number of rows the prepared
#'   tables have, as an attribute; no rows where the dataset is not
#'   included or has no such value.
list_over_limit <- function(
  harmonised,
  info,
  exposure_registry,
  exceptions = NULL,
  settings = default_analysis_settings()
) {
  none <- tibble::tibble(
    row = integer(),
    variable = character(),
    value = numeric()
  )
  rows <- included_rows(harmonised, info, primary_only = TRUE)
  rm(harmonised)
  if (is.null(rows)) {
    return(structure(none, rows = 0L))
  }
  hours <- intersect(
    exposure_registry$variable_name[exposure_registry$unit %in% "hours"],
    names(rows)
  )
  # The base table's row rules, with only the columns they read.
  keep <- prepare_base(
    rows,
    info,
    c("age_years", "country", "data_year"),
    settings
  )$keep
  wave <- as.character(rows$wave)[keep]
  excluded <- if (is.null(exceptions)) {
    NULL
  } else {
    exceptions[exceptions$action %in% "exclude", ]
  }
  found <- lapply(hours, function(variable) {
    values <- as.numeric(rows[[variable]])[keep]
    over <- !is.na(values) & values > settings$exposure_max_hours
    at <- excluded$wave[excluded$variable_name %in% variable]
    if (length(at) > 0) {
      over <- over & !(anyNA(at) | wave %in% at)
    }
    tibble::tibble(
      row = which(over),
      variable = rep(variable, sum(over)),
      value = values[over]
    )
  })
  structure(dplyr::bind_rows(c(list(none), found)), rows = sum(keep))
}
