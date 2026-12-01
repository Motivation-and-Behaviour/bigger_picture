#' The items each unit's derived total was built from
#'
#' @param prepared A dataset's prepared tables, from
#'   `prepare_analysis_data()`.
#' @return One row per unit with a derived total: `unit`, and the unit's
#'   most common `total_source` and `total_rows`, the exposure rows used,
#'   separated by `|` (see `derive_total_screen()`).
list_total_items <- function(prepared) {
  exposures <- prepared$exposures
  if (is.null(exposures) || !"total_rows" %in% names(exposures)) {
    return(tibble::tibble(
      unit = character(),
      total_source = character(),
      total_rows = character()
    ))
  }
  rows <- tibble::tibble(
    unit = as.character(prepared$base$unit),
    total_source = as.character(exposures$total_source),
    total_rows = as.character(exposures$total_rows)
  )
  rows <- rows[!is.na(rows$total_source) & !is.na(rows$total_rows), ]
  counted <- dplyr::count(
    rows,
    .data$unit,
    .data$total_source,
    .data$total_rows
  )
  counted <- counted[order(counted$unit, -counted$n), ]
  counted <- counted[!duplicated(counted$unit), ]
  counted[c("unit", "total_source", "total_rows")]
}
