#' Read the list of datasets dated by a publication
#'
#' A dataset's collection year comes from its rows, its documentation or
#' the investigators' own account of the fieldwork where any of those
#' dates it. Where none does, the year is that of the earliest publication
#' reporting the data, or of an earlier received or submission date where
#' one is printed (DR-0005, step 4). That year says only when collection
#' had ended. `publication_years.csv` lists the datasets dated that way,
#' read from their mapping notes and confirmed by the project lead, so that
#' a sensitivity analysis can leave them out.
#'
#' The list is a file of its own, not a column of `datasets.csv`, because
#' every per-dataset target reads its dataset's row of that file and a new
#' column there would rebuild them all.
#'
#' @param path Path to `publication_years.csv`.
#' @param datasets The table from `read_analysis_datasets()`, to check the
#'   IDs against; NULL to skip the check.
#' @return A tibble of `dataset_id` and `notes`.
read_publication_years <- function(
  path = bp_publication_years_path(),
  datasets = NULL
) {
  listed <- read_registry_csv(path, c("dataset_id", "notes"))
  listed$dataset_id <- as.character(listed$dataset_id)
  fail <- function(...) stop(basename(path), ": ", ..., call. = FALSE)
  if (anyNA(listed$dataset_id) || anyDuplicated(listed$dataset_id) > 0) {
    fail("`dataset_id` is blank or repeats")
  }
  if (!is.null(datasets)) {
    unknown <- setdiff(listed$dataset_id, as.character(datasets$dataset_id))
    if (length(unknown) > 0) {
      fail(
        "not in datasets.csv: ",
        paste(unknown, collapse = ", ")
      )
    }
  }
  listed
}

#' How the year trend changes without the datasets dated by a publication
#'
#' Sets each trend over collection years fitted without those datasets
#' beside the trend from every dataset. These are the same tests run on
#' fewer datasets, so they are a comparison and not rows of the results
#' table.
#'
#' @param main Rows of `trend_tree()` from every dataset.
#' @param recorded Rows of `trend_tree()` without the datasets dated by a
#'   publication.
#' @return One row per exposure and specific outcome or family: the
#'   between-dataset trend per decade with its interval, degrees of
#'   freedom, status and datasets from each, `datasets_removed`, and
#'   `shift`, the difference in the main trend's standard errors.
compare_year_trends <- function(main, recorded) {
  keys <- c("exposure", "tree_level", "family", "node")
  take <- c(
    "k_datasets",
    "between_per_decade",
    "between_ci_low",
    "between_ci_high",
    "between_df",
    "between_status",
    "status"
  )
  if (is.null(main) || nrow(main) == 0) {
    return(tibble::tibble())
  }
  without <- if (is.null(recorded) || nrow(recorded) == 0) {
    main[0, c(keys, take)]
  } else {
    recorded[c(keys, take)]
  }
  names(without) <- c(keys, paste0("recorded_", take))
  out <- dplyr::left_join(main[c(keys, take)], without, by = keys)
  out$datasets_removed <- out$k_datasets - out$recorded_k_datasets
  se <- (out$between_ci_high - out$between_ci_low) /
    (2 * stats::qt(0.975, out$between_df))
  out$shift <- (out$recorded_between_per_decade - out$between_per_decade) / se
  out
}
