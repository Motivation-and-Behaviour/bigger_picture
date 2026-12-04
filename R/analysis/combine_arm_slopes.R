#' The datasets that record a trial arm
#'
#' Worked out from each dataset's mapping when the pipeline is defined, so
#' that the sensitivity analysis keeping every trial arm prepares and fits
#' only the trials.
#'
#' @param dataset_ids Dataset IDs.
#' @return The IDs whose `variables.csv` maps `rct_arm` with a status that
#'   is evaluated.
find_trial_datasets <- function(dataset_ids) {
  dataset_ids <- as.character(dataset_ids)
  maps_arm <- vapply(
    dataset_ids,
    function(id) {
      path <- fs::path(bp_harmonisation_dataset_dir(id), "variables.csv")
      if (!file.exists(path)) {
        return(FALSE)
      }
      variables <- utils::read.csv(
        path,
        colClasses = "character",
        check.names = FALSE
      )
      any(
        variables$target_variable %in%
          "rct_arm" &
          variables$status %in% bp_evaluated_statuses()
      )
    },
    logical(1)
  )
  dataset_ids[maps_arm]
}

#' The slopes of the analysis that keeps every trial arm
#'
#' The trials are prepared again with every arm kept and fitted with the
#' arm as a covariate; every other dataset has no arms and its slopes are
#' the main model's.
#'
#' @param arms The combined first-tier slopes of the trial datasets fitted
#'   with all arms.
#' @param main The main model's slopes from every dataset
#'   (`stage1_imputed_all`).
#' @param cells The model's cells.
#' @param trials The IDs of the trial datasets.
#' @return The first-tier slopes of every dataset for the model's cells,
#'   with `refitted`, TRUE for the trials.
combine_arm_slopes <- function(arms, main, cells, trials) {
  rest <- main[
    main$tier %in%
      1L &
      !main$dataset_id %in% as.character(trials) &
      paste(main$exposure, main$outcome) %in%
        paste(cells$exposure, cells$outcome),
  ]
  rest$refitted <- rep(FALSE, nrow(rest))
  if (!is.null(arms) && nrow(arms) > 0) {
    stray <- setdiff(unique(arms$dataset_id), as.character(trials))
    if (length(stray) > 0) {
      stop(
        "combine_arm_slopes(): slopes from a dataset that is not a trial: ",
        paste(stray, collapse = ", "),
        call. = FALSE
      )
    }
    arms$refitted <- rep(TRUE, nrow(arms))
  }
  dplyr::bind_rows(arms, rest)
}
