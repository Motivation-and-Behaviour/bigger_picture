#' The total as an average of a unit's content-class slopes
#'
#' The sensitivity analysis that takes Tier 1 as a stage 2 average across
#' content classes in place of summing the classes' hours: for each unit
#' and outcome row, the plain average of the slopes of the content classes
#' fitted there, pooled afterwards as the total's slopes are.
#'
#' A unit's class slopes are fitted on the same children, so their errors
#' are correlated. That correlation is not estimated; the tree's default
#' correlation is used for every pair, as it is for two outcome rows whose
#' correlation is not known. A unit and outcome with one class fitted has
#' no average and is left out.
#'
#' @param estimates Stage 1 rows, from `fit_stage1()`.
#' @param classes The content-class exposure rows.
#' @param settings From `analysis_settings()`.
#' @return One row per unit and outcome row with two or more class slopes,
#'   shaped like `estimates`: `exposure` is the total's name, so that the
#'   rows pool and are read as the total's; `estimate` and `se` are the
#'   average's; `k_classes` counts the classes averaged.
average_class_slopes <- function(
  estimates,
  classes,
  settings = default_analysis_settings()
) {
  fitted <- estimates[
    estimates$exposure %in%
      classes &
      estimates$status %in% "fitted" &
      !is.na(estimates$estimate) &
      !is.na(estimates$se),
  ]
  if (nrow(fitted) == 0) {
    return(fitted)
  }
  r <- settings$tree_default_correlation
  groups <- split(
    seq_len(nrow(fitted)),
    paste(fitted$unit, fitted$outcome, sep = "\r")
  )
  out <- lapply(groups, function(index) {
    k <- length(index)
    if (k < 2) {
      return(NULL)
    }
    rows <- fitted[index, ]
    if (dplyr::n_distinct(rows$effect_measure) > 1) {
      stop(
        "average_class_slopes(): a unit's class slopes for one outcome ",
        "row are on different scales.",
        call. = FALSE
      )
    }
    correlation <- matrix(r, k, k)
    diag(correlation) <- 1
    covariance <- correlation * outer(rows$se, rows$se)
    row <- rows[1, ]
    row$exposure <- bp_total_exposure()
    row$estimate <- mean(rows$estimate)
    row$se <- sqrt(sum(covariance)) / k
    row$k_classes <- k
    row
  })
  dplyr::bind_rows(out)
}
