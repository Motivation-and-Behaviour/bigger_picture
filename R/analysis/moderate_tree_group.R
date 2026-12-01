#' Whether a specific outcome's slopes differ between the levels of a label
#'
#' Fits the working model of `pool_tree_group()` with one mean per level of
#' a categorical moderator, and tests whether the means are equal with a
#' robust small-sample test clustered on dataset. A level enters only with
#' the minimum number of datasets, and the comparison needs two such levels.
#'
#' Most datasets have one level of a moderator, so the comparison is mostly
#' between datasets, which also differ in country, age and instrument: a
#' difference says the slopes differ between kinds of study, not that the
#' label is the cause. `k_datasets_several` counts the datasets with more
#' than one of the compared levels, which is what a within-study comparison
#' would rest on, and `largest_dataset_share` is the share of the compared
#' slopes that one dataset supplies.
#'
#' The comparison has little power: for a true difference of one smallest
#' effect of interest it found the difference about a third of the time in
#' designs like the development cells'. A test that does not reject is not
#' evidence of no difference. P-values here are not adjusted for the number
#' of comparisons.
#'
#' For a family, the slopes of several specific outcomes are compared at
#' once, and the specific outcomes differ in their own right, so the model
#' also has a term for each specific outcome (`adjust`). The levels' means
#' then belong to one specific outcome and are not reported: only their
#' difference and the test are. A moderator that sorts the slopes exactly
#' as the specific outcomes do cannot be told apart from them, and is not
#' tested.
#'
#' In a family a level's datasets are counted only in the specific outcomes
#' that hold another compared level, because only those slopes inform the
#' comparison once each specific outcome has its own term: a level seen in
#' many datasets, but never beside another level in one specific outcome,
#' compares nothing. The levels are tested equal with the jackknife form of
#' the robust variance, as a family's estimate is (DR-0014). Where every
#' slope that informs the comparison sits in one specific outcome, the test
#' is that specific outcome's own and is not run again for the family. The
#' family's model holds only the specific outcomes that inform the
#' comparison.
#'
#' @param effects Rows from `tree_moderators()` for one group.
#' @param moderator The name of a moderator column.
#' @param adjust A column whose values each get a term of their own, or
#'   NULL.
#' @param correlations See `tree_covariance()`.
#' @param settings From `analysis_settings()`.
#' @return One row per level (one row with an NA level where no slope has
#'   the label): its datasets and slopes, `estimate` with a robust `se`,
#'   `df` and 95% interval, and `level_status`; and on every row the number
#'   of levels compared, `equal_p` (the test that the levels' means are
#'   equal) with its degrees of freedom and `test_status` (`tested`, or `too
#'   few studies to say` under the minimum degrees of freedom), for two levels the
#'   `difference` with its interval and `difference_of` naming which level
#'   is taken from which, and `status`.
moderate_tree_group <- function(
  effects,
  moderator,
  correlations = NULL,
  settings = default_analysis_settings(),
  adjust = NULL
) {
  effects$level <- as.character(effects[[moderator]])
  effects <- effects[!is.na(effects$level), ]
  counts <- dplyr::summarise(
    dplyr::group_by(effects, .data$level),
    k_datasets = dplyr::n_distinct(.data$dataset_id),
    k_slopes = dplyr::n(),
    .groups = "drop"
  )
  counts <- counts[order(counts$level), ]
  informing <- NULL
  if (is.null(adjust)) {
    enough <- counts$level[counts$k_datasets >= settings$min_datasets]
  } else {
    chosen <- family_levels(effects, adjust, settings$min_datasets)
    enough <- sort(chosen$levels)
    informing <- chosen$informing
    counts$k_datasets_informing <- unname(
      chosen$k_datasets[counts$level]
    )
  }
  compared <- effects[effects$level %in% enough, ]
  per_dataset <- tapply(compared$level, compared$dataset_id, dplyr::n_distinct)
  out <- counts
  out$estimate <- NA_real_
  out$se <- NA_real_
  out$df <- NA_real_
  out$ci_low <- NA_real_
  out$ci_high <- NA_real_
  out$level_status <- ifelse(
    out$level %in% enough,
    NA_character_,
    "insufficient data"
  )
  out$k_levels <- length(enough)
  out$k_datasets_several <- sum(per_dataset > 1)
  out$largest_dataset_share <- if (nrow(compared) == 0) {
    NA_real_
  } else {
    max(table(compared$dataset_id)) / nrow(compared)
  }
  out$equal_p <- NA_real_
  out$equal_df <- NA_real_
  out$test_status <- NA_character_
  out$difference_of <- NA_character_
  out$difference <- NA_real_
  out$difference_ci_low <- NA_real_
  out$difference_ci_high <- NA_real_
  out$difference_df <- NA_real_
  finish <- function(status) {
    out$status <- rep(status, nrow(out))
    out
  }
  if (nrow(out) == 0) {
    out <- out[NA_integer_, ]
    out$k_datasets <- 0L
    out$k_slopes <- 0L
    out$k_levels <- 0L
    out$k_datasets_several <- 0L
    return(finish("no slope has this label"))
  }
  if (length(enough) < 2) {
    # In a family, levels that never share a specific outcome cannot be
    # told apart from the specific outcomes themselves.
    apart <- !is.null(adjust) &&
      sum(counts$k_datasets >= settings$min_datasets) >= 2 &&
      all(tapply(effects$level, effects[[adjust]], dplyr::n_distinct) < 2)
    return(finish(
      if (apart) {
        "moderator not separable from the specific outcomes"
      } else {
        "fewer than two levels with enough datasets"
      }
    ))
  }
  if (!is.null(informing) && length(informing) == 1) {
    return(finish("the comparison is one specific outcome's"))
  }

  used <- compared
  # A family's model holds the specific outcomes that inform the
  # comparison. One that holds a single compared level adds only its own
  # term, and where its slopes come from one dataset the jackknife
  # variance cannot be computed with it in the model.
  if (!is.null(informing)) {
    used <- used[used[[adjust]] %in% informing, ]
  }
  used$level <- factor(used$level, levels = enough)
  adjusting <- !is.null(adjust) && dplyr::n_distinct(used[[adjust]]) > 1
  mods <- ~ 0 + level
  if (adjusting) {
    used$adjusted_for <- factor(used[[adjust]])
    mods <- ~ 0 + level + adjusted_for
    design <- stats::model.matrix(mods, used)
    if (qr(design)$rank < ncol(design)) {
      return(finish("moderator not separable from the specific outcomes"))
    }
  }
  working <- fit_tree_model(used, correlations, settings, mods = mods)
  if (is.character(working)) {
    return(finish(paste("model failed:", working)))
  }
  cluster <- working$data$dataset_id
  robust <- tryCatch(
    clubSandwich::conf_int(working$fit, vcov = "CR2", cluster = cluster),
    error = function(e) conditionMessage(e)
  )
  if (is.character(robust)) {
    return(finish(paste("robust inference failed:", robust)))
  }
  at <- match(enough, out$level)
  own <- seq_along(enough)
  if (adjusting) {
    out$level_status[at] <- "compared"
  } else {
    out$estimate[at] <- robust$beta[own]
    out$se[at] <- robust$SE[own]
    out$df[at] <- robust$df[own]
    out$ci_low[at] <- robust$CI_L[own]
    out$ci_high[at] <- robust$CI_U[own]
    out$level_status[at] <- ifelse(
      robust$df[own] < settings$min_robust_df,
      "too few studies to say",
      "estimated"
    )
  }
  # A family's test uses the jackknife form, as its estimate does.
  form <- if (adjusting) "CR3" else "CR2"
  equal <- tryCatch(
    clubSandwich::Wald_test(
      working$fit,
      constraints = clubSandwich::constrain_equal(seq_along(enough)),
      vcov = form,
      cluster = cluster,
      test = "HTZ"
    ),
    error = function(e) NULL
  )
  if (!is.null(equal)) {
    out$equal_p <- equal$p_val[1]
    out$equal_df <- equal$df_denom[1]
  }
  if (length(enough) == 2) {
    contrast <- tryCatch(
      clubSandwich::linear_contrast(
        working$fit,
        vcov = form,
        cluster = cluster,
        contrasts = matrix(
          c(-1, 1, rep(0, nrow(robust) - 2)),
          nrow = 1
        )
      ),
      error = function(e) NULL
    )
    if (!is.null(contrast)) {
      out$difference_of <- paste(enough[2], "minus", enough[1])
      out$difference <- contrast$Est[1]
      out$difference_ci_low <- contrast$CI_L[1]
      out$difference_ci_high <- contrast$CI_U[1]
      out$difference_df <- contrast$df[1]
    }
  }
  out$test_status <- if (all(is.na(out$equal_p))) {
    "could not be tested"
  } else if (out$equal_df[1] < settings$min_robust_df) {
    "too few studies to say"
  } else {
    "tested"
  }
  finish("compared")
}

#' The levels a family's comparison can use
#'
#' A level enters with the minimum number of datasets, counted only in the
#' specific outcomes that hold another compared level. Dropping a level can
#' leave another without a level beside it, so the levels are settled by
#' repeating the count until none drops.
#'
#' @param effects Slopes with `level`, `dataset_id` and the column named
#'   by `within`.
#' @param within The column that names the specific outcome.
#' @param min_datasets The fewest datasets a level needs.
#' @return A list: `levels`, the levels compared; `informing`, the specific
#'   outcomes that hold two or more of them; and `k_datasets`, named by
#'   level, each level's datasets in those specific outcomes (for a level
#'   not compared, as counted when it dropped out).
family_levels <- function(effects, within, min_datasets) {
  levels <- unique(effects$level)
  counted <- stats::setNames(rep(0L, length(levels)), levels)
  informing <- character()
  repeat {
    rows <- effects[effects$level %in% levels, ]
    held <- tapply(rows$level, rows[[within]], dplyr::n_distinct)
    informing <- names(held)[held >= 2]
    rows <- rows[rows[[within]] %in% informing, ]
    k <- vapply(
      levels,
      function(level) {
        dplyr::n_distinct(rows$dataset_id[rows$level == level])
      },
      integer(1)
    )
    counted[levels] <- k
    keep <- levels[k >= min_datasets]
    if (length(keep) == length(levels)) {
      break
    }
    levels <- keep
    if (length(levels) < 2) {
      levels <- character()
      informing <- character()
      break
    }
  }
  list(levels = levels, informing = informing, k_datasets = counted)
}
