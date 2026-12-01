#' Whether the longitudinal slopes differ with the gap between waves
#'
#' For each model of the longitudinal strand, exposure and family, the
#' slopes of the family's specific outcomes are regressed on the years
#' between the two waves each was fitted on, with a term for each specific
#' outcome. The working model is the tree's (`fit_tree_model()`), with a
#' dataset's pairs of waves in the place of its units as in
#' `pool_longitudinal()`, and inference is robust to the dependence of a
#' dataset's slopes. Slopes are aligned and in SD per hour a day, so the
#' trend is in SD per hour per year of gap.
#'
#' Most of the variation in the gap is between datasets, which differ in
#' much else, and a dataset's longer gaps are also its older children: a
#' trend says the slopes differ between shorter and longer follow-ups in
#' these studies, not that an association fades or grows with time.
#'
#' It runs where the minimum number of datasets give slopes whose gaps
#' span at least `min_span` years.
#'
#' @param estimates Rows of `fit_stage1_longitudinal()`.
#' @param outcome_registry The outcome registry.
#' @param settings From `analysis_settings()`.
#' @param models The strand's models to regress.
#' @param min_span The fewest years the gaps must span.
#' @return One row per model, exposure and family: `model`, `exposure`,
#'   `family`, the counts, `lag_min` and `lag_max`, `per_year` with its
#'   95% interval and `df`, and `status` (`estimated`, `too few studies to
#'   say`, or why it was not fitted).
trend_by_lag <- function(
  estimates,
  outcome_registry,
  settings = default_analysis_settings(),
  models = c("lagged", "within"),
  min_span = 1
) {
  if (is.null(estimates) || nrow(estimates) == 0) {
    return(tibble::tibble())
  }
  estimates <- estimates[estimates$model %in% models, ]
  out <- lapply(split(estimates, estimates$model), function(rows) {
    effects <- tree_effects(rows, outcome_registry, settings)
    effects <- effects[effects$pools & !is.na(effects$lag_years), ]
    if (nrow(effects) == 0) {
      return(NULL)
    }
    effects <- effects[
      order(effects$exposure, effects$family, effects$node, effects$unit),
    ]
    groups <- split(effects, paste(effects$exposure, effects$family))
    dplyr::bind_rows(lapply(groups, function(group) {
      result <- trend_by_lag_group(group, settings, min_span)
      result$model <- rows$model[1]
      result$exposure <- group$exposure[1]
      result$family <- group$family[1]
      result
    }))
  })
  out <- dplyr::bind_rows(out)
  if (nrow(out) == 0) {
    return(tibble::tibble())
  }
  dplyr::relocate(out, "model", "exposure", "family")
}

#' The trend over the gap between waves in one family's aligned slopes
#'
#' @param effects Rows from `tree_effects()` for one model, exposure and
#'   family, with `lag_years`.
#' @param settings From `analysis_settings()`.
#' @param min_span The fewest years the gaps must span.
#' @return A one-row tibble: see `trend_by_lag()`.
trend_by_lag_group <- function(
  effects,
  settings = default_analysis_settings(),
  min_span = 1
) {
  k_datasets <- dplyr::n_distinct(effects$dataset_id)
  result <- function(status, ...) {
    values <- list(
      k_datasets = k_datasets,
      k_units = dplyr::n_distinct(effects$unit),
      k_slopes = nrow(effects),
      k_nodes = dplyr::n_distinct(effects$node),
      lag_min = min(effects$lag_years),
      lag_max = max(effects$lag_years),
      per_year = NA_real_,
      ci_low = NA_real_,
      ci_high = NA_real_,
      df = NA_real_,
      status = status
    )
    extra <- list(...)
    values[names(extra)] <- extra
    tibble::as_tibble(values)
  }
  if (k_datasets < settings$min_datasets) {
    return(result("insufficient data"))
  }
  if (diff(range(effects$lag_years)) < min_span) {
    return(result("the gaps span too few years"))
  }
  terms <- "lag_years"
  if (dplyr::n_distinct(effects$node) > 1) {
    effects$adjusted_for <- factor(effects$node)
    terms <- c(terms, "adjusted_for")
  }
  mods <- stats::as.formula(paste("~", paste(terms, collapse = " + ")))
  design <- stats::model.matrix(mods, effects)
  if (qr(design)$rank < ncol(design)) {
    return(result("gap not separable from the specific outcomes"))
  }
  working <- fit_tree_model(effects, NULL, settings, mods = mods)
  if (is.character(working)) {
    return(result(paste("model failed:", working)))
  }
  robust <- tryCatch(
    as.data.frame(clubSandwich::conf_int(
      working$fit,
      vcov = "CR2",
      cluster = working$data$dataset_id
    )),
    error = function(e) conditionMessage(e)
  )
  if (is.character(robust)) {
    return(result(paste("robust inference failed:", robust)))
  }
  rownames(robust) <- rownames(working$fit$b)
  df <- robust["lag_years", "df"]
  if (is.na(df) || is.na(robust["lag_years", "SE"])) {
    return(result("robust inference failed: no degrees of freedom"))
  }
  result(
    if (df < settings$min_robust_df) "too few studies to say" else "estimated",
    per_year = robust["lag_years", "beta"],
    ci_low = robust["lag_years", "CI_L"],
    ci_high = robust["lag_years", "CI_U"],
    df = df
  )
}

#' The trends over the gap between waves as rows for the results table
#'
#' @param trends Rows of `trend_by_lag()`.
#' @return A tibble shaped like `moderator_tests()`'s, one row per test,
#'   for the model `longitudinal_by_lag`.
lag_tests <- function(trends) {
  if (is.null(trends) || nrow(trends) == 0) {
    return(tibble::tibble())
  }
  se <- (trends$ci_high - trends$ci_low) / (2 * stats::qt(0.975, trends$df))
  run <- trends$status %in% c("estimated", "too few studies to say")
  tibble::tibble(
    model_name = "longitudinal_by_lag",
    exposure = trends$exposure,
    level = "L0",
    family = trends$family,
    node = NA_character_,
    moderator = "lag_years",
    term = paste(trends$model, "slopes per year of gap"),
    effect_measure = "sd_per_hour_per_year",
    estimate = trends$per_year,
    ci_low = trends$ci_low,
    ci_high = trends$ci_high,
    df = trends$df,
    p_test = ifelse(
      run,
      2 * stats::pt(-abs(trends$per_year / se), trends$df),
      NA_real_
    ),
    status = ifelse(trends$status %in% "estimated", "pooled", trends$status)
  )
}
