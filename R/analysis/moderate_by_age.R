#' The trend in a pooled association over age, up the outcome tree
#'
#' Moderation by age (H5a, registered as exploratory). The slopes of units
#' split into school-stage bands (`combine_stage_split()`) are regressed
#' on the median age of each band's children, for each exposure within a
#' specific outcome (L1) and within a family across its specific outcomes
#' (L0). Age is split in three, so that the kinds of information are
#' labelled apart:
#'
#' - within units: a band's age less the mean age of its unit's bands. The
#'   bands of one unit are one wave of one dataset in one country, so they
#'   share its instrument, sample and period: this part compares like with
#'   like, and is the firmer evidence;
#' - between a dataset's units: the unit's mean age less its dataset's. In
#'   a panel this is the same children at later waves, where age moves
#'   with the collection year, with who has left the study and with any
#'   change of instrument, so it is in the model, is reported as a
#'   description and is not tested, as the within-series trend over years
#'   is not;
#' - between datasets: the mean age of a dataset's bands. Datasets of
#'   older and younger children differ in much else.
#'
#' The working model is the tree's (`fit_tree_model()`), with a term for
#' each specific outcome at L0, and inference is robust and clustered on
#' dataset. Slopes are aligned and in SD per hour a day, so a trend is in
#' SD per hour per year of age.
#'
#' @param estimates Rows of `combine_stage_split()` for every dataset.
#' @param outcome_registry The outcome registry.
#' @param correlations From `stage1_correlations()`, by whole unit.
#' @param settings From `analysis_settings()`.
#' @return One row per exposure and specific outcome or family
#'   (`tree_level` L1 or L0): the datasets, bands and slopes, how many
#'   datasets have a unit with bands of different ages
#'   (`k_datasets_within`), each part's trend per year (`within_`,
#'   `units_` and `between_`) with its robust interval, degrees of freedom
#'   and status, and `status`.
moderate_by_age <- function(
  estimates,
  outcome_registry,
  correlations = NULL,
  settings = default_analysis_settings()
) {
  effects <- tree_effects(estimates, outcome_registry, settings)
  effects <- effects[effects$pools & !is.na(effects$age_median), ]
  if (nrow(effects) == 0) {
    return(tibble::tibble())
  }
  correlations <- band_correlations(
    correlations,
    dplyr::distinct(effects[c("unit", "parent_unit")])
  )
  effects <- effects[
    order(effects$exposure, effects$family, effects$node, effects$unit),
  ]
  groups <- c(
    lapply(
      split(effects, paste(effects$exposure, effects$node)),
      function(rows) list(rows = rows, level = "L1")
    ),
    lapply(
      split(effects, paste(effects$exposure, effects$family, "L0")),
      function(rows) list(rows = rows, level = "L0")
    )
  )
  # A family whose slopes all sit in one specific outcome has that
  # specific outcome's trend, and is not fitted twice.
  groups <- Filter(
    function(group) {
      group$level == "L1" || dplyr::n_distinct(group$rows$node) > 1
    },
    groups
  )
  out <- lapply(groups, function(group) {
    rows <- group$rows
    own <- correlations
    if ("exposure" %in% names(own)) {
      own <- own[own$exposure %in% rows$exposure[1], ]
    }
    family_level <- group$level == "L0"
    result <- moderate_by_age_group(
      rows,
      own,
      settings,
      adjust = if (family_level) "node"
    )
    result$exposure <- rows$exposure[1]
    result$tree_level <- group$level
    result$family <- rows$family[1]
    result$node <- if (family_level) NA_character_ else rows$node[1]
    result
  })
  dplyr::relocate(
    dplyr::bind_rows(out),
    "exposure",
    "tree_level",
    "family",
    "node"
  )
}

# A whole unit's correlations between outcome rows' slopes, given to each
# of its bands.
band_correlations <- function(correlations, bands) {
  if (is.null(correlations) || nrow(correlations) == 0) {
    return(correlations)
  }
  out <- dplyr::inner_join(
    correlations,
    bands,
    by = c(unit = "parent_unit"),
    relationship = "many-to-many"
  )
  out$unit <- out$unit.y
  out$unit.y <- NULL
  out
}

#' The trend over age in one group of aligned slopes
#'
#' @param effects Rows from `tree_effects()` for one group, with
#'   `age_median` and `parent_unit`.
#' @param correlations See `tree_covariance()`.
#' @param settings From `analysis_settings()`.
#' @param adjust A column whose values each get a term of their own (the
#'   specific outcome, for a family), or NULL.
#' @return A one-row tibble; see `moderate_by_age()`.
moderate_by_age_group <- function(
  effects,
  correlations = NULL,
  settings = default_analysis_settings(),
  adjust = NULL
) {
  k_datasets <- dplyr::n_distinct(effects$dataset_id)
  # A unit's and a dataset's mean age are over their bands, each counted
  # once.
  bands <- dplyr::distinct(
    effects[c("dataset_id", "parent_unit", "unit", "age_median")]
  )
  of_dataset <- tapply(bands$age_median, bands$dataset_id, mean)
  of_unit <- tapply(bands$age_median, bands$parent_unit, mean)
  effects$age_between <- unname(of_dataset[effects$dataset_id])
  effects$age_units <- unname(of_unit[effects$parent_unit]) -
    effects$age_between
  effects$age_within <- effects$age_median -
    unname(of_unit[effects$parent_unit])
  spread <- tapply(bands$age_median, bands$parent_unit, function(age) {
    diff(range(age))
  })
  dataset_of <- bands$dataset_id[match(names(spread), bands$parent_unit)]
  k_within <- dplyr::n_distinct(dataset_of[spread > 0])
  result <- function(status, ...) {
    values <- list(
      k_datasets = k_datasets,
      k_datasets_within = as.integer(k_within),
      k_units = dplyr::n_distinct(effects$unit),
      k_slopes = nrow(effects),
      age_low = min(effects$age_median),
      age_high = max(effects$age_median),
      within_per_year = NA_real_,
      within_ci_low = NA_real_,
      within_ci_high = NA_real_,
      within_df = NA_real_,
      within_status = NA_character_,
      units_per_year = NA_real_,
      units_ci_low = NA_real_,
      units_ci_high = NA_real_,
      units_df = NA_real_,
      units_status = NA_character_,
      between_per_year = NA_real_,
      between_ci_low = NA_real_,
      between_ci_high = NA_real_,
      between_df = NA_real_,
      between_status = NA_character_,
      status = status
    )
    extra <- list(...)
    values[names(extra)] <- extra
    tibble::as_tibble(values)
  }
  if (k_datasets < settings$min_datasets) {
    return(result("insufficient data"))
  }
  varies <- function(values) diff(range(values)) > 1e-8
  terms <- c(
    if (k_within > 0) "age_within",
    if (varies(effects$age_units)) "age_units",
    if (varies(effects$age_between)) "age_between"
  )
  if (length(terms) == 0) {
    return(result("age does not vary"))
  }
  if (!is.null(adjust) && dplyr::n_distinct(effects[[adjust]]) > 1) {
    effects$adjusted_for <- factor(effects[[adjust]])
    terms <- c(terms, "adjusted_for")
  }
  mods <- stats::as.formula(paste("~", paste(terms, collapse = " + ")))
  design <- stats::model.matrix(mods, effects)
  if (qr(design)$rank < ncol(design)) {
    return(result("age not separable from the model's other terms"))
  }
  working <- fit_tree_model(effects, correlations, settings, mods = mods)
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
  pick <- function(term, column) {
    if (term %in% rownames(robust)) robust[term, column] else NA_real_
  }
  state <- function(term) {
    df <- pick(term, "df")
    dplyr::case_when(
      is.na(df) ~ "not estimated",
      df < settings$min_robust_df ~ "too few studies to say",
      .default = "estimated"
    )
  }
  result(
    "fitted",
    within_per_year = pick("age_within", "beta"),
    within_ci_low = pick("age_within", "CI_L"),
    within_ci_high = pick("age_within", "CI_U"),
    within_df = pick("age_within", "df"),
    within_status = state("age_within"),
    units_per_year = pick("age_units", "beta"),
    units_ci_low = pick("age_units", "CI_L"),
    units_ci_high = pick("age_units", "CI_U"),
    units_df = pick("age_units", "df"),
    units_status = state("age_units"),
    between_per_year = pick("age_between", "beta"),
    between_ci_low = pick("age_between", "CI_L"),
    between_ci_high = pick("age_between", "CI_U"),
    between_df = pick("age_between", "df"),
    between_status = state("age_between")
  )
}

#' The age trends as tests of the results table
#'
#' @param trends Rows of `moderate_by_age()`.
#' @return Two rows per group, the trend within units and the trend
#'   between datasets, in the columns of `moderator_tests()`. The trend
#'   between a dataset's units is a description and is not tested.
age_tests <- function(trends) {
  if (is.null(trends) || nrow(trends) == 0) {
    return(tibble::tibble())
  }
  part <- function(name, label) {
    estimate <- trends[[paste0(name, "_per_year")]]
    low <- trends[[paste0(name, "_ci_low")]]
    high <- trends[[paste0(name, "_ci_high")]]
    df <- trends[[paste0(name, "_df")]]
    state <- trends[[paste0(name, "_status")]]
    se <- (high - low) / (2 * stats::qt(0.975, df))
    run <- state %in% c("estimated", "too few studies to say")
    tibble::tibble(
      model_name = "moderation_age",
      exposure = trends$exposure,
      level = trends$tree_level,
      family = trends$family,
      node = trends$node,
      moderator = "school_stage",
      term = label,
      effect_measure = "sd_per_hour_per_year",
      k_datasets = if (name == "within") {
        trends$k_datasets_within
      } else {
        trends$k_datasets
      },
      k_units = trends$k_units,
      estimate = estimate,
      ci_low = low,
      ci_high = high,
      df = df,
      p_test = ifelse(run, 2 * stats::pt(-abs(estimate / se), df), NA_real_),
      status = dplyr::case_when(
        state %in% "estimated" ~ "pooled",
        state %in% "too few studies to say" ~ "too few studies to say",
        trends$status %in% "fitted" ~ "not estimated",
        .default = trends$status
      )
    )
  }
  dplyr::bind_rows(
    part("within", "per year of age within units"),
    part("between", "per year of age between datasets")
  )
}

#' Pool the slopes of each school-stage band up the outcome tree
#'
#' The association by NSW school stage: each stage's bands are pooled on
#' their own, exactly as the main slopes are (`pool_tree()`). These are
#' reported as estimates by stage; whether the association changes with
#' age is tested by `moderate_by_age()`.
#'
#' @inheritParams moderate_by_age
#' @return The rows of `pool_tree()` for each stage, with `school_stage`.
pool_tree_by_stage <- function(
  estimates,
  outcome_registry,
  correlations = NULL,
  settings = default_analysis_settings()
) {
  estimates <- estimates[!is.na(estimates$school_stage), ]
  if (nrow(estimates) == 0) {
    return(tibble::tibble())
  }
  correlations <- band_correlations(
    correlations,
    dplyr::distinct(estimates[c("unit", "parent_unit")])
  )
  stages <- settings$school_stage_labels %||%
    sort(unique(estimates$school_stage))
  out <- lapply(intersect(stages, estimates$school_stage), function(stage) {
    pooled <- pool_tree(
      estimates[estimates$school_stage %in% stage, ],
      outcome_registry,
      correlations,
      settings
    )
    if (nrow(pooled) == 0) {
      return(NULL)
    }
    pooled$school_stage <- rep(stage, nrow(pooled))
    pooled
  })
  out <- dplyr::bind_rows(out)
  if (nrow(out) == 0) {
    return(out)
  }
  dplyr::relocate(out, "school_stage", .after = "exposure")
}
