#' Plain names and a reading order for rows of pooled results
#'
#' Adds what a report table needs beside a result: the screen measure, the
#' outcome family and the specific outcome in plain words, each as a factor
#' in the order a report presents them (total screen use first, then the
#' content classes; families and specific outcomes as the outcome tree
#' lists them).
#'
#' @param table Rows with `exposure` and `family`, and `node` where there
#'   is one.
#' @param outcome_registry The outcome registry.
#' @param exposure_registry The exposure registry.
#' @return `table` with `measure`, `family_label` and `outcome_label`,
#'   sorted by them.
label_report_rows <- function(table, outcome_registry, exposure_registry) {
  if (is.null(table) || nrow(table) == 0) {
    return(tibble::tibble())
  }
  tree <- outcome_registry$tree
  measures <- label_report_measure(table$exposure, exposure_registry)
  # A measure the registry does not name keeps its own name.
  measures <- dplyr::coalesce(measures, table$exposure)
  known <- stats::na.omit(label_report_measure(
    c(bp_total_exposure(), exposure_registry$variable_name),
    exposure_registry
  ))
  table$measure <- factor(measures, levels = unique(c(known, measures)))
  families <- tree$label[tree$level %in% "L0"]
  family <- tree$label[match(table$family, tree$node)]
  table$family_label <- factor(family, levels = unique(c(families, family)))
  node <- if ("node" %in% names(table)) table$node else NA_character_
  outcome <- tree$label[match(node, tree$node)]
  table$outcome_label <- factor(
    outcome,
    levels = unique(c(tree$label[tree$level %in% "L1"], outcome))
  )
  table <- table[
    order(table$family_label, table$outcome_label, table$measure),
  ]
  dplyr::relocate(table, "measure", "family_label", "outcome_label")
}

#' The main results, arranged for a report
#'
#' The confirmatory two-stage models (overall screen use, then each content
#' class) from the results table, labelled and cut into the tables a
#' report's results section shows. Effects are on the contrast of 1
#' against 4 hours a day, in SD, positive where more screen use goes with a
#' better outcome.
#'
#' @param results From `assemble_results()`.
#' @param outcome_registry The outcome registry.
#' @param exposure_registry The exposure registry.
#' Beside each estimate the tables keep what a statistical reader asks
#' for: the robust degrees of freedom, the number of comparisons its
#' q-value carries (`k_total`), and for a specific outcome the spread of
#' the association between datasets (`contrast_tau`, an SD) and its 95%
#' prediction interval (`contrast_pi_low`, `contrast_pi_high`), all on the
#' same contrast. A family is a plain average of its specific outcomes, so
#' it has no spread of its own: it carries how many specific outcomes it
#' averages (`k_nodes`), how many of those have too few studies to say
#' (`k_nodes_thin`) and the test that they are equal (`nodes_differ_p`).
#'
#' @return A list of tibbles:
#'   - `families`: one row per screen measure and outcome family (L0);
#'   - `specific`: one row per screen measure and specific outcome (L1);
#'   - `rows`: the same by informant (L2) and by outcome row (L3), for an
#'     appendix;
#'   - `adjusted`: each content class adjusted for other screen use, beside
#'     its unadjusted estimate, for families and specific outcomes;
#'   - `predictions`: one row per registered prediction about a slope, with
#'     whether it was supported.
summarise_report_results <- function(
  results,
  outcome_registry,
  exposure_registry
) {
  label <- function(table) {
    label_report_rows(table, outcome_registry, exposure_registry)
  }
  shown <- c(
    "measure",
    "family_label",
    "outcome_label",
    "model_name",
    "exposure",
    "level",
    "family",
    "node",
    "informant",
    "outcome",
    "effect_measure",
    "k_datasets",
    "k_units",
    "estimate",
    "ci_low",
    "ci_high",
    "contrast_estimate",
    "contrast_low",
    "contrast_high",
    "df",
    "p",
    "q",
    "k_total",
    "contrast_tau",
    "contrast_pi_low",
    "contrast_pi_high",
    "k_nodes",
    "k_nodes_thin",
    "nodes_differ_p",
    "rating_label",
    "finding",
    "analysis_class",
    "hypothesis",
    "prediction",
    "prediction_supported",
    "equivalent",
    "warning",
    "note",
    "status"
  )
  # The spread between datasets and the prediction interval, on the
  # contrast the estimates are shown on.
  hours <- 3
  on_contrast <- c(
    contrast_tau = "tau_dataset",
    contrast_pi_low = "pi_low",
    contrast_pi_high = "pi_high"
  )
  for (column in names(on_contrast)) {
    source <- on_contrast[[column]]
    results[[column]] <- if (source %in% names(results)) {
      ifelse(
        is.na(results$contrast_estimate),
        NA_real_,
        hours * results[[source]]
      )
    } else {
      rep(NA_real_, nrow(results))
    }
  }
  primary <- results[
    results$model_name %in% c("tier1_total", "tier2_content"),
  ]
  at <- function(levels) {
    out <- label(primary[primary$level %in% levels, ])
    out[intersect(shown, names(out))]
  }
  key <- c("exposure", "level", "family", "node")
  adjusted <- results[
    results$model_name %in%
      "tier2_content_adjusted" &
      results$level %in% c("L0", "L1"),
  ]
  beside <- primary[c(
    key,
    "contrast_estimate",
    "contrast_low",
    "contrast_high",
    "status"
  )]
  names(beside)[5:8] <- paste0(
    "unadjusted_",
    c("estimate", "low", "high", "status")
  )
  adjusted <- label(dplyr::left_join(adjusted, beside, by = key))
  predictions <- at("L0")
  predictions <- predictions[!is.na(predictions$hypothesis), ]
  list(
    families = at("L0"),
    specific = at("L1"),
    rows = at(c("L2", "L3")),
    adjusted = adjusted[intersect(
      c(shown, paste0("unadjusted_", c("estimate", "low", "high", "status"))),
      names(adjusted)
    )],
    predictions = predictions[c(
      "hypothesis",
      "measure",
      "family_label",
      "prediction",
      "k_datasets",
      "contrast_estimate",
      "contrast_low",
      "contrast_high",
      "q",
      "equivalent",
      "prediction_supported",
      "rating_label",
      "status"
    )]
  )
}

#' The contrasts between content classes, arranged for a report
#'
#' H2 (DR-0021): each pair of content classes' pooled difference with its
#' interval, on the contrast of 1 against 4 hours a day, and the one test
#' per family that the differences from the reference class are all zero.
#' The pairs are estimates, not tests.
#'
#' @param contrast_pairs From `pool_class_contrasts()`.
#' @param results From `assemble_results()`.
#' @param outcome_registry The outcome registry.
#' @param exposure_registry The exposure registry.
#' @return A list of `pairs` (families and specific outcomes, with
#'   `first` and `second` naming the two classes: the estimate is the
#'   first's slope less the second's) and `tests` (one row per family).
summarise_report_contrasts <- function(
  contrast_pairs,
  results,
  outcome_registry,
  exposure_registry
) {
  tree <- outcome_registry$tree
  pairs <- contrast_pairs[contrast_pairs$level %in% c("L0", "L1"), ]
  if (nrow(pairs) > 0) {
    pairs$first <- label_report_measure(pairs$exposure_first, exposure_registry)
    pairs$second <- label_report_measure(
      pairs$exposure_second,
      exposure_registry
    )
    pairs$family_label <- tree$label[match(pairs$family, tree$node)]
    pairs$outcome_label <- tree$label[match(pairs$node, tree$node)]
    hours <- 3
    pairs$contrast_estimate <- hours * pairs$estimate
    pairs$contrast_low <- hours * pairs$ci_low
    pairs$contrast_high <- hours * pairs$ci_high
    pairs <- pairs[
      order(match(pairs$family, tree$node), pairs$level, pairs$exposure),
      c(
        "first",
        "second",
        "family_label",
        "outcome_label",
        "level",
        "k_datasets",
        "contrast_estimate",
        "contrast_low",
        "contrast_high",
        "df",
        "status"
      )
    ]
  }
  tests <- results[results$model_name %in% "tier2_content_contrast", ]
  if (nrow(tests) > 0) {
    tests$family_label <- tree$label[match(tests$family, tree$node)]
    tests$reference <- label_report_measure(tests$exposure, exposure_registry)
    tests <- tests[
      order(match(tests$family, tree$node)),
      c(
        "family_label",
        "reference",
        "term",
        "k_datasets",
        "df",
        "p",
        "q",
        "finding",
        "status"
      )
    ]
  }
  list(pairs = pairs, tests = tests)
}

#' Curves, thresholds and breakpoints, arranged for a report
#'
#' @param curves The pooled curves (`pool_curve_cells()`).
#' @param breakpoints From `pool_breakpoints()`.
#' @param groups A named list of pooled curves by group
#'   (`pool_curve_strata()`), the names saying what the groups are.
#' @param checks A named list of pooled curves that check the main ones.
#' @param outcome_registry The outcome registry.
#' @param exposure_registry The exposure registry.
#' @param dataschema The dataschema, for the outcome rows' labels.
#' @return A list of tibbles:
#'   - `curves`: each pooled curve by hour, at the hours it can be read.
#'     A curve is in its outcome row's own direction (`higher_is` says
#'     whether a higher score is better or worse), unlike the slopes,
#'     which are aligned;
#'   - `thresholds`: one row per pooled curve, with both threshold
#'     readings and the hours it can be read between;
#'   - `breakpoints`: one row per screen measure and family or specific
#'     outcome, with `located`: the test rejects at 0.05, two joined lines
#'     fit better than a smooth bend, and the breakpoint is not at an end
#'     of the grid (DR-0016);
#'   - `by_group`: the thresholds of each group's curve, for the pairs
#'     whose groups can be read side by side;
#'   - `checks`: how many curves each check pools, beside the main ones.
summarise_report_curves <- function(
  curves,
  breakpoints,
  groups,
  checks,
  outcome_registry,
  exposure_registry,
  dataschema
) {
  rows <- outcome_registry$rows
  name <- function(table) {
    table$family <- rows$prereg_family[match(table$outcome, rows$variable_name)]
    table$node <- rows$node[match(table$outcome, rows$variable_name)]
    out <- label_report_rows(table, outcome_registry, exposure_registry)
    schema <- dataschema$label[match(out$outcome, dataschema$variable_name)]
    out$row_label <- ifelse(is.na(schema), out$outcome, schema)
    out$informant <- dplyr::coalesce(
      rows$informant[match(out$outcome, rows$variable_name)],
      "not recorded"
    )
    # A curve is in its row's own direction, not aligned as the slopes are.
    direction <- rows$direction[match(out$outcome, rows$variable_name)]
    out$higher_is <- unname(
      c(higher_better = "better", higher_worse = "worse")[direction]
    )
    dplyr::relocate(
      out,
      "row_label",
      "informant",
      "higher_is",
      .after = "outcome_label"
    )
  }
  read <- c("pooled", "too few studies to say")
  summaries <- curves$summaries[curves$summaries$status %in% read, ]
  drawn <- dplyr::semi_join(
    curves$curves[curves$curves$interpretable %in% TRUE, ],
    summaries,
    by = c("exposure", "outcome")
  )
  breaks <- breakpoints[breakpoints$status %in% "fitted", ]
  breaks <- label_report_rows(breaks, outcome_registry, exposure_registry)
  if (nrow(breaks) > 0) {
    breaks$located <- breaks$change_status %in%
      "pooled" &
      breaks$change_p < 0.05 &
      !breaks$at_grid_end &
      !breaks$bend_fits_better
    hours <- 3
    for (part in c("below", "above", "change")) {
      for (column in paste0(part, c("", "_ci_low", "_ci_high"))) {
        breaks[[paste0(column, "_contrast")]] <- hours * breaks[[column]]
      }
    }
  }
  by_group <- dplyr::bind_rows(lapply(names(groups), function(by) {
    summary <- groups[[by]]$summaries
    if (is.null(summary) || nrow(summary) == 0) {
      return(NULL)
    }
    summary <- summary[summary$comparable %in% TRUE, ]
    if (nrow(summary) == 0) {
      return(NULL)
    }
    summary$by <- rep(by, nrow(summary))
    name(summary)
  }))
  counted <- dplyr::bind_rows(lapply(names(checks), function(check) {
    summary <- checks[[check]]$summaries
    if (is.null(summary) || nrow(summary) == 0) {
      return(NULL)
    }
    main <- dplyr::semi_join(
      curves$summaries,
      summary,
      by = c("exposure", "outcome")
    )
    group <- if ("stratum" %in% names(summary)) {
      summary$stratum
    } else {
      rep(NA_character_, nrow(summary))
    }
    dplyr::summarise(
      tibble::tibble(group = group, pooled = summary$status %in% "pooled"),
      curves_pooled = sum(.data$pooled),
      .by = "group"
    ) |>
      dplyr::mutate(
        check = check,
        main_curves_pooled = sum(main$status %in% "pooled"),
        .before = 1
      )
  }))
  list(
    curves = name(drawn),
    thresholds = name(summaries),
    breakpoints = breaks,
    by_group = by_group,
    checks = counted
  )
}

#' Moderation by school stage, sex and socioeconomic position, for a report
#'
#' @param results From `assemble_results()`.
#' @param by_stage From `pool_tree_by_stage()`.
#' @param age_trends From `moderate_by_age()`.
#' @param outcome_registry The outcome registry.
#' @param exposure_registry The exposure registry.
#' @param settings Settings with `school_stage_labels`.
#' @return A list of tibbles:
#'   - `by_stage`: the association in each school stage, for families and
#'     specific outcomes, on the contrast of 1 against 4 hours a day;
#'   - `age`: the trend per year of age within units and between datasets
#'     (the tests), with the trend between a dataset's units beside them
#'     as a description;
#'   - `sex` and `ses`: the difference between the two groups' slopes
#'     (girls less boys; the lowest group less the highest), on the same
#'     contrast, for the registered and the exploratory cells;
#'   - `study_level`: the tests of study-level moderators.
summarise_report_moderation <- function(
  results,
  by_stage,
  age_trends,
  outcome_registry,
  exposure_registry,
  settings
) {
  label <- function(table) {
    label_report_rows(table, outcome_registry, exposure_registry)
  }
  hours <- 3
  stage <- by_stage[by_stage$level %in% c("L0", "L1"), ]
  if (nrow(stage) > 0) {
    stage <- label(stage)
    stage$stage <- order_report_stage(stage$school_stage, settings)
    stage$contrast_estimate <- hours * stage$estimate
    stage$contrast_low <- hours * stage$ci_low
    stage$contrast_high <- hours * stage$ci_high
    stage <- stage[
      order(
        stage$family_label,
        stage$outcome_label,
        stage$measure,
        stage$stage
      ),
      c(
        "measure",
        "family_label",
        "outcome_label",
        "stage",
        "exposure",
        "level",
        "family",
        "node",
        "k_datasets",
        "k_units",
        "contrast_estimate",
        "contrast_low",
        "contrast_high",
        "df",
        "status"
      )
    ]
  }
  age <- results[results$model_name %in% "moderation_age", ]
  if (nrow(age) > 0) {
    described <- age_trends
    described$level <- described$tree_level
    age <- dplyr::left_join(
      age,
      described[c(
        "exposure",
        "level",
        "family",
        "node",
        "age_low",
        "age_high",
        "units_per_year",
        "units_ci_low",
        "units_ci_high"
      )],
      by = c("exposure", "level", "family", "node")
    )
    age <- label(age)[c(
      "measure",
      "family_label",
      "outcome_label",
      "term",
      "level",
      "k_datasets",
      "estimate",
      "ci_low",
      "ci_high",
      "df",
      "p",
      "q",
      "age_low",
      "age_high",
      "units_per_year",
      "units_ci_low",
      "units_ci_high",
      "finding",
      "status"
    )]
  }
  difference <- function(models) {
    out <- results[
      results$model_name %in% models & results$level %in% c("L0", "L1"),
    ]
    if (nrow(out) == 0) {
      return(out)
    }
    label(out)[c(
      "measure",
      "family_label",
      "outcome_label",
      "model_name",
      "analysis_class",
      "level",
      "k_datasets",
      "contrast_estimate",
      "contrast_low",
      "contrast_high",
      "p",
      "q",
      "hypothesis",
      "prediction_supported",
      "finding",
      "status"
    )]
  }
  study <- results[
    results$model_name %in%
      c("moderation_study_level", "moderation_study_level_family"),
  ]
  if (nrow(study) > 0) {
    study <- label(study)[c(
      "measure",
      "family_label",
      "outcome_label",
      "moderator",
      "level",
      "estimate",
      "ci_low",
      "ci_high",
      "df",
      "p",
      "q",
      "finding",
      "status"
    )]
  }
  list(
    by_stage = stage,
    age = age,
    sex = difference(c("moderation_sex", "moderation_sex_other")),
    ses = difference(c("moderation_ses", "moderation_ses_other")),
    study_level = study
  )
}

#' The trend over collection years and the longitudinal strand, for a report
#'
#' @param results From `assemble_results()`.
#' @param trend From `trend_tree()`, for the within-series trend, which is
#'   described and not tested.
#' @param outcome_registry The outcome registry.
#' @param exposure_registry The exposure registry.
#' @return A list of tibbles:
#'   - `year`: the trend per decade between datasets (the test), with the
#'     years spanned and the within-series trend beside it;
#'   - `longitudinal`: the lagged, within-child and matched cross-sectional
#'     slopes side by side for each screen measure and family or specific
#'     outcome, on the contrast of 1 against 4 hours a day, with the
#'     typical gap between waves;
#'   - `by_lag`: whether those slopes differ with the gap between waves.
summarise_report_time <- function(
  results,
  trend,
  outcome_registry,
  exposure_registry
) {
  label <- function(table) {
    label_report_rows(table, outcome_registry, exposure_registry)
  }
  year <- results[results$model_name %in% "year_trend", ]
  if (nrow(year) > 0) {
    described <- trend
    described$level <- described$tree_level
    # A trend's row of the results table carries no count of datasets;
    # the trend table does.
    counted <- intersect("k_datasets", names(described))
    year <- year[setdiff(names(year), counted)]
    year <- dplyr::left_join(
      year,
      described[c(
        "exposure",
        "level",
        "family",
        "node",
        counted,
        "first_year",
        "last_year",
        "k_within",
        "within_per_decade",
        "within_ci_low",
        "within_ci_high"
      )],
      by = c("exposure", "level", "family", "node")
    )
    year <- label(year)[c(
      "measure",
      "family_label",
      "outcome_label",
      "level",
      "k_datasets",
      "first_year",
      "last_year",
      "estimate",
      "ci_low",
      "ci_high",
      "df",
      "p",
      "q",
      "k_within",
      "within_per_decade",
      "within_ci_low",
      "within_ci_high",
      "finding",
      "status"
    )]
  }
  models <- c(
    longitudinal_lagged = "lagged",
    longitudinal_within = "within_child",
    longitudinal_matched = "cross_sectional"
  )
  strand <- results[
    results$model_name %in% names(models) & results$level %in% c("L0", "L1"),
  ]
  if (nrow(strand) > 0) {
    strand$model <- unname(models[strand$model_name])
    strand <- tidyr::pivot_wider(
      strand[c(
        "exposure",
        "level",
        "family",
        "node",
        "model",
        "k_datasets",
        "contrast_estimate",
        "contrast_low",
        "contrast_high",
        "q",
        "lag_years",
        "status"
      )],
      names_from = "model",
      values_from = c(
        "k_datasets",
        "contrast_estimate",
        "contrast_low",
        "contrast_high",
        "q",
        "lag_years",
        "status"
      ),
      names_glue = "{model}_{.value}"
    )
    strand <- label(strand)
  }
  by_lag <- results[results$model_name %in% "longitudinal_by_lag", ]
  if (nrow(by_lag) > 0) {
    by_lag <- label(by_lag)[c(
      "measure",
      "family_label",
      "term",
      "estimate",
      "ci_low",
      "ci_high",
      "df",
      "p",
      "q",
      "status"
    )]
  }
  list(year = year, longitudinal = strand, by_lag = by_lag)
}

#' How the headline results hold up, arranged for a report
#'
#' Each sensitivity model beside the main model it varies
#' (`compare_sensitivity()`), for the family estimates and the specific
#' outcomes; a count, for each main result, of the sensitivity models
#' under which it holds; the leave-one-dataset-out summary; and the
#' negative-control outcomes.
#'
#' A main result holds under a sensitivity model where both were pooled,
#' the two estimates have the same sign, and the sensitivity estimate lies
#' on the same side of the smallest effect of interest as the main one.
#'
#' @param comparison From `compare_sensitivity()`.
#' @param leave_one_out The leave-one-dataset-out summary.
#' @param results From `assemble_results()`, for the negative controls.
#' @param model_spec From `read_model_spec()`, for the models' notes.
#' @param outcome_registry The outcome registry.
#' @param exposure_registry The exposure registry.
#' @param dataschema The dataschema, for the negative controls' labels.
#' @param settings Settings with `smallest_effect_per_hour`.
#' @return A list of tibbles: `variants`, with `move`, the sensitivity
#'   estimate less the main one on the contrast of 1 against 4 hours a
#'   day; `compared`, the same with the main estimate as a row of its own,
#'   for a figure; `summary`, whose `largest_shift` is the largest such
#'   move in SD; `leave_one_out`; and `negative_controls`.
summarise_report_robustness <- function(
  comparison,
  leave_one_out,
  results,
  model_spec,
  outcome_registry,
  exposure_registry,
  dataschema,
  settings
) {
  label <- function(table) {
    label_report_rows(table, outcome_registry, exposure_registry)
  }
  hours <- 3
  smallest <- settings$smallest_effect_per_hour
  band <- function(estimate) {
    dplyr::case_when(
      is.na(estimate) ~ NA_character_,
      estimate <= -smallest ~ "harmful",
      estimate >= smallest ~ "beneficial",
      .default = "within"
    )
  }
  variants <- comparison[comparison$level %in% c("L0", "L1"), ]
  variants$both_pooled <- variants$status %in%
    "pooled" &
    variants$main_status %in% "pooled"
  variants$holds <- ifelse(
    variants$both_pooled,
    variants$same_sign %in%
      TRUE &
      band(variants$estimate) == band(variants$main_estimate),
    NA
  )
  variants$contrast_estimate <- hours * variants$estimate
  variants$contrast_low <- hours * variants$ci_low
  variants$contrast_high <- hours * variants$ci_high
  variants$main_contrast_estimate <- hours * variants$main_estimate
  variants$main_contrast_low <- hours * variants$main_ci_low
  variants$main_contrast_high <- hours * variants$main_ci_high
  # How far the estimate moves, on the contrast. `shift` is the same move
  # in the main estimate's standard errors and is not on this scale.
  variants$move <- variants$contrast_estimate - variants$main_contrast_estimate
  variants$what <- model_spec$notes[match(
    variants$model_name,
    model_spec$model_name
  )]
  variants$variant <- label_report_model(variants$model_name)
  variants <- label(variants)
  summary <- dplyr::summarise(
    variants[variants$main_status %in% "pooled", ],
    variants_compared = sum(.data$both_pooled),
    variants_hold = sum(.data$holds %in% TRUE),
    variants_differ = sum(.data$holds %in% FALSE),
    differing = paste(.data$variant[.data$holds %in% FALSE], collapse = "; "),
    largest_shift = if (any(.data$both_pooled)) {
      max(abs(.data$move[.data$both_pooled]), na.rm = TRUE)
    } else {
      NA_real_
    },
    .by = c(
      "measure",
      "family_label",
      "outcome_label",
      "exposure",
      "level",
      "family",
      "node",
      "main_model",
      "main_contrast_estimate",
      "main_contrast_low",
      "main_contrast_high"
    )
  )
  left_out <- leave_one_out
  if (!is.null(left_out) && nrow(left_out) > 0) {
    left_out <- label(left_out)
  }
  controls <- results[results$model_name %in% "negative_controls", ]
  if (nrow(controls) > 0) {
    schema <- dataschema$label[match(
      controls$outcome,
      dataschema$variable_name
    )]
    controls$control <- ifelse(is.na(schema), controls$outcome, schema)
    controls$measure <- label_report_measure(
      controls$exposure,
      exposure_registry
    )
    controls <- controls[
      order(controls$outcome, controls$exposure),
      c(
        "control",
        "measure",
        "effect_measure",
        "k_datasets",
        "estimate",
        "ci_low",
        "ci_high",
        "df",
        "p",
        "status"
      )
    ]
  }
  # For a figure: the main estimate as a row of its own above its
  # variants.
  main <- dplyr::distinct(variants[c(
    "measure",
    "family_label",
    "outcome_label",
    "exposure",
    "level",
    "family",
    "node",
    "main_model",
    "main_contrast_estimate",
    "main_contrast_low",
    "main_contrast_high",
    "main_status"
  )])
  names(main) <- sub("^main_(contrast_|status$)", "\\1", names(main))
  main$variant <- rep("Main analysis", nrow(main))
  compared <- dplyr::bind_rows(
    main,
    variants[c(names(main)[names(main) != "variant"], "variant", "holds")]
  )
  compared$variant <- factor(
    compared$variant,
    levels = unique(c("Main analysis", variants$variant))
  )
  list(
    variants = variants,
    compared = compared[
      order(compared$measure, compared$family_label, compared$variant),
    ],
    summary = summary,
    leave_one_out = left_out,
    negative_controls = controls
  )
}

#' Plain names for the sensitivity models
#'
#' @param model Model names from the model list.
#' @return A character vector: the plain name, or the input where none is
#'   recorded.
label_report_model <- function(model) {
  names <- c(
    sens_complete_case = "Complete cases, no imputation",
    sens_mad_exposure = "Extreme screen-use values excluded (3 MAD)",
    sens_mad_outcome = "Extreme outcome scores excluded (3 MAD)",
    sens_implausible_retained = "Implausible values kept",
    sens_unweighted = "No survey weights",
    sens_continuous_exposure = "Continuous screen measures only",
    sens_top_band = "Top band scored higher",
    sens_weekday_only = "Weekday-only measures included",
    sens_all_arms = "All trial arms",
    sens_binary_excluded = "Binary outcomes excluded",
    sens_compatible_only = "Fully compatible measures only",
    sens_fixed_study = "Study as a fixed effect",
    sens_year_fallback_excluded = "Publication-dated datasets excluded",
    sens_family_by_datasets = "Specific outcomes weighted by datasets",
    sens_total_dedicated = "Total from a dedicated item only",
    sens_total_class_average = "Total as the average of content types",
    sens_total_over_24_excluded = "Summed totals over 24 hours excluded",
    sens_total_partial_excluded = "Partial totals excluded",
    sens_other_partial_excluded = "Partial totals excluded (adjusted model)",
    covariates_tier2 = "Adjusted for socioeconomic position",
    covariates_tier3 = "Adjusted for ethnicity and urbanicity as well",
    covariates_tier3_complete_case = "The same, complete cases",
    covariates_family = "Adjusted for family circumstances as well",
    tier2_content_adjusted = "Adjusted for other screen use"
  )
  out <- unname(names[model])
  ifelse(is.na(out), model, out)
}
