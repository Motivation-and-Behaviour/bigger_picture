# The formatting targets of the results sections: labels, cuts and the
# readings a report takes from the pooled results. Nothing is estimated
# here, so the tests are of arrangement.

results_registry <- function() {
  list(
    tree = tibble::tibble(
      node = c("learning", "wellbeing", "literacy", "numeracy", "mood"),
      parent = c(NA, NA, "learning", "learning", "wellbeing"),
      label = c("Learning", "Wellbeing", "Literacy", "Numeracy", "Mood"),
      level = c("L0", "L0", "L1", "L1", "L1")
    ),
    rows = tibble::tibble(
      variable_name = c("read", "sums", "happy"),
      node = c("literacy", "numeracy", "mood"),
      prereg_family = c("learning", "learning", "wellbeing"),
      informant = c("teacher", NA, "self"),
      direction = c("higher_better", "higher_better", "higher_worse")
    )
  )
}
results_exposures <- function() {
  tibble::tibble(
    variable_name = c("st_watch", "st_game"),
    exposure = c("watch", "game")
  )
}
results_schema <- tibble::tibble(
  variable_name = c("read", "happy", "born"),
  label = c("Reading score", "Sadness", "Birth weight")
)
# One row of the results table.
result_row <- function(model, exposure, level, family, node = NA, ...) {
  row <- tibble::tibble(
    model_name = model,
    exposure = exposure,
    level = level,
    family = family,
    node = node,
    informant = NA_character_,
    outcome = NA_character_,
    effect_measure = "sd_per_hour",
    k_datasets = 6L,
    k_units = 9L,
    estimate = -0.04,
    ci_low = -0.06,
    ci_high = -0.02,
    df = 5,
    contrast_estimate = -0.12,
    contrast_low = -0.18,
    contrast_high = -0.06,
    p = 0.01,
    q = 0.02,
    rating_label = "small, harmful",
    finding = "finding",
    analysis_class = "confirmatory",
    hypothesis = NA_character_,
    prediction = NA_character_,
    prediction_supported = NA,
    equivalent = NA,
    warning = NA_character_,
    note = NA_character_,
    moderator = NA_character_,
    term = NA_character_,
    lag_years = NA_real_,
    status = "pooled"
  )
  extra <- list(...)
  row[names(extra)] <- extra
  row
}

test_that("rows are named and put in a report's reading order", {
  table <- tibble::tibble(
    exposure = c("st_game", "total_screen", "st_watch", "st_new"),
    family = c("wellbeing", "learning", "learning", "learning"),
    node = c("mood", "numeracy", "literacy", NA)
  )
  out <- label_report_rows(table, results_registry(), results_exposures())
  # Families and specific outcomes as the tree lists them; the total
  # first among the measures; a family's own row before its outcomes'.
  expect_equal(
    as.character(out$measure),
    c(
      "Watching (television and video)",
      "Total screen time",
      "st_new",
      "Gaming"
    )
  )
  expect_equal(
    as.character(out$family_label),
    c("Learning", "Learning", "Learning", "Wellbeing")
  )
  expect_equal(
    as.character(out$outcome_label),
    c("Literacy", "Numeracy", NA, "Mood")
  )
  expect_equal(levels(out$family_label), c("Learning", "Wellbeing"))
  expect_equal(levels(out$measure)[1], "Total screen time")
  expect_equal(nrow(label_report_rows(NULL, results_registry())), 0)
})

test_that("the main results are cut into the tables a report shows", {
  results <- dplyr::bind_rows(
    result_row(
      "tier1_total",
      "total_screen",
      "L0",
      "learning",
      hypothesis = "H1",
      prediction = "negative",
      prediction_supported = TRUE
    ),
    result_row(
      "tier1_total",
      "total_screen",
      "L1",
      "learning",
      "literacy",
      tau_dataset = 0.02,
      pi_low = -0.09,
      pi_high = 0.01
    ),
    result_row("tier1_total", "total_screen", "L3", "learning", "literacy"),
    result_row("tier2_content", "st_watch", "L0", "wellbeing"),
    result_row("tier2_content", "st_watch", "L1", "wellbeing", "mood"),
    result_row(
      "tier2_content_adjusted",
      "st_watch",
      "L0",
      "wellbeing",
      contrast_estimate = -0.05
    ),
    result_row("sens_unweighted", "st_watch", "L0", "wellbeing")
  )
  out <- summarise_report_results(
    results,
    results_registry(),
    results_exposures()
  )
  expect_equal(nrow(out$families), 2)
  expect_equal(nrow(out$specific), 2)
  expect_equal(out$rows$level, "L3")
  expect_setequal(out$families$model_name, c("tier1_total", "tier2_content"))
  # The spread between datasets and the prediction interval are on the
  # contrast too, and blank where a row has none.
  spread <- out$specific[out$specific$exposure %in% "total_screen", ]
  expect_equal(spread$contrast_tau, 0.06)
  expect_equal(spread$contrast_pi_low, -0.27)
  expect_equal(spread$contrast_pi_high, 0.03)
  expect_equal(spread$df, 5)
  expect_true(all(is.na(out$families$contrast_tau)))
  # The adjusted estimate sits beside the one it adjusts.
  expect_equal(out$adjusted$contrast_estimate, -0.05)
  expect_equal(out$adjusted$unadjusted_estimate, -0.12)
  # One row per registered prediction.
  expect_equal(out$predictions$hypothesis, "H1")
  expect_true(out$predictions$prediction_supported)
})

test_that("the class contrasts are on the contrast of one against four hours", {
  pairs <- tibble::tibble(
    exposure = "st_watch - st_game",
    exposure_first = "st_watch",
    exposure_second = "st_game",
    level = c("L0", "L1", "L2"),
    family = "wellbeing",
    node = c(NA, "mood", "mood"),
    k_datasets = 7L,
    estimate = -0.02,
    ci_low = -0.03,
    ci_high = -0.01,
    df = 5,
    status = "pooled"
  )
  results <- result_row(
    "tier2_content_contrast",
    "st_watch",
    "L0",
    "wellbeing",
    term = "no difference from st_game"
  )
  out <- summarise_report_contrasts(
    pairs,
    results,
    results_registry(),
    results_exposures()
  )
  expect_equal(nrow(out$pairs), 2)
  expect_equal(unique(out$pairs$first), "Watching (television and video)")
  expect_equal(unique(out$pairs$second), "Gaming")
  expect_equal(out$pairs$contrast_estimate, c(-0.06, -0.06))
  expect_equal(out$tests$reference, "Watching (television and video)")
  expect_equal(out$tests$family_label, "Wellbeing")
})

test_that("curves are read where they can be, and a breakpoint only if located", {
  curves <- list(
    curves = tibble::tibble(
      exposure = "st_watch",
      outcome = rep(c("happy", "read"), each = 3),
      hours = rep(c(1, 2, 7), 2),
      estimate = 0,
      ci_low = c(NA, -0.1, -0.1, NA, -0.1, -0.1),
      ci_high = 0.1,
      interpretable = rep(c(TRUE, TRUE, FALSE), 2)
    ),
    summaries = tibble::tibble(
      exposure = "st_watch",
      outcome = c("happy", "read"),
      status = c("pooled", "insufficient data"),
      threshold_hours = c(2, NA)
    )
  )
  breakpoint <- function(p, end, bend, status = "pooled") {
    tibble::tibble(
      exposure = "st_watch",
      tree_level = "L1",
      family = "wellbeing",
      node = "mood",
      breakpoint_hours = 2,
      at_grid_end = end,
      bend_fits_better = bend,
      change_p = p,
      change_status = status,
      below = 0.01,
      below_ci_low = 0,
      below_ci_high = 0.02,
      above = -0.02,
      above_ci_low = -0.03,
      above_ci_high = -0.01,
      change = -0.03,
      change_ci_low = -0.04,
      change_ci_high = -0.02,
      status = "fitted"
    )
  }
  breakpoints <- dplyr::bind_rows(
    breakpoint(0.01, FALSE, FALSE),
    breakpoint(0.01, TRUE, FALSE),
    breakpoint(0.01, FALSE, TRUE),
    breakpoint(0.2, FALSE, FALSE),
    breakpoint(0.01, FALSE, FALSE, "too few studies to say")
  )
  group <- function(comparable) {
    list(
      summaries = tibble::tibble(
        exposure = "st_watch",
        outcome = "happy",
        stratum = c("girls", "boys"),
        status = "pooled",
        comparable = comparable
      )
    )
  }
  out <- summarise_report_curves(
    curves,
    breakpoints,
    list(sex = group(TRUE), ses = group(FALSE)),
    list(continuous_only = list(summaries = curves$summaries)),
    results_registry(),
    results_exposures(),
    results_schema
  )
  # Only the pooled curve, at the hours it can be read.
  expect_equal(unique(out$curves$outcome), "happy")
  expect_equal(out$curves$hours, c(1, 2))
  expect_equal(unique(out$curves$row_label), "Sadness")
  expect_equal(unique(out$curves$informant), "self")
  expect_equal(unique(out$curves$higher_is), "worse")
  expect_equal(out$thresholds$outcome, "happy")
  # Located: the test rejects, the lines beat the bend, not at an end.
  expect_equal(out$breakpoints$located, c(TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(out$breakpoints$change_contrast, rep(-0.09, 5))
  # Only groups that can be read side by side.
  expect_equal(unique(out$by_group$by), "sex")
  expect_equal(out$checks$curves_pooled, 1L)
  expect_equal(out$checks$main_curves_pooled, 1L)
})

test_that("a result holds where the sign and the side of the smallest effect do", {
  compared <- function(model, estimate, status = "pooled", main = -0.04) {
    tibble::tibble(
      model_name = model,
      exposure = "st_watch",
      level = "L0",
      family = "wellbeing",
      node = NA_character_,
      estimate = estimate,
      ci_low = estimate - 0.01,
      ci_high = estimate + 0.01,
      status = status,
      main_model = "tier2_content",
      main_estimate = main,
      main_ci_low = main - 0.01,
      main_ci_high = main + 0.01,
      main_status = "pooled",
      # In the main estimate's standard errors, as `compare_sensitivity()`
      # gives it: not a difference on the contrast.
      shift = (estimate - main) / 0.005,
      same_sign = sign(estimate) == sign(main)
    )
  }
  comparison <- dplyr::bind_rows(
    compared("sens_unweighted", -0.05),
    # The same sign, and no longer beyond the smallest effect.
    compared("sens_top_band", -0.01),
    compared("sens_fixed_study", 0.02),
    compared("sens_all_arms", -0.05, "too few studies to say")
  )
  spec <- tibble::tibble(
    model_name = comparison$model_name,
    notes = "what it changes"
  )
  controls <- result_row(
    "negative_controls",
    "st_watch",
    "L3",
    NA,
    outcome = "born"
  )
  out <- summarise_report_robustness(
    comparison,
    NULL,
    controls,
    spec,
    results_registry(),
    results_exposures(),
    results_schema,
    list(smallest_effect_per_hour = 0.1 / 3)
  )
  holds <- stats::setNames(out$variants$holds, out$variants$model_name)
  expect_true(holds[["sens_unweighted"]])
  expect_false(holds[["sens_top_band"]])
  expect_false(holds[["sens_fixed_study"]])
  expect_true(is.na(holds[["sens_all_arms"]]))
  expect_equal(out$summary$variants_compared, 3L)
  expect_equal(out$summary$variants_hold, 1L)
  expect_equal(out$summary$variants_differ, 2L)
  expect_match(out$summary$differing, "Top band scored higher")
  # The largest move is in SD on the contrast, whatever `shift` holds.
  expect_equal(out$summary$largest_shift, 0.18)
  moves <- stats::setNames(out$variants$move, out$variants$model_name)
  expect_equal(moves[["sens_top_band"]], 0.09)
  expect_equal(moves[["sens_unweighted"]], -0.03)
  expect_equal(out$summary$main_contrast_estimate, -0.12)
  # For a figure, the main estimate is a row of its own, first.
  expect_equal(nrow(out$compared), 5)
  expect_equal(as.character(out$compared$variant[1]), "Main analysis")
  expect_equal(out$compared$contrast_estimate[1], -0.12)
  expect_equal(out$negative_controls$control, "Birth weight")
  expect_equal(label_report_model("no_such_model"), "no_such_model")
})

test_that("moderation and the strands over time are set side by side", {
  results <- dplyr::bind_rows(
    result_row("moderation_sex", "st_watch", "L0", "wellbeing"),
    result_row("moderation_ses_other", "st_watch", "L0", "wellbeing"),
    result_row(
      "moderation_age",
      "st_watch",
      "L1",
      "wellbeing",
      "mood",
      term = "per year of age within units"
    ),
    result_row("year_trend", "st_watch", "L0", "wellbeing"),
    result_row(
      "longitudinal_lagged",
      "st_watch",
      "L0",
      "wellbeing",
      lag_years = 2
    ),
    result_row(
      "longitudinal_within",
      "st_watch",
      "L0",
      "wellbeing",
      contrast_estimate = -0.03
    ),
    result_row("longitudinal_matched", "st_watch", "L0", "wellbeing")
  )
  by_stage <- tibble::tibble(
    exposure = "st_watch",
    school_stage = c("Stages 4-5", "Stages 2-3", "Stages 2-3"),
    level = c("L0", "L0", "L3"),
    family = "wellbeing",
    node = NA_character_,
    k_datasets = 5L,
    k_units = 8L,
    estimate = -0.02,
    ci_low = -0.03,
    ci_high = -0.01,
    df = 4,
    status = "pooled"
  )
  age_trends <- tibble::tibble(
    exposure = "st_watch",
    tree_level = "L1",
    family = "wellbeing",
    node = "mood",
    age_low = 6,
    age_high = 15,
    units_per_year = 0.001,
    units_ci_low = -0.001,
    units_ci_high = 0.003
  )
  settings <- list(
    school_stage_labels = c("Before school", "Stages 2-3", "Stages 4-5")
  )
  moderation <- summarise_report_moderation(
    results,
    by_stage,
    age_trends,
    results_registry(),
    results_exposures(),
    settings
  )
  expect_equal(
    as.character(moderation$by_stage$stage),
    c("Stages 2–3", "Stages 4–5")
  )
  expect_equal(moderation$by_stage$contrast_estimate, c(-0.06, -0.06))
  expect_equal(moderation$age$units_per_year, 0.001)
  expect_equal(moderation$age$age_high, 15)
  expect_equal(moderation$sex$model_name, "moderation_sex")
  expect_equal(moderation$ses$model_name, "moderation_ses_other")
  expect_equal(nrow(moderation$study_level), 0)

  trend <- tibble::tibble(
    exposure = "st_watch",
    tree_level = "L0",
    family = "wellbeing",
    node = NA_character_,
    k_datasets = 14L,
    first_year = 1998,
    last_year = 2022,
    k_within = 2L,
    within_per_decade = 0.01,
    within_ci_low = -0.02,
    within_ci_high = 0.04
  )
  time <- summarise_report_time(
    results,
    trend,
    results_registry(),
    results_exposures()
  )
  expect_equal(time$year$first_year, 1998)
  # The number of datasets is the trend table's, not the results row's.
  expect_equal(time$year$k_datasets, 14L)
  expect_equal(time$year$within_per_decade, 0.01)
  # The three longitudinal models in one row.
  expect_equal(nrow(time$longitudinal), 1)
  expect_equal(time$longitudinal$lagged_contrast_estimate, -0.12)
  expect_equal(time$longitudinal$within_child_contrast_estimate, -0.03)
  expect_equal(time$longitudinal$lagged_lag_years, 2)
  expect_true("cross_sectional_status" %in% names(time$longitudinal))
})

test_that("the figures are drawn from the tables, or not at all", {
  skip_if_not_installed("ggplot2")
  table <- tibble::tibble(
    measure = factor(c("Total screen time", "Gaming", "Gaming")),
    family_label = factor(c("Learning", "Learning", "Wellbeing")),
    contrast_estimate = c(-0.1, NA, 0.05),
    contrast_low = c(-0.2, NA, -0.05),
    contrast_high = c(0, NA, 0.15),
    status = c("pooled", "insufficient data", "too few studies to say")
  )
  plot <- plot_report_forest(
    table,
    row = "measure",
    panel = "family_label",
    settings = list(smallest_effect = 0.1)
  )
  expect_s3_class(plot, "ggplot")
  # A row with no estimate is not drawn.
  expect_equal(nrow(plot$data), 2)
  expect_equal(plot$data$sure, c(TRUE, FALSE))
  expect_null(plot_report_forest(table[2, ], row = "measure"))
  expect_null(plot_report_forest(NULL, row = "measure"))
  each <- plot_report_forests(table, by = "family_label", row = "measure")
  expect_named(each, c("Learning", "Wellbeing"))
  expect_equal(
    length(plot_report_forests(table[2, ], "family_label", row = "measure")),
    0
  )

  curves <- tibble::tibble(
    measure = factor("Gaming"),
    family_label = factor("Wellbeing"),
    outcome_label = factor("Mood"),
    informant = "self",
    higher_is = "worse",
    outcome = rep(c("happy", "sad"), each = 2),
    hours = rep(c(1, 2), 2),
    estimate = c(0, 0.1, 0, 0.2),
    ci_low = c(NA, 0, NA, 0.1),
    ci_high = c(NA, 0.2, NA, 0.3)
  )
  drawn <- plot_report_curves(curves, list(smallest_effect = 0.1))
  expect_named(drawn, "Gaming: Wellbeing")
  # Two rows of one specific outcome and informant are numbered.
  expect_equal(
    levels(drawn[[1]]$data$panel),
    c("Mood (self; higher is worse), 1", "Mood (self; higher is worse), 2")
  )
  expect_false(anyNA(drawn[[1]]$data$ci_low))
  expect_equal(length(plot_report_curves(NULL, list())), 0)
})
