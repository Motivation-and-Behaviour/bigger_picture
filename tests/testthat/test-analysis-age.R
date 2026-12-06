# Moderation by age: units split into school-stage bands, and the trend
# of their slopes over age within and between datasets.

skip_unless_engine_needed()
skip_if_not_installed("fixest")
skip_if_not_installed("metafor")
skip_if_not_installed("clubSandwich")

age_registry <- function() {
  list(
    rows = tibble::tibble(
      variable_name = c("score", "liking", "calm"),
      score_type = c("continuous", "ordinal", "continuous"),
      direction = "higher_better",
      node = c("mood", "mood", "calm"),
      informant = "self",
      prereg_family = "wellbeing",
      synthesis = TRUE,
      role = "outcome",
      use = "core"
    ),
    tree = tibble::tibble(
      node = c("wellbeing", "mood", "calm"),
      level = c("L0", "L1", "L1"),
      parent = c(NA, "wellbeing", "wellbeing")
    )
  )
}
age_schema <- tibble::tibble(
  variable_name = c("score", "liking", "calm"),
  allowed_values = c(NA, "1|2|3|4|5", NA)
)

test_that("a unit is split into the school stages its children are in", {
  settings <- analysis_settings()
  set.seed(1)
  n <- 400
  age <- c(stats::runif(n / 2, 8, 15.9), stats::runif(n / 2, 8, 11.9))
  score <- stats::rnorm(n)
  prepared <- list(
    base = tibble::tibble(
      dataset_id = "d",
      unit = rep(c("d|a|x", "d|b|x"), each = n / 2),
      age_years = age,
      school_stage = as.character(cut(
        age,
        settings$school_stage_breaks,
        settings$school_stage_labels,
        right = FALSE
      ))
    ),
    exposures = tibble::tibble(st_watch = stats::runif(n)),
    outcomes = tibble::tibble(
      score = score,
      liking = as.numeric(cut(score, 5))
    ),
    outcomes_z = tibble::tibble(score = score)
  )
  prepared$base$school_stage[1] <- NA
  cells <- tibble::tibble(exposure = "st_watch", outcome = c("score", "liking"))
  split <- split_units_by_stage(
    prepared,
    cells,
    age_registry(),
    age_schema,
    settings
  )
  expect_true(split$changed)
  expect_equal(split$base$parent_unit, prepared$base$unit)
  expect_setequal(
    unique(split$base$unit),
    c(
      "d|a|x|no stage",
      "d|a|x|Stages 2-3",
      "d|a|x|Stages 4-5",
      "d|b|x|Stages 2-3"
    )
  )
  # The ordinal score is standardised over the whole unit.
  expect_equal(
    split$outcomes_z$liking,
    standardise_within(prepared$outcomes$liking, prepared$base$unit, 30L)
  )
  expect_equal(split$outcomes_z$score, prepared$outcomes_z$score)
  # A dataset whose units each sit in one stage is not changed.
  one <- prepared
  one$base <- one$base[one$base$unit == "d|b|x", ]
  for (table in c("exposures", "outcomes", "outcomes_z")) {
    one[[table]] <- one[[table]][prepared$base$unit == "d|b|x", ]
  }
  expect_false(
    split_units_by_stage(
      one,
      cells,
      age_registry(),
      age_schema,
      settings
    )$changed
  )
  expect_null(split_units_by_stage(NULL, cells, age_registry(), age_schema))

  # Its slopes are then the main model's, with the band's description.
  main <- tibble::tibble(
    unit = "d|b|x",
    exposure = "st_watch",
    outcome = c("score", "other"),
    tier = 1L,
    estimate = 0.1
  )
  bands <- tibble::tibble(
    unit = "d|b|x|Stages 2-3",
    parent_unit = "d|b|x",
    school_stage = "Stages 2-3",
    rows = 200L,
    age_median = 10
  )
  kept <- combine_stage_split(
    list(list(unchanged = TRUE, fits = NULL, bands = bands)),
    1:2,
    main,
    cells
  )
  expect_equal(kept$outcome, "score")
  expect_false(kept$refitted)
  expect_equal(kept$parent_unit, "d|b|x")
  expect_equal(kept$school_stage, "Stages 2-3")
  expect_equal(kept$age_median, 10)
})

# Slopes of `k` datasets, each with bands at three ages around its own
# mean age, and a slope that changes with age within and between datasets.
age_slopes <- function(k, within, between, seed = 1, outcomes = "score") {
  set.seed(seed)
  centre <- seq(7, 15, length.out = k)
  rows <- tidyr::expand_grid(
    dataset = seq_len(k),
    band = c(-3, 0, 3),
    outcome = outcomes
  )
  age <- centre[rows$dataset] + rows$band
  se <- 0.01
  tibble::tibble(
    dataset_id = paste0("d", rows$dataset),
    parent_unit = paste0("d", rows$dataset, "|a|x"),
    unit = paste0("d", rows$dataset, "|a|x|", rows$band),
    exposure = "st_watch",
    outcome = rows$outcome,
    score_type = "continuous",
    effect_measure = "sd_per_hour",
    tier = 1L,
    estimate = within *
      rows$band +
      between * (centre[rows$dataset] - 11) +
      stats::rnorm(nrow(rows), 0, se),
    se = se,
    status = "fitted",
    age_median = age,
    school_stage = ifelse(age < 12, "Stages 2-3", "Stages 4-5")
  )
}

test_that("the trend over age is told apart within and between datasets", {
  settings <- analysis_settings()
  slopes <- age_slopes(10, within = -0.02, between = 0.01)
  trend <- moderate_by_age(slopes, age_registry(), NULL, settings)
  # One specific outcome: its family is not fitted again.
  expect_equal(trend$tree_level, "L1")
  expect_equal(trend$node, "mood")
  expect_equal(trend$k_datasets, 10L)
  expect_equal(trend$k_datasets_within, 10L)
  expect_equal(trend$k_units, 30L)
  expect_equal(trend$within_per_year, -0.02, tolerance = 0.002, scale = 1)
  expect_equal(trend$between_per_year, 0.01, tolerance = 0.002, scale = 1)
  expect_equal(trend$within_status, "estimated")
  expect_equal(trend$status, "fitted")

  # A family across two specific outcomes has a term for each.
  both <- age_slopes(10, -0.02, 0.01, outcomes = c("score", "calm"))
  both$estimate[both$outcome == "calm"] <- both$estimate[
    both$outcome == "calm"
  ] +
    0.5
  family <- moderate_by_age(both, age_registry(), NULL, settings)
  expect_setequal(family$tree_level, c("L1", "L1", "L0"))
  l0 <- family[family$tree_level == "L0", ]
  expect_true(is.na(l0$node))
  expect_equal(l0$within_per_year, -0.02, tolerance = 0.002, scale = 1)

  # Too few datasets, and datasets of one band each.
  few <- moderate_by_age(
    slopes[slopes$dataset_id %in% c("d1", "d2"), ],
    age_registry(),
    NULL,
    settings
  )
  expect_equal(few$status, "insufficient data")
  flat <- slopes[grepl("\\|0$", slopes$unit), ]
  one_band <- moderate_by_age(flat, age_registry(), NULL, settings)
  expect_equal(one_band$k_datasets_within, 0L)
  expect_true(is.na(one_band$within_per_year))
  expect_equal(one_band$within_status, "not estimated")
  expect_equal(one_band$between_per_year, 0.01, tolerance = 0.002, scale = 1)

  tests <- age_tests(dplyr::bind_rows(trend, few, one_band))
  expect_equal(nrow(tests), 6)
  expect_equal(unique(tests$model_name), "moderation_age")
  expect_setequal(
    tests$term,
    c("per year of age within units", "per year of age between datasets")
  )
  within <- tests[tests$term == "per year of age within units", ]
  expect_equal(within$status, c("pooled", "insufficient data", "not estimated"))
  expect_lt(within$p_test[1], 0.001)
  expect_true(all(is.na(within$p_test[2:3])))
  expect_equal(nrow(age_tests(NULL)), 0)

  # A dataset's later waves are older children seen again: their ages
  # inform the trend between a dataset's units, not the trend within a
  # unit, and that trend is not a test.
  waves <- dplyr::bind_rows(
    slopes,
    dplyr::mutate(
      slopes,
      parent_unit = sub("\\|a\\|", "|b|", .data$parent_unit),
      unit = sub("\\|a\\|", "|b|", .data$unit),
      age_median = .data$age_median + 4,
      estimate = .data$estimate + 0.2
    )
  )
  panel <- moderate_by_age(waves, age_registry(), NULL, settings)
  expect_equal(panel$within_per_year, -0.02, tolerance = 0.002, scale = 1)
  expect_equal(panel$units_per_year, 0.05, tolerance = 0.005, scale = 1)
  expect_equal(panel$k_units, 60L)
  expect_true(is.na(trend$units_per_year))
  expect_false(any(grepl("units of", age_tests(panel)$term)))
  expect_equal(nrow(age_tests(panel)), 2)

  # A whole unit's correlations are given to each of its bands.
  correlations <- tibble::tibble(
    exposure = "st_watch",
    unit = "d1|a|x",
    outcome_a = "score",
    outcome_b = "calm",
    r = 0.4
  )
  given <- band_correlations(
    correlations,
    dplyr::distinct(slopes[c("unit", "parent_unit")])
  )
  expect_setequal(given$unit, paste0("d1|a|x|", c(-3, 0, 3)))
  expect_equal(unique(given$r), 0.4)
})

test_that("each school stage is pooled on its own", {
  settings <- analysis_settings()
  slopes <- age_slopes(10, within = -0.02, between = 0)
  pooled <- pool_tree_by_stage(slopes, age_registry(), NULL, settings)
  family <- pooled[pooled$level == "L0", ]
  expect_equal(family$school_stage, c("Stages 2-3", "Stages 4-5"))
  expect_gt(family$estimate[1], family$estimate[2])
  alone <- pool_tree(
    slopes[slopes$school_stage == "Stages 2-3", ],
    age_registry(),
    NULL,
    settings
  )
  expect_equal(family$estimate[1], alone$estimate[alone$level == "L0"])
  slopes$school_stage <- NA_character_
  expect_equal(
    nrow(pool_tree_by_stage(slopes, age_registry(), NULL, settings)),
    0
  )
})
