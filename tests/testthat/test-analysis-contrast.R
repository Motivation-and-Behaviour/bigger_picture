# The contrast between two content classes (H2): known-answer tests on
# tables built by hand.

skip_unless_engine_needed()
skip_if_not_installed("fixest")
skip_if_not_installed("metafor")
skip_if_not_installed("clubSandwich")

# One dataset of two units that measure watching and gaming, and social
# media in the first unit only. The outcome falls 0.10 SD per hour of
# watching and rises 0.05 per hour of gaming.
contrast_prepared <- function(n = 4000, seed = 1, dataset = "d") {
  set.seed(seed)
  watch <- round(stats::rgamma(n, 2, 1), 1)
  game <- round(0.3 * watch + stats::rgamma(n, 2, 2), 1)
  social <- round(stats::rgamma(n, 2, 2), 1)
  unit <- rep(paste0(dataset, c("|a|x", "|b|x")), each = n / 2)
  social[unit == unit[n]] <- NA
  score <- -0.10 * watch + 0.05 * game + stats::rnorm(n)
  list(
    base = tibble::tibble(
      dataset_id = dataset,
      participant_id = as.character(seq_len(n)),
      wave = rep(c("a", "b"), each = n / 2),
      country = "x",
      unit = unit,
      age_years = stats::runif(n, 8, 12),
      sex = sample(c("Female", "Male"), n, replace = TRUE),
      survey_weight_norm = NA_real_
    ),
    exposures = tibble::tibble(
      st_watch = watch,
      st_game = game,
      st_socmedia = social
    ),
    outcomes = tibble::tibble(score = score),
    outcomes_z = tibble::tibble(score = score)
  )
}
contrast_registry <- function() {
  list(
    rows = tibble::tibble(
      variable_name = "score",
      score_type = "continuous",
      direction = "higher_better",
      node = "mood",
      informant = "self",
      prereg_family = "wellbeing",
      synthesis = TRUE,
      role = "outcome",
      use = "core"
    ),
    tree = tibble::tibble(
      node = c("wellbeing", "mood"),
      level = c("L0", "L1"),
      parent = c(NA, "wellbeing")
    )
  )
}
contrast_schema <- tibble::tibble(
  variable_name = "score",
  allowed_values = NA_character_
)
contrast_cells <- tibble::tibble(
  exposure = c("st_watch", "st_game", "st_socmedia"),
  outcome = "score"
)
contrast_settings <- function() {
  analysis_settings()[bp_imputed_model_settings()]
}

test_that("a contrast is the difference between two adjusted slopes", {
  prepared <- contrast_prepared()
  settings <- contrast_settings()
  fits <- fit_stage1_contrast(
    prepared,
    contrast_cells,
    contrast_registry(),
    contrast_schema,
    settings
  )
  # Three pairs in the unit with all three classes, one in the other.
  expect_equal(nrow(fits), 4)
  expect_setequal(
    fits$exposure,
    c(
      "st_watch - st_game",
      "st_watch - st_socmedia",
      "st_game - st_socmedia"
    )
  )
  expect_true(all(fits$status == "fitted"))
  pair <- fits[fits$exposure == "st_watch - st_game" & fits$unit == "d|a|x", ]
  expect_equal(pair$exposure_first, "st_watch")
  expect_equal(pair$exposure_second, "st_game")
  expect_lt(abs(pair$estimate + 0.15), 3 * pair$se)

  # The same as the two coefficients of one model, fitted by hand.
  rows <- prepared$base$unit == "d|a|x"
  data <- data.frame(
    y = prepared$outcomes_z$score[rows],
    a = prepared$exposures$st_watch[rows],
    b = prepared$exposures$st_game[rows],
    age = prepared$base$age_years[rows],
    sex = prepared$base$sex[rows]
  )
  by_hand <- fixest::feols(
    y ~ a + b + splines::ns(age, 2) + sex,
    data,
    vcov = "hetero"
  )
  difference <- c(1, -1) %*% stats::coef(by_hand)[c("a", "b")]
  variance <- c(1, -1) %*%
    stats::vcov(by_hand)[c("a", "b"), c("a", "b")] %*%
    c(1, -1)
  expect_equal(pair$n, nrow(data))
  expect_equal(pair$estimate, as.numeric(difference), tolerance = 1e-6)
  expect_equal(pair$se, sqrt(as.numeric(variance)), tolerance = 1e-6)

  # A pair is fitted only where the second class would be fitted too.
  still <- prepared
  still$exposures$st_game[still$base$unit == "d|a|x"] <- c(
    rep(1, 1990),
    seq(1.1, 2, 0.1)
  )
  thin <- fit_stage1_contrast(
    still,
    contrast_cells[1:2, ],
    contrast_registry(),
    contrast_schema,
    settings
  )
  first <- thin[thin$unit == "d|a|x", ]
  expect_equal(
    first$status,
    "the second class: too few rows where the exposure varies"
  )
  expect_true(is.na(first$estimate))

  # Two classes that are one item under two names cannot be told apart.
  same <- prepared
  same$exposures$st_game <- same$exposures$st_watch / 2
  doubled <- fit_stage1_contrast(
    same,
    contrast_cells[1:2, ],
    contrast_registry(),
    contrast_schema,
    settings
  )
  expect_equal(
    unique(doubled$status),
    "the two classes are not told apart in the unit"
  )
  expect_true(all(is.na(doubled$estimate)))

  # An excluded value leaves its row out, and one class alone is no pair.
  marked <- prepared
  marked$excluded <- tibble::tibble(
    st_watch = c(rep(TRUE, 100), rep(FALSE, 3900))
  )
  left <- fit_stage1_contrast(
    marked,
    contrast_cells[1:2, ],
    contrast_registry(),
    contrast_schema,
    settings
  )
  expect_equal(left$n_exposure_excluded, c(100L, 0L))
  expect_equal(left$n[1], pair$n - 100)
  expect_null(fit_stage1_contrast(
    prepared,
    contrast_cells[1, ],
    contrast_registry(),
    contrast_schema,
    settings
  ))
})

test_that("a class missing from a row is imputed within the contrast", {
  prepared <- contrast_prepared()
  set.seed(2)
  gone <- sample(which(prepared$base$unit == "d|a|x"), 300)
  prepared$exposures$st_game[gone] <- NA
  settings <- contrast_settings()
  cells <- contrast_cells[1:2, ]
  complete <- fit_stage1_contrast(
    prepared,
    cells,
    contrast_registry(),
    contrast_schema,
    settings
  )
  imputed <- fit_stage1_contrast(
    prepared,
    cells,
    contrast_registry(),
    contrast_schema,
    settings,
    imputation = list(index = 1L, seed = 1L)
  )
  expect_equal(imputed$status, c("fitted", "fitted"))
  expect_equal(imputed$n, c(2000L, 2000L))
  # The rows filled are counted whichever class was missing.
  expect_equal(imputed$n_exposure_imputed, c(300L, 0L))
  expect_equal(complete$n, c(1700L, 2000L))
  expect_lt(abs(imputed$estimate[1] + 0.15), 3 * imputed$se[1])
  # The unit with nothing missing is fitted as it was.
  expect_equal(imputed$estimate[2], complete$estimate[2])
  # A different imputation draws different values.
  again <- fit_stage1_contrast(
    prepared,
    cells,
    contrast_registry(),
    contrast_schema,
    settings,
    imputation = list(index = 2L, seed = 1L)
  )
  expect_false(isTRUE(all.equal(again$estimate[1], imputed$estimate[1])))
})

# The contrasts of `k` datasets, each fitted as above.
contrast_fits <- function(k, seed = 0) {
  dplyr::bind_rows(lapply(seq_len(k), function(i) {
    fit_stage1_contrast(
      contrast_prepared(1000, seed = seed + i, dataset = paste0("d", i)),
      contrast_cells,
      contrast_registry(),
      contrast_schema,
      contrast_settings()
    )
  }))
}

test_that("the classes are tested against a reference once per family", {
  settings <- analysis_settings()
  classes <- contrast_cells$exposure
  fits <- contrast_fits(8)
  test <- test_class_contrasts(
    fits,
    contrast_registry(),
    NULL,
    settings,
    classes
  )
  expect_equal(nrow(test), 1)
  expect_equal(test$model_name, "tier2_content_contrast")
  expect_equal(test$exposure, "st_watch")
  expect_equal(test$family, "wellbeing")
  expect_equal(test$level, "L0")
  expect_equal(test$term, "no difference from st_game, st_socmedia")
  expect_equal(test$k_datasets, 8L)
  expect_equal(test$status, "pooled")
  # Watching differs from gaming by 0.15 SD per hour.
  expect_lt(test$p_test, 0.05)

  # With the same slope for every class the test does not reject.
  same <- fits
  set.seed(5)
  same$estimate <- stats::rnorm(nrow(same), 0, same$se)
  expect_gt(
    test_class_contrasts(
      same,
      contrast_registry(),
      NULL,
      settings,
      classes
    )$p_test,
    0.05
  )

  # A class enters with the minimum number of datasets, and the reference
  # is the first class the family has.
  few <- fits[
    fits$exposure_second != "st_socmedia" | fits$dataset_id %in% c("d1", "d2"),
  ]
  expect_equal(
    test_class_contrasts(
      few,
      contrast_registry(),
      NULL,
      settings,
      classes
    )$term,
    "no difference from st_game"
  )
  later <- fits[fits$exposure_first != "st_watch", ]
  moved <- test_class_contrasts(
    later,
    contrast_registry(),
    NULL,
    settings,
    classes
  )
  expect_equal(moved$exposure, "st_game")
  expect_equal(moved$term, "no difference from st_socmedia")
  none <- test_class_contrasts(
    fits[fits$dataset_id %in% c("d1", "d2"), ],
    contrast_registry(),
    NULL,
    settings,
    classes
  )
  expect_equal(none$status, "insufficient data")
  expect_true(is.na(none$p_test))
  expect_equal(
    nrow(test_class_contrasts(
      NULL,
      contrast_registry(),
      NULL,
      settings,
      classes
    )),
    0
  )
  # The reference is the class asked for, wherever it sits in the pairs.
  expect_equal(
    test_class_contrasts(
      fits,
      contrast_registry(),
      NULL,
      settings,
      classes,
      reference = "st_game"
    )$term,
    "no difference from st_watch, st_socmedia"
  )
})

test_that("the family test is of the pooled differences that are reported", {
  settings <- analysis_settings()
  classes <- contrast_cells$exposure
  registry <- contrast_registry()
  registry$rows <- dplyr::bind_rows(
    registry$rows,
    dplyr::mutate(registry$rows, variable_name = "calm", node = "calm")
  )
  registry$tree <- dplyr::bind_rows(
    registry$tree,
    tibble::tibble(node = "calm", level = "L1", parent = "wellbeing")
  )
  fits <- contrast_fits(8)
  fits <- fits[fits$exposure == "st_watch - st_game", ]
  # Four datasets, two on each of two specific outcomes: neither specific
  # outcome pools, so there is no pooled difference to test.
  split <- fits[fits$dataset_id %in% paste0("d", 1:4), ]
  split$outcome[split$dataset_id %in% c("d3", "d4")] <- "calm"
  pooled <- pool_class_contrasts(split, registry, NULL, settings)
  expect_equal(
    pooled$status[pooled$level == "L0"],
    "no specific outcome pooled"
  )
  none <- test_class_contrasts(split, registry, NULL, settings, classes)
  expect_equal(none$status, "insufficient data")
  expect_true(is.na(none$p_test))

  # Two specific outcomes that pull opposite ways average to nothing,
  # whatever their sizes: the test is of the plain average, as the pooled
  # difference is.
  set.seed(3)
  opposed <- dplyr::bind_rows(
    fits,
    dplyr::mutate(
      fits[fits$dataset_id %in% paste0("d", 1:4), ],
      outcome = "calm",
      estimate = 0.15 + stats::rnorm(dplyr::n(), 0, 0.01)
    )
  )
  opposed$estimate[opposed$outcome == "score"] <- -0.15 +
    stats::rnorm(sum(opposed$outcome == "score"), 0, 0.01)
  family <- pool_class_contrasts(opposed, registry, NULL, settings)
  family <- family[family$level == "L0", ]
  expect_equal(family$estimate, 0, tolerance = 0.02, scale = 1)
  test <- test_class_contrasts(opposed, registry, NULL, settings, classes)
  expect_gt(test$p_test, 0.05)
  # With one pair, the test is of that pair's pooled difference.
  expect_equal(test$k_datasets, 8L)
})

test_that("each pair is pooled up the tree under its own name", {
  settings <- analysis_settings()
  fits <- contrast_fits(6)
  correlations <- tibble::tibble(
    exposure = "st_watch",
    unit = character(),
    outcome_a = character(),
    outcome_b = character(),
    r = numeric()
  )
  pooled <- pool_class_contrasts(
    fits,
    contrast_registry(),
    correlations,
    settings
  )
  family <- pooled[pooled$level == "L0", ]
  expect_setequal(family$exposure, unique(fits$exposure))
  pair <- family[family$exposure == "st_watch - st_game", ]
  expect_equal(pair$exposure_first, "st_watch")
  expect_equal(pair$exposure_second, "st_game")
  expect_equal(pair$estimate, -0.15, tolerance = 0.05, scale = 1)
  expect_equal(pair$k_datasets, 6L)
  expect_equal(nrow(pool_class_contrasts(NULL, contrast_registry())), 0)
})
