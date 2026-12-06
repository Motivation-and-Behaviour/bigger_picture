# Curves within groups of a unit's children, and the models settled by
# counting what the data hold: tables built by hand, so the answer is known.

skip_unless_engine_needed()
skip_if_not_installed("fixest")
skip_if_not_installed("metafor")
skip_if_not_installed("clubSandwich")

# One dataset of two units, with a curve that differs between the sexes:
# flat for boys, and 0.15 SD lower per hour past two hours for girls.
group_prepared <- function(n = 6000, seed = 1) {
  set.seed(seed)
  x <- pmin(stats::rgamma(n, shape = 2, scale = 1.2), 10)
  sex <- sample(c("Female", "Male", "Other"), n, TRUE, c(0.49, 0.49, 0.02))
  age <- stats::runif(n, 6, 14)
  score <- ifelse(sex == "Female", -0.15 * pmax(x - 2, 0), 0) + stats::rnorm(n)
  unit <- rep(c("d|a|x", "d|b|x"), each = n / 2)
  settings <- analysis_settings()
  list(
    base = tibble::tibble(
      dataset_id = "d",
      participant_id = as.character(seq_len(n)),
      wave = rep(c("a", "b"), each = n / 2),
      country = "x",
      unit = unit,
      age_years = age,
      sex = sex,
      school_stage = as.character(cut(
        age,
        settings$school_stage_breaks,
        settings$school_stage_labels,
        right = FALSE
      )),
      # Recorded in the first unit only.
      ses_household = ifelse(
        unit == "d|a|x",
        sample(
          c("Low", "Medium", "High", NA),
          n,
          TRUE,
          c(0.32, 0.32, 0.32, 0.04)
        ),
        NA
      ),
      survey_weight_norm = NA_real_
    ),
    exposures = tibble::tibble(st_watch = x),
    outcomes = tibble::tibble(
      score = score,
      liking = as.numeric(cut(score, 5))
    ),
    outcomes_z = tibble::tibble(score = standardise_within(score, unit, 30L))
  )
}
group_registry <- function() {
  list(
    rows = tibble::tibble(
      variable_name = c("score", "liking"),
      score_type = c("continuous", "ordinal"),
      direction = "higher_better"
    )
  )
}
group_schema <- function() {
  tibble::tibble(
    variable_name = c("score", "liking"),
    allowed_values = c(NA, "1|2|3|4|5")
  )
}
group_settings <- function() {
  analysis_settings()[c(bp_curve_settings(), "school_stage_labels")]
}
group_cells <- tibble::tibble(
  exposure = "st_watch",
  outcome = c("score", "liking")
)

test_that("each row is put in its group, or in none", {
  prepared <- group_prepared(600)
  settings <- group_settings()
  sex <- curve_strata(prepared$base, "sex", settings)
  expect_equal(levels(sex), c("girls", "boys"))
  expect_equal(
    as.character(sex),
    unname(c(Female = "girls", Male = "boys", Other = NA)[prepared$base$sex])
  )
  stage <- curve_strata(prepared$base, "school_stage", settings)
  expect_equal(levels(stage), settings$school_stage_labels)
  expect_equal(as.character(stage), prepared$base$school_stage)
  # The socioeconomic groups are those of the unit's own measure, and a
  # unit that records none has no groups.
  ses <- curve_strata(prepared$base, "ses", settings)
  first <- prepared$base$unit == "d|a|x"
  expect_true(all(is.na(ses[!first])))
  expect_equal(
    as.character(ses[first]),
    unname(c(Low = "lowest", Medium = "middle", High = "highest")[
      prepared$base$ses_household[first]
    ])
  )
  expect_error(curve_strata(prepared$base, "height", settings), "unknown")
  expect_error(
    curve_strata(prepared$base, "school_stage", list()),
    "no school stages"
  )
})

test_that("a group's curve is the curve of its rows, on the unit's scale", {
  prepared <- group_prepared()
  settings <- group_settings()
  fits <- fit_stage1_curves_by(
    prepared,
    group_cells,
    group_registry(),
    group_schema(),
    settings,
    by = "sex"
  )
  expect_setequal(fits$stratum, c("girls", "boys"))
  expect_equal(unique(fits$by), "sex")
  expect_equal(nrow(fits), 8)
  expect_true(all(fits$status == "fitted"))

  # The same as fitting the girls of one unit by hand, with the outcome
  # standardised over the whole unit and no term for sex.
  rows <- prepared$base$unit == "d|a|x" & prepared$base$sex == "Female"
  by_hand <- fit_curve_unit(
    data.frame(
      x = prepared$exposures$st_watch[rows],
      y = prepared$outcomes_z$score[rows],
      age = prepared$base$age_years[rows],
      sex = "Female",
      weight = NA_real_,
      cluster = NA_character_,
      family = NA_character_
    ),
    settings
  )
  girls <- fits[
    fits$stratum == "girls" & fits$unit == "d|a|x" & fits$outcome == "score",
  ]
  expect_equal(girls$coef[[1]], by_hand$coef[[1]])
  expect_equal(girls$n, sum(rows))
  expect_false(grepl("sex", girls$covariates))

  # An ordinal score treated as a number is standardised over the unit,
  # not over the group.
  whole <- standardise_within(prepared$outcomes$liking, prepared$base$unit, 30L)
  ordinal <- fit_curve_unit(
    data.frame(
      x = prepared$exposures$st_watch[rows],
      y = whole[rows],
      age = prepared$base$age_years[rows],
      sex = "Female",
      weight = NA_real_,
      cluster = NA_character_,
      family = NA_character_
    ),
    settings
  )
  liking <- fits[
    fits$stratum == "girls" & fits$unit == "d|a|x" & fits$outcome == "liking",
  ]
  expect_equal(liking$coef[[1]], ordinal$coef[[1]])

  # Girls' curve falls past two hours and boys' does not.
  contrast <- curve_basis(5, settings)[1, ] - curve_basis(1, settings)[1, ]
  at_five <- function(stratum) {
    rows <- fits[fits$stratum == stratum & fits$outcome == "score", ]
    mean(vapply(rows$coef, function(coef) sum(contrast * coef), numeric(1)))
  }
  expect_lt(at_five("girls"), -0.25)
  expect_gt(at_five("boys"), -0.15)

  # A unit without the grouping gives no rows; a dataset without it, NULL.
  ses <- fit_stage1_curves_by(
    prepared,
    group_cells,
    group_registry(),
    group_schema(),
    settings,
    by = "ses"
  )
  expect_equal(unique(ses$unit), "d|a|x")
  expect_setequal(ses$stratum, c("lowest", "middle", "highest"))
  prepared$base$sex <- NA_character_
  expect_null(fit_stage1_curves_by(
    prepared,
    group_cells,
    group_registry(),
    group_schema(),
    settings,
    by = "sex"
  ))
  expect_null(fit_stage1_curves_by(
    NULL,
    group_cells,
    group_registry(),
    group_schema(),
    settings,
    by = "sex"
  ))
})

test_that("each group's curves are pooled on their own", {
  settings <- group_settings()
  fits <- dplyr::bind_rows(lapply(1:6, function(i) {
    prepared <- group_prepared(4000, seed = i)
    prepared$base$dataset_id <- paste0("d", i)
    prepared$base$unit <- paste0("d", i, substring(prepared$base$unit, 2))
    fit_stage1_curves_by(
      prepared,
      group_cells[1, ],
      group_registry(),
      group_schema(),
      settings,
      by = "sex"
    )
  }))
  pooled <- pool_curve_strata(fits, settings, group_registry())
  expect_setequal(pooled$summaries$stratum, c("girls", "boys"))
  expect_equal(pooled$summaries$strata, c(2L, 2L))
  expect_equal(pooled$summaries$strata_pooled, c(2L, 2L))
  expect_equal(pooled$summaries$comparable, c(TRUE, TRUE))
  # The same as pooling one group's rows alone.
  girls <- pool_curve_cells(
    fits[fits$stratum == "girls", ],
    settings,
    group_registry()
  )
  expect_equal(
    pooled$curves$estimate[pooled$curves$stratum == "girls"],
    girls$curves$estimate
  )
  read <- function(stratum, hour) {
    curve <- pooled$curves[pooled$curves$stratum == stratum, ]
    curve$estimate[curve$hours == hour]
  }
  expect_equal(read("girls", 5), -0.45, tolerance = 0.1, scale = 1)
  expect_equal(read("boys", 5), 0, tolerance = 0.1, scale = 1)

  # A group with too few datasets is counted as not pooled.
  thin <- fits[fits$stratum == "girls" | fits$dataset_id %in% c("d1", "d2"), ]
  summaries <- pool_curve_strata(thin, settings, group_registry())$summaries
  expect_equal(summaries$strata_pooled, c(1L, 1L))
  expect_equal(summaries$comparable, c(FALSE, FALSE))
  # Named groups must each be pooled: one pooled group of two named is
  # not enough, and a group not named does not count.
  named <- function(curves, compare) {
    pool_curve_strata(curves, settings, group_registry(), compare)$summaries
  }
  expect_true(all(named(fits, c("girls", "boys"))$comparable))
  expect_false(any(named(thin, c("girls", "boys"))$comparable))
  expect_true(all(named(thin, "girls")$comparable))
  expect_false(any(named(fits, c("girls", "other"))$comparable))
  expect_equal(nrow(pool_curve_strata(NULL, settings)$summaries), 0)

  # Units take the group of their unit, and a unit without one is left out.
  units <- tibble::tibble(
    unit = unique(fits$unit),
    measure_type = rep(c("Categorical", "Continuous", NA), 4)
  )
  labelled <- label_curve_units(
    fits[fits$stratum == "girls", ],
    units,
    "measure_type"
  )
  expect_equal(unique(labelled$by), "measure_type")
  expect_equal(
    labelled$stratum,
    units$measure_type[match(labelled$unit, units$unit)]
  )
  by_type <- pool_curve_strata(labelled, settings, group_registry())
  expect_setequal(by_type$summaries$stratum, c("Categorical", "Continuous"))

  # The pooled curves take their models' names by cell.
  model_cells <- tibble::tibble(
    model_name = c("thresholds_by_sex", "thresholds_by_sex_other"),
    exposure = c("st_watch", "st_game"),
    outcome = "score"
  )
  named <- label_curve_models(pooled, model_cells, model_cells$model_name)
  expect_equal(unique(named$summaries$model_name), "thresholds_by_sex")
  expect_equal(unique(named$curves$model_name), "thresholds_by_sex")
  expect_equal(nrow(named$curves), nrow(pooled$curves))
})

test_that("the comparison of school with any location is counted", {
  count <- function(dataset, exposure, outcome, not_usable = NA) {
    tibble::tibble(
      dataset_id = dataset,
      unit = paste0(dataset, "|a"),
      exposure = exposure,
      outcome = outcome,
      n_rows = 100L,
      model = "linear",
      not_usable = not_usable
    )
  }
  cell_counts <- dplyr::bind_rows(
    # Both rows, for the same outcome row.
    count("d1", "st_educational_school", "read"),
    count("d1", "st_educational_wd", "read"),
    # Both rows, for different outcome rows.
    count("d2", "st_educational_school", "read"),
    count("d2", "st_educational_wd", "mood"),
    # Both rows, the weekday one not usable.
    count("d3", "st_educational_school", "read"),
    count("d3", "st_educational_wd", "read", "fewer rows"),
    count("d4", "st_educational_school", "mood"),
    count("d4", "st_educational_wd", "mood"),
    count("d5", "st_educational_school", "mood"),
    count("d5", "st_educational_wd", "mood"),
    count("d6", "st_educational_school", "mood"),
    count("d6", "st_educational_wd", "mood")
  )
  model_cells <- tidyr::expand_grid(
    model_name = "moderation_location",
    exposure = "st_educational_school",
    outcome = c("read", "mood", "focus")
  )
  registry <- list(
    rows = tibble::tibble(
      variable_name = c("read", "mood", "focus"),
      prereg_family = c("learning", "mental_health", "cognition")
    )
  )
  out <- location_support(
    cell_counts,
    model_cells,
    registry,
    list(min_datasets = 4L)
  )
  expect_equal(out$family, c("learning", "mental_health", "cognition"))
  expect_equal(out$k_datasets, c(1L, 3L, 0L))
  expect_equal(
    out$status,
    c("insufficient data", "insufficient data", "no data")
  )
  # Once a family has the minimum the contrast must be built: the count
  # stops and does not pass for an unestimated row.
  expect_error(
    location_support(
      cell_counts,
      model_cells,
      registry,
      list(min_datasets = 3L)
    ),
    "must be built"
  )
  expect_equal(unique(out$level), "L0")
  expect_equal(unique(out$moderator), "location")
  expect_equal(
    nrow(location_support(cell_counts, model_cells[0, ], registry)),
    0
  )
})

test_that("rare binary rows are found from the counts", {
  count <- function(dataset, unit, outcome, not_usable = NA, n_rows = 100L) {
    tibble::tibble(
      dataset_id = dataset,
      unit = unit,
      exposure = "total_screen",
      outcome = outcome,
      n_rows = n_rows,
      model = "logistic",
      not_usable = not_usable
    )
  }
  few <- "fewer than 10 rows in one class"
  cell_counts <- dplyr::bind_rows(
    # Two of three units rare; a unit under the minimum size is not counted.
    count("d1", "a", "rare", few),
    count("d1", "b", "rare", few),
    count("d2", "c", "rare"),
    count("d2", "d", "rare", "fewer rows than the minimum unit size", 10L),
    # Half the units rare is not more than half.
    count("d1", "a", "common", few),
    count("d2", "c", "common")
  )
  model_cells <- tibble::tibble(
    model_name = "tier1_total",
    exposure = "total_screen",
    outcome = c("rare", "common")
  )
  out <- rare_binary_support(
    cell_counts,
    model_cells,
    list(min_unit_rows = 30L, min_datasets = 3L)
  )
  expect_equal(out$model_name, "rare_binary_total")
  expect_equal(out$outcome, "rare")
  expect_equal(out$k_units, 3L)
  expect_equal(out$k_units_rare, 2L)
  expect_equal(out$k_datasets, 2L)
  expect_equal(out$status, "insufficient data")
  expect_error(
    rare_binary_support(
      cell_counts,
      model_cells,
      list(min_unit_rows = 30L, min_datasets = 2L)
    ),
    "must be built"
  )
  expect_equal(
    nrow(rare_binary_support(
      cell_counts[5:6, ],
      model_cells,
      list(
        min_unit_rows = 30L,
        min_datasets = 3L
      )
    )),
    0
  )
})
