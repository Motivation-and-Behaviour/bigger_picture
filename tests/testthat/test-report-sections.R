# The formatting targets of the report sections: labels, cuts and counts.

mock_units <- function() {
  tibble::tibble(
    unit = paste0("u", 1:6),
    dataset_id = c("1", "1", "2", "3", "4", "5"),
    wave = c("a", "b", "a", "a", "a", "a"),
    country = c("X", "X", "X", "Y", NA, "Y"),
    year = c(2001, 2006, 2012, 2012, 2012, 2013),
    rows = c(100L, 200L, 50L, 20L, 40L, 5L),
    age_median = c(4, 9, 13, 13, 17, 6),
    measure_type = c(rep("Categorical", 4), "Continuous", NA),
    responder = c(rep("Self", 4), "Parent or carer", NA)
  )
}

mock_report_settings <- function() {
  list(
    min_unit_rows = 30L,
    min_datasets = 2L,
    school_stage_breaks = c(-Inf, 5, 8, 12, 16, Inf),
    school_stage_labels = c(
      "Before school",
      "Early Stage 1 to Stage 1",
      "Stages 2-3",
      "Stages 4-5",
      "Stage 6"
    )
  )
}

test_that("the sample grids count datasets once and hide small cells", {
  units <- mock_units()
  datasets <- tibble::tibble(
    dataset_id = as.character(1:5),
    design = c("A", "B", "B", "B", "B"),
    weighted = c(TRUE, FALSE, TRUE, FALSE, FALSE),
    participants_rows = c(300L, 50L, 20L, 40L, 5L)
  )
  grids <- summarise_sample_grids(
    units,
    datasets,
    mock_report_settings(),
    min_country_datasets = 2
  )

  expect_identical(grids$n_countries, 2L)
  # Both countries are in two datasets; nothing is left to gather.
  expect_identical(grids$countries$country[1:2], c("X", "Y"))
  expect_identical(grids$countries$datasets[1:2], c(2L, 2L))
  expect_identical(grids$countries$observations[1], 350L)
  expect_identical(grids$countries$countries_gathered[3], 0L)

  # 2010 to 2014, Stages 4-5: datasets 2 and 3, 70 rows between them.
  cell <- grids$year_stage[
    grids$year_stage$period == 2010 &
      grids$year_stage$stage == "Stages 4–5",
  ]
  expect_identical(cell$datasets, 2L)
  expect_identical(cell$observations, 70L)
  # The five-row cell is under the minimum and is not shown.
  expect_false(any(grids$year_stage$observations < 30))
  expect_identical(levels(grids$stages$stage)[3], "Stages 2–3")

  expect_identical(grids$design$design, c("B", "A"))
  expect_identical(grids$design$weighted, c(1L, 1L))
})

test_that("labels fall back to the name they were given", {
  expect_identical(
    label_report_exposure(c("game", "not_an_exposure")),
    c("Gaming", "not_an_exposure")
  )
  expect_identical(label_report_family("mental_health"), "Mental health")
  schema <- tibble::tibble(variable_name = "beh_new", label = "A new row")
  expect_identical(
    label_report_outcome(c("beh_fight", "beh_new", "beh_other"), schema),
    c("Was in a physical fight", "A new row", "beh_other")
  )
  registry <- tibble::tibble(
    variable_name = c("st_watch", "st_game_wd"),
    exposure = c("watch", "game")
  )
  expect_identical(
    label_report_measure(c("total_screen", "st_game_wd"), registry),
    c("Total screen time", "Gaming")
  )
})

test_that("checks are summarised with every check listed", {
  violations <- tibble::tibble(
    dataset_id = c("1", "1", "2", "2"),
    check = c("above_max", "above_max", "above_max", "screen_scale"),
    severity = c("review", "review", "advisory", "review"),
    n = c(3, 4, 100, 9)
  )
  dropped <- tibble::tibble(
    dataset_id = c("1", "2", "2"),
    reason = c("age_missing", "age_missing", "age_over_limit"),
    n = c(5L, 5L, 30L)
  )
  days <- tibble::tibble(
    dataset_id = c("1", "2"),
    n = c(10L, 20L),
    n_differs = c(0L, 1L)
  )
  manifest <- tibble::tibble(primary_rows = c(100L, 100L))
  checks <- summarise_report_checks(violations, dropped, days, manifest)

  expect_identical(checks$dropped$observations, c(30L, 10L))
  expect_equal(checks$dropped$share, c(0.15, 0.05))
  # Advisory findings are context and are not counted.
  above <- checks$findings[grepl("above the highest", checks$findings$check), ]
  expect_identical(above$datasets, 1L)
  expect_equal(above$values, 7)
  expect_true(any(checks$findings$datasets == 0))
  expect_identical(checks$days$differing, 1L)
})

test_that("outcomes by period need enough datasets and periods", {
  outcomes <- tibble::tibble(
    dataset_id = rep(c("1", "2"), each = 3),
    grouping = "all",
    group = "all",
    variable_name = "beh_fight",
    year = rep(c(2001, 2006, 2011), 2),
    n = 100L,
    prevalence = c(0.1, 0.2, 0.3, 0.3, 0.4, 0.5)
  )
  pooled <- tibble::tibble(
    variable_name = "beh_fight",
    grouping = c("all", "school_stage"),
    group = c("all", "Stage 6"),
    datasets = 2L,
    rows = 600L,
    prevalence_mid = 0.3,
    prevalence_low = 0.2,
    prevalence_high = 0.4
  )
  schema <- tibble::tibble(variable_name = character(), label = character())
  out <- summarise_report_outcomes(
    pooled,
    outcomes,
    schema,
    mock_report_settings()
  )
  expect_identical(out$by_period$period, c(2000, 2005, 2010))
  expect_equal(out$by_period$prevalence_mid, c(0.2, 0.3, 0.4))
  expect_true(all(out$by_period$in_figure))
  # One stage is not enough points for the figure.
  expect_false(out$by_stage$in_figure)

  fewer <- summarise_report_outcomes(
    pooled,
    outcomes[outcomes$year < 2010, ],
    schema,
    mock_report_settings()
  )
  expect_identical(nrow(fewer$by_period), 0L)
})

test_that("with no datasets there are no report section targets", {
  empty <- tibble::tibble(dataset_key = character(), dataset_id = character())
  expect_identical(report_section_targets(empty), list())
})
