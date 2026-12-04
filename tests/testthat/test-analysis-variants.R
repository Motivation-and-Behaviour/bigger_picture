# The sensitivity analyses that change a dataset's prepared tables: each
# variant on tables built by hand, so that what it changes is known.

skip_unless_engine_needed()

variant_registries <- function() {
  item <- function(name, exposure, class, axis, day) {
    tibble::tibble(
      variable_name = name,
      exposure = exposure,
      content_class = class,
      axis = axis,
      context = "any",
      day = day,
      unit = "hours",
      include = TRUE
    )
  }
  days <- c(usual = "", weekday = "_wd", weekend = "_we")
  rows <- lapply(names(days), function(day) {
    dplyr::bind_rows(
      item(
        paste0("st_watch", days[[day]]),
        "watch",
        "non_interactive",
        "activity",
        day
      ),
      item(
        paste0("st_game", days[[day]]),
        "game",
        "interactive",
        "activity",
        day
      ),
      item(paste0("st_total", days[[day]]), "total", NA, "aggregate", day)
    )
  })
  list(
    exposures = dplyr::bind_rows(
      rows,
      tibble::tibble(
        variable_name = "st_measure_type",
        axis = "metadata",
        context = "any",
        include = TRUE
      )
    ),
    outcomes = list(
      rows = tibble::tibble(
        variable_name = c("score", "event"),
        score_type = c("continuous", "binary"),
        standardise_by = NA_character_
      )
    )
  )
}

# Two units of ten rows: unit a recorded in bands, unit b continuously.
variant_prepared <- function() {
  n <- 20
  unit <- rep(c("d|a", "d|b"), each = 10)
  watch <- c(0, 0.5, 0.5, 1.5, 1.5, 1.5, 3, 3, 5, 5, seq(0.1, 4.6, 0.5))
  game <- c(rep(c(0.5, 1.5), 5), seq(0.2, 2, 0.2))
  score <- c(10, 11, 12, 10, 11, 12, 10, 11, 12, 40, 1:9, 60)
  list(
    base = tibble::tibble(
      dataset_id = "d",
      participant_id = as.character(seq_len(n)),
      wave = rep(c("a", "b"), each = 10),
      country = "x",
      unit = unit,
      st_measure_type = rep(c("Categorical", "Continuous"), each = 10),
      survey_weight_norm = c(rep(1, 10), rep(NA_real_, 10))
    ),
    exposures = tibble::tibble(
      st_watch = watch,
      st_game = game,
      total_screen = watch + game,
      total_source = "summed",
      total_rows = "st_watch|st_game",
      total_coverage = 2L,
      total_capped = c(rep(FALSE, 19), TRUE),
      other_watch = game,
      other_game = watch
    ),
    outcomes = tibble::tibble(score = score, event = rep(c(0, 1), 10)),
    outcomes_z = tibble::tibble(
      score = standardise_within(score, unit, 2L)
    )
  )
}

# The settings the pipeline hands a variant, and no others: a setting a
# variant reads and this list lacks would be NULL in the pipeline too. The
# units here are small, so the minimum unit size is lowered to match.
variant_settings <- function() {
  settings <- default_analysis_settings()[union(
    bp_imputed_model_settings(),
    bp_prepare_settings()
  )]
  settings$min_unit_rows <- 2L
  settings
}

vary <- function(variant, prepared = variant_prepared(), exceptions = NULL) {
  registries <- variant_registries()
  vary_prepared(
    prepared,
    variant,
    registries$exposures,
    registries$outcomes,
    exceptions,
    variant_settings()
  )
}

test_that("a variant keeps the rows and says whether it changed anything", {
  prepared <- variant_prepared()
  # The variant that keeps implausible values needs their list, and has
  # tests of its own below.
  for (variant in setdiff(bp_prepared_variants(), "implausible_retained")) {
    out <- vary(variant, prepared)
    expect_equal(nrow(out$exposures), nrow(prepared$exposures))
    expect_equal(nrow(out$outcomes), nrow(prepared$outcomes))
    expect_type(out$changed, "logical")
  }
  expect_error(vary("nothing"), "unknown variant")
  expect_null(vary("unweighted", NULL))
  # Nothing to change: no capped total, no weights.
  plain <- prepared
  plain$exposures$total_capped <- FALSE
  plain$base$survey_weight_norm <- NA_real_
  expect_false(vary("total_over_24_excluded", plain)$changed)
  expect_false(vary("unweighted", plain)$changed)
  # Every variant is a row of the model list, with the names the pipeline
  # uses.
  spec <- read_model_spec(file.path(repo_root, bp_models_path()))
  listed <- bp_refit_variants()
  expect_setequal(listed$variant, bp_prepared_variants())
  expect_equal(
    spec$variant[match(listed$model_name, spec$model_name)],
    listed$variant
  )
})

test_that("a capped total is excluded, and only that", {
  prepared <- variant_prepared()
  out <- vary("total_over_24_excluded", prepared)
  expect_true(out$changed)
  expect_true(is.na(out$exposures$total_screen[20]))
  expect_equal(
    out$exposures$total_screen[1:19],
    prepared$exposures$total_screen[1:19]
  )
  expect_equal(out$exposures$st_watch, prepared$exposures$st_watch)
  # The value is marked as excluded, so its row is left out of the total's
  # models and no total is imputed for it; the outcomes stay.
  expect_equal(which(exposure_excluded(out, "total_screen")), 20L)
  expect_false(any(exposure_excluded(out, "st_watch")))
  expect_equal(out$outcomes, prepared$outcomes)
})

test_that("unweighted drops every weight", {
  out <- vary("unweighted")
  expect_true(out$changed)
  expect_true(all(is.na(out$base$survey_weight_norm)))
})

test_that("continuous only blanks screen use on the other rows", {
  prepared <- variant_prepared()
  out <- vary("continuous_exposure_only", prepared)
  banded <- 1:10
  for (column in c("st_watch", "st_game", "total_screen", "other_watch")) {
    expect_true(all(is.na(out$exposures[[column]][banded])))
    expect_equal(
      out$exposures[[column]][-banded],
      prepared$exposures[[column]][-banded]
    )
  }
  # A row with no recorded format is not known to be continuous.
  unknown <- prepared
  unknown$base$st_measure_type[11] <- NA
  expect_true(is.na(
    vary("continuous_exposure_only", unknown)$exposures$st_watch[11]
  ))
  # The values are marked as excluded, so those rows are left out of the
  # models and are not given imputed screen use.
  for (column in c("st_watch", "st_game", "total_screen", "other_watch")) {
    expect_equal(which(exposure_excluded(out, column)), banded)
  }
  expect_equal(out$outcomes, prepared$outcomes)
})

test_that("three deviations from the median are worked out on the right rows", {
  # By hand, on the non-zero values of one unit.
  values <- c(0, 0, 1, 1, 2, 2, 2, 3, 3, 20)
  among <- values > 0
  centre <- stats::median(values[among])
  spread <- stats::mad(values[among])
  expect_equal(
    beyond_mad(values, among),
    among & abs(values - centre) > 3 * spread
  )
  expect_equal(which(beyond_mad(values, among)), 10L)
  # No spread, or too few values: nothing is beyond.
  expect_false(any(beyond_mad(c(1, 1, 1, 1, 9), rep(TRUE, 5))))
  expect_false(any(beyond_mad(c(1, NA, NA), c(TRUE, FALSE, FALSE))))
})

test_that("the rule on exposures is applied within unit, and keeps zeros", {
  prepared <- variant_prepared()
  # One far value in each unit; in unit b it would not be far among unit
  # a's values.
  prepared$exposures$st_watch[10] <- 23
  prepared$exposures$st_watch[20] <- 23
  out <- vary("mad_exposure", prepared)
  expect_true(is.na(out$exposures$st_watch[10]))
  expect_true(is.na(out$exposures$st_watch[20]))
  expect_equal(out$exposures$st_watch[1], 0)
  expect_equal(sum(is.na(out$exposures$st_watch)), 2)
  # The other screen rows are judged on their own values.
  expect_equal(out$exposures$st_game, prepared$exposures$st_game)
  expect_equal(out$outcomes, prepared$outcomes)
  # The values are excluded, not left to be imputed.
  expect_equal(which(exposure_excluded(out, "st_watch")), c(10L, 20L))
  expect_false(any(exposure_excluded(out, "st_game")))
})

test_that("the rule on outcomes leaves scale scores out and standardises again", {
  prepared <- variant_prepared()
  out <- vary("mad_outcome", prepared)
  # The far score of each unit goes; the binary row is not a scale score.
  expect_true(all(is.na(out$outcomes$score[c(10, 20)])))
  expect_equal(sum(is.na(out$outcomes$score)), 2)
  expect_equal(out$outcomes$event, prepared$outcomes$event)
  kept <- prepared$outcomes$score
  kept[c(10, 20)] <- NA
  expect_equal(
    out$outcomes_z$score,
    standardise_within(kept, prepared$base$unit, 2L)
  )
  expect_false(isTRUE(all.equal(
    out$outcomes_z$score[1:9],
    prepared$outcomes_z$score[1:9]
  )))
  expect_equal(out$exposures, prepared$exposures)
  # An exception's own groups are used where the row has them.
  exceptions <- tibble::tibble(
    variable_name = "score",
    action = "standardise_by",
    value = "dataset|country"
  )
  whole <- vary("mad_outcome", prepared, exceptions)
  expect_equal(
    whole$outcomes_z$score,
    standardise_within(whole$outcomes$score, prepared$base$country, 2L)
  )
  # The rule is worked out within those groups too. Here two instruments
  # share a unit, one scored in the tens and, for two children, one in
  # the thousands: within the unit those two are far from the median, and
  # within their own group they are not.
  mixed <- prepared
  mixed$base$instrument <- rep(c(rep("short", 8), rep("long", 2)), 2)
  mixed$outcomes$score <- rep(c(10:17, 1000, 1100), 2)
  by_instrument <- tibble::tibble(
    variable_name = "score",
    action = "standardise_by",
    value = "dataset|wave|country|instrument"
  )
  expect_equal(
    sum(is.na(vary("mad_outcome", mixed, by_instrument)$outcomes$score)),
    0
  )
  expect_gt(sum(is.na(vary("mad_outcome", mixed)$outcomes$score)), 0)
})

test_that("the top band is scored above its bound, and the total follows", {
  prepared <- variant_prepared()
  registries <- variant_registries()
  band <- function(prepared, ...) {
    vary_top_band(prepared, registries$exposures, variant_settings(), ...)
  }
  out <- band(prepared, min_top = 2L)
  # In the banded unit the top value of watching is 5 and the next 3, so
  # the top band becomes 7; gaming's 1.5 over 0.5 becomes 2.5.
  expect_equal(out$exposures$st_watch[9:10], c(7, 7))
  expect_equal(out$exposures$st_watch[1:8], prepared$exposures$st_watch[1:8])
  expect_equal(out$exposures$st_game[1:10], rep(c(0.5, 2.5), 5))
  # The continuous unit is left alone.
  expect_equal(
    out$exposures$st_watch[11:20],
    prepared$exposures$st_watch[11:20]
  )
  # The summed total moves by what its rows moved.
  expect_equal(
    out$exposures$total_screen[1:10],
    out$exposures$st_watch[1:10] + out$exposures$st_game[1:10]
  )
  expect_equal(
    out$exposures$total_screen[11:20],
    prepared$exposures$total_screen[11:20]
  )
  # What was rescored is on record.
  noted <- out$top_band
  expect_equal(noted$unit, c("d|a", "d|a"))
  expect_equal(noted$method, c("item", "item"))
  expect_equal(noted$rescored[noted$variable == "st_watch"], 7)
  expect_equal(noted$rows[noted$variable == "st_watch"], 2L)
  # Never above the plausibility limit.
  high <- prepared
  high$exposures$st_watch[9:10] <- 20
  expect_equal(band(high, min_top = 2L)$exposures$st_watch[9:10], c(24, 24))
  # Too few rows at the highest value to call it a band: as the pipeline
  # runs it, two rows are not enough.
  few <- vary("top_band_scoring", prepared)
  expect_equal(few$exposures$st_watch, prepared$exposures$st_watch)
  expect_equal(
    few$top_band$method[few$top_band$variable == "st_watch"],
    "too few rows at the highest value"
  )
  # Too many values to be bands.
  many <- band(prepared, min_top = 2L, max_levels = 3L)
  expect_equal(many$exposures$st_watch, prepared$exposures$st_watch)
  expect_match(
    many$top_band$method[many$top_band$variable == "st_watch"],
    "not read as banded"
  )
  # One value only in the unit: there is no band below to measure.
  flat <- prepared
  flat$exposures$st_game[1:10] <- 1
  expect_equal(band(flat, min_top = 2L)$exposures$st_game[1:10], rep(1, 10))
})

test_that("a usual day built from banded day items is worked out again", {
  prepared <- variant_prepared()
  registries <- variant_registries()
  # In the banded unit watching is asked for weekdays and weekend days in
  # bands scored 0, 1, 3 and 5, and the usual day is their weighted mean.
  wd <- c(0, 1, 1, 3, 3, 5, 5, 5, 5, 5)
  we <- c(1, 1, 3, 3, 5, 5, 5, 5, 3, 0)
  prepared$exposures$st_watch_wd <- c(wd, rep(NA, 10))
  prepared$exposures$st_watch_we <- c(we, rep(NA, 10))
  prepared$exposures$st_watch[1:10] <- (5 * wd + 2 * we) / 7
  prepared$exposures$total_screen <- prepared$exposures$st_watch +
    prepared$exposures$st_game
  out <- vary_top_band(
    prepared,
    registries$exposures,
    variant_settings(),
    min_top = 2L
  )
  # The day items' top band of 5 over 3 becomes 7, and the usual day is
  # their mean again: its own highest value is not read as a band.
  wd_new <- ifelse(wd == 5, 7, wd)
  we_new <- ifelse(we == 5, 7, we)
  expect_equal(out$exposures$st_watch_wd[1:10], wd_new)
  expect_equal(out$exposures$st_watch_we[1:10], we_new)
  expect_equal(out$exposures$st_watch[1:10], (5 * wd_new + 2 * we_new) / 7)
  # Every row with a top band on either day moves, not only those at the
  # usual day's highest value.
  expect_equal(
    which(out$exposures$st_watch[1:10] != prepared$exposures$st_watch[1:10]),
    which(wd == 5 | we == 5)
  )
  expect_equal(
    out$top_band$method[out$top_band$variable == "st_watch"],
    "from day items"
  )
  expect_equal(
    out$exposures$total_screen[1:10],
    out$exposures$st_watch[1:10] + out$exposures$st_game[1:10]
  )
  # Row by row: a child whose usual day is not that mean has it from
  # another source, and that row is an item of its own, left as it is
  # here because it is alone; the others are still worked out again.
  own <- prepared
  own$exposures$st_watch[1] <- 4
  mixed <- vary_top_band(
    own,
    registries$exposures,
    variant_settings(),
    min_top = 2L
  )
  expect_equal(mixed$exposures$st_watch[1], 4)
  expect_equal(
    mixed$exposures$st_watch[2:10],
    ((5 * wd_new + 2 * we_new) / 7)[2:10]
  )
  expect_setequal(
    mixed$top_band$method[mixed$top_band$variable == "st_watch"],
    c("one value only", "from day items")
  )
})

test_that("a row with few children at the top shares another row's bands", {
  prepared <- variant_prepared()
  registries <- variant_registries()
  # Gaming has five children at its top band of 1.5 over 0.5. Watching
  # has the same two values but only one child at the top.
  prepared$exposures$st_watch[1:10] <- c(rep(0.5, 9), 1.5)
  out <- vary_top_band(prepared, registries$exposures, variant_settings())
  expect_equal(out$exposures$st_game[1:10], rep(c(0.5, 2.5), 5))
  expect_equal(out$exposures$st_watch[10], 2.5)
  expect_equal(
    out$top_band$method[out$top_band$variable == "st_watch"],
    "item, bands shared with another row"
  )
  # With other bands than any rescored row's, it is left.
  prepared$exposures$st_watch[10] <- 3
  left <- vary_top_band(prepared, registries$exposures, variant_settings())
  expect_equal(left$exposures$st_watch[10], 3)
  expect_equal(
    left$top_band$method[left$top_band$variable == "st_watch"],
    "too few rows at the highest value"
  )
})

test_that("weekday rows stand in only where the usual day has no value", {
  prepared <- variant_prepared()
  prepared$exposures$st_watch_wd <- prepared$exposures$st_watch + 1
  prepared$exposures$st_game_wd <- prepared$exposures$st_game + 1
  # Unit a has usual-day values, so nothing changes there or anywhere.
  expect_false(vary("weekday_rows", prepared)$changed)
  # Unit b records weekdays only, and has no total.
  only <- prepared
  only$exposures$st_watch[11:20] <- NA
  only$exposures$st_game[11:20] <- NA
  only$exposures$total_screen[11:20] <- NA
  out <- vary("weekday_rows", only)
  expect_true(out$changed)
  expect_equal(out$exposures$st_watch[11:20], only$exposures$st_watch_wd[11:20])
  expect_equal(out$exposures$st_watch[1:10], only$exposures$st_watch[1:10])
  expect_equal(
    out$exposures$total_screen[11:20],
    only$exposures$st_watch_wd[11:20] + only$exposures$st_game_wd[11:20]
  )
  expect_equal(unique(out$exposures$total_source[11:20]), "summed")
  expect_equal(unique(out$exposures$total_rows[11:20]), "st_watch|st_game")
  # Without the settings that derive a total, it stops and does not make
  # a total of nothing.
  registries <- variant_registries()
  expect_error(
    vary_prepared(
      only,
      "weekday_rows",
      registries$exposures,
      registries$outcomes,
      NULL,
      default_analysis_settings()[bp_imputed_model_settings()]
    ),
    "needs the settings that derive the total"
  )
  expect_equal(
    out$exposures$total_screen[1:10],
    only$exposures$total_screen[1:10]
  )
})

test_that("an unchanged dataset takes the main model's slopes", {
  cells <- tibble::tibble(exposure = "total_screen", outcome = "score")
  main <- tibble::tibble(
    unit = c("d|a", "d|a", "d|a"),
    exposure = c("total_screen", "total_screen", "st_watch"),
    outcome = c("score", "score", "score"),
    tier = c(1L, 2L, 1L),
    estimate = c(0.1, 0.2, 0.3),
    status = "fitted"
  )
  groups <- list(
    list(unchanged = TRUE, fits = NULL),
    list(unchanged = TRUE, fits = NULL)
  )
  out <- combine_stage1_variant(groups, 1:2, main, cells)
  expect_equal(out$estimate, 0.1)
  expect_false(out$refitted)
  expect_null(combine_stage1_variant(groups, 1:2, main[0, ], cells))
  # Changed for some imputations and not others cannot happen.
  mixed <- list(
    list(unchanged = TRUE, fits = NULL),
    list(unchanged = FALSE, fits = NULL)
  )
  expect_error(combine_stage1_variant(mixed, 1:2, main, cells), "for some")
  # A changed dataset in which nothing could be fitted has no slopes: it
  # does not fall back on the main model's.
  none <- list(
    list(unchanged = FALSE, fits = NULL),
    list(unchanged = FALSE, fits = NULL)
  )
  expect_null(combine_stage1_variant(none, 1:2, main, cells))
})

test_that("values over the limit are listed by prepared row, bar excluded ones", {
  registries <- variant_registries()
  settings <- variant_settings()
  harmonised <- tibble::tibble(
    participant_id = as.character(1:6),
    wave = c("a", "a", "a", "b", "b", "b"),
    st_measure_id = c(rep("primary", 5), "diary"),
    age_years = c(10, 10, 30, 10, 10, 10),
    st_watch = c(2, 30, 40, 26, 3, 50),
    st_game = c(1, 1, 1, 25, 1, 1)
  )
  info <- tibble::tibble(
    dataset_id = "d",
    baseline_wave = NA_character_,
    notes = NA_character_,
    included = TRUE
  )
  found <- list_over_limit(
    harmonised,
    info,
    registries$exposures,
    NULL,
    settings
  )
  # The adult's row and the diary row are not prepared rows; the four
  # rows left are numbered as the prepared tables number them.
  expect_equal(attr(found, "rows"), 4L)
  expect_equal(found$row, c(2L, 3L, 3L))
  expect_equal(found$variable, c("st_watch", "st_watch", "st_game"))
  expect_equal(found$value, c(30, 26, 25))
  # An exception that leaves a row out at a wave still applies.
  exceptions <- tibble::tibble(
    variable_name = "st_watch",
    wave = "b",
    action = "exclude"
  )
  kept <- list_over_limit(
    harmonised,
    info,
    registries$exposures,
    exceptions,
    settings
  )
  expect_equal(paste(kept$row, kept$variable), c("2 st_watch", "3 st_game"))
  out <- info
  out$included <- FALSE
  expect_equal(
    nrow(list_over_limit(
      harmonised,
      out,
      registries$exposures,
      NULL,
      settings
    )),
    0
  )
})

test_that("implausible values are put back, and the totals follow", {
  prepared <- variant_prepared()
  prepared$exposures$st_watch[c(3, 12)] <- NA
  prepared$exposures$total_screen[c(3, 12)] <- NA
  prepared$exposures$total_capped <- FALSE
  # Row 13 has a dedicated total over the limit.
  prepared$exposures$st_total <- NA_real_
  prepared$exposures$total_rows[13] <- "st_total"
  prepared$exposures$total_source[13] <- "dedicated"
  prepared$exposures$total_screen[13] <- NA
  over <- structure(
    tibble::tibble(
      row = c(3L, 12L, 13L),
      variable = c("st_watch", "st_watch", "st_total"),
      value = c(30, 10, 28)
    ),
    rows = 20L
  )
  registries <- variant_registries()
  run <- function(prepared, over) {
    vary_prepared(
      prepared,
      "implausible_retained",
      registries$exposures,
      registries$outcomes,
      NULL,
      variant_settings(),
      over
    )
  }
  out <- run(prepared, over)
  expect_true(out$changed)
  expect_equal(out$exposures$st_watch[c(3, 12)], c(30, 10))
  # A sum over the limit is capped, as sums are; one under it is the sum.
  expect_equal(out$exposures$total_screen[3], 24)
  expect_true(out$exposures$total_capped[3])
  expect_equal(
    out$exposures$total_screen[12],
    10 + prepared$exposures$st_game[12]
  )
  # A dedicated total is kept as recorded.
  expect_equal(out$exposures$total_screen[13], 28)
  expect_equal(
    out$exposures$st_watch[-c(3, 12)],
    prepared$exposures$st_watch[-c(3, 12)]
  )
  expect_equal(out$outcomes, prepared$outcomes)
  # Nothing over the limit: nothing changes.
  expect_false(run(prepared, over[0, ])$changed)
  expect_error(vary("implausible_retained", prepared), "needs `over_limit`")
  expect_error(
    run(prepared, structure(over, rows = 5L)),
    "not of this dataset"
  )
  clash <- over
  clash$row[1] <- 4L
  expect_error(run(prepared, clash), "has a value already")
})

test_that("an excluded weekday value stays excluded as the usual day", {
  prepared <- variant_prepared()
  prepared$exposures$st_watch_wd <- prepared$exposures$st_watch + 1
  prepared$exposures$st_game_wd <- prepared$exposures$st_game + 1
  prepared$exposures$st_watch[11:20] <- NA
  prepared$exposures$st_game[11:20] <- NA
  prepared$exposures$total_screen[11:20] <- NA
  # One child's weekday watching was over the limit, and was excluded.
  prepared$exposures$st_watch_wd[12] <- NA
  prepared$excluded <- tibble::tibble(
    st_watch_wd = seq_len(20) == 12
  )
  out <- vary("weekday_rows", prepared)
  expect_true(is.na(out$exposures$st_watch[12]))
  expect_equal(which(exposure_excluded(out, "st_watch")), 12L)
  # The total derived for that unit is excluded on the same row, and the
  # rest of screen use beside gaming with it.
  expect_true(is.na(out$exposures$total_screen[12]))
  expect_equal(which(exposure_excluded(out, "total_screen")), 12L)
  expect_equal(which(exposure_excluded(out, "other_game")), 12L)
  expect_false(any(exposure_excluded(out, "st_game")))
})

test_that("a total put back with another part missing is no longer excluded", {
  prepared <- variant_prepared()
  # Row 3: watching was over the limit and gaming is merely missing.
  prepared$exposures$st_watch[3] <- NA
  prepared$exposures$st_game[3] <- NA
  prepared$exposures$total_screen[3] <- NA
  prepared$exposures$total_capped <- FALSE
  prepared$excluded <- tibble::tibble(
    st_watch = seq_len(20) == 3,
    total_screen = seq_len(20) == 3
  )
  over <- structure(
    tibble::tibble(row = 3L, variable = "st_watch", value = 30),
    rows = 20L
  )
  registries <- variant_registries()
  out <- vary_prepared(
    prepared,
    "implausible_retained",
    registries$exposures,
    registries$outcomes,
    NULL,
    variant_settings(),
    over
  )
  expect_equal(out$exposures$st_watch[3], 30)
  # The total is still missing, for want of gaming, but nothing it is
  # built from is excluded any more: it is a gap to impute.
  expect_true(is.na(out$exposures$total_screen[3]))
  expect_false(any(exposure_excluded(out, "total_screen")))
  expect_false(any(exposure_excluded(out, "st_watch")))
})

test_that("continuous only marks every other row, with a value or not", {
  prepared <- variant_prepared()
  prepared$exposures$st_watch[2] <- NA
  out <- vary("continuous_exposure_only", prepared)
  expect_equal(which(exposure_excluded(out, "st_watch")), 1:10)
})
