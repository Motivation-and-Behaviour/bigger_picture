# Breakpoints and the two-lines test: known-answer tests on simulated
# units whose shape is set by construction.

skip_unless_engine_needed()
skip_if_not_installed("fixest")
skip_if_not_installed("metafor")
skip_if_not_installed("clubSandwich")

break_grid <- bp_breakpoint_grid()
break_registry <- function() {
  list(
    rows = tibble::tibble(
      variable_name = c("score", "calm"),
      score_type = "continuous",
      direction = "higher_better",
      node = c("mood", "calm"),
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
# The settings the pipeline hands the pooling, and no others.
break_settings <- function() {
  settings <- analysis_settings()
  c(settings[bp_tree_settings()], settings["curve_min_datasets"])
}
break_rows <- function(n, truth, seed) {
  set.seed(seed)
  x <- pmin(stats::rgamma(n, shape = 2, scale = 1.2), 10)
  data.frame(
    x = x,
    y = truth(x) + stats::rnorm(n),
    age = stats::runif(n, 8, 12),
    sex = sample(c("Female", "Male"), n, replace = TRUE),
    weight = NA_real_,
    cluster = NA_character_,
    family = NA_character_,
    stringsAsFactors = FALSE
  )
}
# The units of `k` datasets, two each, on one outcome row.
break_fits <- function(k, truth, n = 3000, seed = 1, outcome = "score") {
  dplyr::bind_rows(lapply(seq_len(2 * k), function(i) {
    fit <- fit_breakpoint_unit(
      break_rows(n, truth, seed = 100 * seed + i),
      break_grid
    )
    fit$dataset_id <- sprintf("d%02d", (i + 1) %/% 2)
    fit$unit <- paste0("u", i)
    fit$exposure <- "st_watch"
    fit$outcome <- outcome
    fit
  }))
}
flat <- function(x) 0 * x
straight <- function(x) -0.05 * x
# No association up to two hours, then 0.15 SD lower per hour.
kinked <- function(x) -0.15 * pmax(x - 2, 0)
# Better up to two hours, then worse.
peaked <- function(x) 0.15 * pmin(x, 2) - 0.15 * pmax(x - 2, 0)

test_that("a unit's joined lines are fitted at every breakpoint", {
  rows <- break_rows(3000, kinked, seed = 1)
  fit <- fit_breakpoint_unit(rows, break_grid)
  expect_equal(fit$status, "fitted")
  expect_length(fit$below[[1]], length(break_grid))
  expect_length(fit$criterion[[1]], length(break_grid))
  # Two lines never fit worse than one.
  expect_lt(min(fit$criterion[[1]]), fit$criterion_linear)
  at_two <- which(break_grid == 2)
  expect_lt(
    abs(fit$change[[1]][at_two] + 0.15),
    3 * sqrt(fit$v_change[[1]][at_two])
  )
  # The same as the model fitted by hand at one breakpoint.
  rows$above <- pmax(rows$x - 3, 0)
  by_hand <- fixest::feols(
    y ~ x + above + splines::ns(age, 2) + sex,
    rows,
    vcov = "hetero"
  )
  at_three <- which(break_grid == 3)
  expect_equal(fit$below[[1]][at_three], unname(stats::coef(by_hand)["x"]))
  expect_equal(fit$change[[1]][at_three], unname(stats::coef(by_hand)["above"]))
  expect_equal(
    fit$v_both[[1]][at_three],
    stats::vcov(by_hand)["x", "above"]
  )
  expect_equal(
    fit$criterion[[1]][at_three],
    3000 * log(mean(stats::residuals(by_hand)^2))
  )
  # The curve's rules decide which units are fitted.
  small <- fit_breakpoint_unit(break_rows(20, kinked, seed = 3), break_grid)
  expect_equal(small$status, "fewer rows than the minimum unit size")
  expect_null(small$below[[1]])
  short <- rows[rows$x <= 3.5, ]
  expect_equal(
    fit_breakpoint_unit(short, break_grid)$status,
    "too few rows in a stretch between knots for a curve"
  )
  # An item that stops at the last breakpoint has nothing above it.
  capped <- rows
  capped$x <- pmin(capped$x, 4.5)
  expect_equal(
    fit_breakpoint_unit(capped, break_grid)$status,
    "too few rows above the last breakpoint"
  )
  # A quadratic is fitted beside the lines, and fits no worse than a line.
  expect_lte(fit$criterion_quadratic, fit$criterion_linear)
})

test_that("the bound allows for the breakpoint having been searched for", {
  # One statistic: the usual two-sided p-value.
  expect_equal(davies_bound(2.5), 2 * stats::pnorm(-2.5))
  # A path that travels has a larger p-value than its largest point, and
  # one that does not move has the same.
  expect_equal(davies_bound(rep(2.5, 9)), 2 * stats::pnorm(-2.5))
  expect_gt(davies_bound(c(0, 1, 2.5, 1, 0)), 2 * stats::pnorm(-2.5))
  expect_equal(davies_bound(c(0.1, -0.2, 0.3)), 1)
  expect_equal(davies_bound(c(-3, -1)), davies_bound(c(3, 1)))
})

test_that("resampling datasets gives the breakpoint's interval", {
  # Every dataset agrees on two hours.
  agreed <- matrix(
    rep(abs(break_grid - 2), each = 10),
    nrow = 10,
    dimnames = list(paste0("d", 1:10), NULL)
  )
  expect_equal(resample_breakpoint(agreed, break_grid, 1L, 200L), c(2, 2))
  # Half say two hours and half say four: the interval spans both.
  split <- agreed
  split[6:10, ] <- rep(abs(break_grid - 4), each = 5)
  expect_equal(resample_breakpoint(split, break_grid, 1L, 500L), c(2, 4))
  expect_equal(
    resample_breakpoint(split, break_grid, 7L, 100L),
    resample_breakpoint(split, break_grid, 7L, 100L)
  )
})

# A smooth bend with no kink.
bent <- function(x) -0.012 * x^2
family_row <- function(out) out[out$tree_level == "L1", ]

test_that("a common breakpoint is found, with its interval and tests", {
  settings <- break_settings()
  fits <- break_fits(10, kinked)
  out <- pool_breakpoints(
    fits,
    break_registry(),
    NULL,
    settings,
    break_grid,
    resamples = 300L
  )
  # A family of one specific outcome is that specific outcome: one row.
  expect_equal(out$tree_level, "L1")
  expect_equal(out$k_datasets, 10L)
  expect_equal(out$k_units, 20L)
  expect_equal(out$breakpoint_hours, 2, tolerance = 0.5)
  expect_false(out$at_grid_end)
  expect_lte(out$breakpoint_low, 2)
  expect_gte(out$breakpoint_high, 2)
  expect_equal(out$change, -0.15, tolerance = 0.05, scale = 1)
  expect_equal(out$above, -0.15, tolerance = 0.05, scale = 1)
  expect_equal(out$below, 0, tolerance = 0.05, scale = 1)
  expect_lt(out$change_p, 0.001)
  expect_equal(out$change_status, "pooled")
  expect_equal(out$status, "fitted")
  # A kink is fitted better by two lines than by a smooth bend.
  expect_false(out$bend_fits_better)
  expect_gt(out$criterion_gain, out$criterion_gain_bend)

  # A smooth bend departs from a straight line too, and is told apart by
  # how it fits.
  bend <- pool_breakpoints(
    break_fits(10, bent, seed = 4),
    break_registry(),
    NULL,
    settings,
    break_grid,
    resamples = 100L
  )
  expect_lt(bend$change_p, 0.05)
  expect_true(bend$bend_fits_better)

  # A straight line has no change of slope to find, and makes no claim of
  # a change of sign.
  line <- pool_breakpoints(
    break_fits(10, straight, seed = 2),
    break_registry(),
    NULL,
    settings,
    break_grid,
    resamples = 100L
  )
  expect_gt(line$change_p, 0.05)
  expect_equal(line$sign_change, "none")
  expect_equal(line$sign_status, "no change from beneficial to harmful to test")
  expect_true(is.na(line$sign_change_p))

  # A rise then a fall: the two-lines test finds the change of sign.
  peak <- pool_breakpoints(
    break_fits(10, peaked, seed = 3),
    break_registry(),
    NULL,
    settings,
    break_grid,
    resamples = 100L
  )
  expect_equal(peak$breakpoint_hours, 2, tolerance = 0.5)
  expect_gt(peak$below, 0)
  expect_lt(peak$above, 0)
  expect_equal(peak$sign_change, "beneficial to harmful")
  expect_equal(peak$sign_status, "pooled")
  expect_lt(peak$sign_change_p, 0.001)
  # The other way round is not the registered claim, and is not tested.
  trough_fits <- break_fits(10, function(x) -peaked(x), seed = 3)
  trough <- pool_breakpoints(
    trough_fits,
    break_registry(),
    NULL,
    settings,
    break_grid,
    resamples = 100L
  )
  expect_equal(trough$sign_change, "harmful to beneficial")
  expect_true(is.na(trough$sign_change_p))
  # On a row where higher is worse, a fall then a rise is the claim.
  worse <- break_registry()
  worse$rows$direction <- "higher_worse"
  flipped <- pool_breakpoints(
    trough_fits,
    worse,
    NULL,
    settings,
    break_grid,
    resamples = 100L
  )
  expect_equal(flipped$sign_change, "beneficial to harmful")
  expect_equal(flipped$below, -trough$below)

  # Fewer than eight datasets: a breakpoint, and no interval. Fewer than
  # five: nothing.
  six <- pool_breakpoints(
    fits[fits$dataset_id %in% sprintf("d%02d", 1:6), ],
    break_registry(),
    NULL,
    settings,
    break_grid
  )
  expect_false(is.na(six$breakpoint_hours))
  expect_true(is.na(six$breakpoint_low))
  four <- pool_breakpoints(
    fits[fits$dataset_id %in% sprintf("d%02d", 1:4), ],
    break_registry(),
    NULL,
    settings,
    break_grid
  )
  expect_equal(four$status, "insufficient data")
  expect_true(is.na(four$breakpoint_hours))
  expect_equal(
    nrow(pool_breakpoints(NULL, break_registry(), grid = break_grid)),
    0
  )
  expect_error(
    pool_breakpoints(fits, break_registry(), NULL, list(), break_grid),
    "curve_min_datasets"
  )

  tests <- breakpoint_tests(dplyr::bind_rows(out, line, peak, four))
  expect_equal(nrow(tests), 8)
  slope <- tests[tests$model_name == "breakpoints", ]
  expect_equal(
    slope$status,
    c("pooled", "pooled", "pooled", "insufficient data")
  )
  expect_equal(slope$p_test[1], out$change_p)
  expect_equal(unique(slope$term), "departs from a straight line")
  expect_true(is.na(slope$p_test[4]))
  sign <- tests[tests$model_name == "sign_change", ]
  # Only a change from beneficial to harmful is a test.
  expect_equal(is.na(sign$p_test[2:4]), c(TRUE, FALSE, TRUE))
  expect_true(all(is.na(sign$df)))
  expect_equal(nrow(breakpoint_tests(NULL)), 0)
})

test_that("no dataset, unit or outcome row decides the breakpoint alone", {
  settings <- break_settings()
  # Nine datasets with a kink at two hours and one, fifty times the size,
  # with a kink at four.
  small <- break_fits(9, kinked, n = 1000)
  late <- function(x) -0.15 * pmax(x - 4, 0)
  large <- dplyr::bind_rows(lapply(1:2, function(i) {
    fit <- fit_breakpoint_unit(
      break_rows(50000, late, seed = 900 + i),
      break_grid
    )
    fit$dataset_id <- "d99"
    fit$unit <- paste0("big", i)
    fit$exposure <- "st_watch"
    fit$outcome <- "score"
    fit
  }))
  both <- dplyr::bind_rows(small, large)
  out <- pool_breakpoints(both, break_registry(), NULL, settings, break_grid)
  expect_lte(out$breakpoint_hours, 2.5)
  # Unscaled, the large dataset's kink would be the group's.
  raw <- colSums(rowsum(do.call(rbind, both$criterion), both$dataset_id))
  expect_equal(break_grid[which.min(raw)], 4, tolerance = 0.5)
  profile <- breakpoint_profile(dplyr::mutate(both, node = "mood"))
  expect_equal(dim(profile$lines), c(10L, length(break_grid)))

  # A unit that gives the same score twelve times counts as it did once.
  once <- dplyr::mutate(small, node = "mood")
  many <- dplyr::bind_rows(
    once,
    dplyr::bind_rows(rep(list(once[once$dataset_id == "d01", ]), 11))
  )
  expect_equal(breakpoint_profile(many)$lines, breakpoint_profile(once)$lines)

  # A specific outcome too few datasets measure is not pooled, and does
  # not inform the family's breakpoint or its counts.
  stray <- dplyr::mutate(large, outcome = "calm")
  with_stray <- pool_breakpoints(
    dplyr::bind_rows(small, stray),
    break_registry(),
    NULL,
    settings,
    break_grid
  )
  expect_equal(with_stray$tree_level, "L1")
  expect_equal(with_stray$node, "mood")
  expect_equal(with_stray$k_datasets, 9L)

  # A family of two specific outcomes has a row of its own.
  two <- dplyr::bind_rows(
    small,
    dplyr::mutate(
      break_fits(9, kinked, n = 1000, seed = 5),
      outcome = "calm",
      unit = paste0(.data$unit, "b")
    )
  )
  family <- pool_breakpoints(two, break_registry(), NULL, settings, break_grid)
  expect_equal(family$tree_level, c("L0", "L1", "L1"))
  expect_equal(family$breakpoint_hours[1], 2, tolerance = 0.5)
  expect_equal(family$k_datasets[1], 9L)
})
