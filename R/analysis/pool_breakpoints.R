#' One common breakpoint for each exposure and group of outcomes
#'
#' H3's piecewise model at stage 2 (DR-0016), for each exposure within a
#' specific outcome (L1) and within a family across its specific outcomes
#' (L0). A family with one specific outcome is that specific outcome, and
#' is not given a row of its own.
#'
#' - **The breakpoint** is the hour of the grid at which two joined lines
#'   fit best across the group's datasets, every unit keeping slopes of
#'   its own (`breakpoint_profile()`). Each unit counts once, however many
#'   outcome rows it gives, each specific outcome counts equally within a
#'   unit, and no dataset counts for more rows than the median dataset
#'   has: left to themselves, a very large dataset or a unit with many
#'   rows of one score decides the breakpoint alone, which the pooled
#'   slopes do not allow either.
#' - **Its interval** is from resampling datasets with replacement and
#'   finding the breakpoint again, and is given only where at least
#'   `min_interval` datasets contribute. It cannot be narrower than the
#'   grid's step, and is wide where there is no breakpoint to find.
#' - **The slopes** below and above each breakpoint of the grid, and the
#'   change between them, are pooled up the outcome tree exactly as the
#'   linear slopes are (`pool_tree()`), aligned and in SD per hour a day,
#'   and are read at the group's breakpoint. Their intervals take the
#'   breakpoint as known: in simulation they covered the truth a little
#'   too seldom where the breakpoint found was not the true one.
#' - **Whether the association departs from a straight line** is tested
#'   once, by a Davies-type bound: the largest of the pooled change's
#'   test statistics over the grid, with a p-value that allows for the
#'   breakpoint having been searched for (`davies_bound()`). It rejects
#'   for a smooth bend as readily as for a kink, so it is not evidence of
#'   a breakpoint by itself.
#' - **Whether a kink or a smooth bend fits better** is read from the
#'   units' fits (`bend_fits_better`): a quadratic has as many terms as
#'   two joined lines, and the two are compared on the same profile, the
#'   joined lines paying for the breakpoint. `criterion_gain` is how much
#'   better the two lines fit than a straight line, and
#'   `criterion_gain_bend` the same for the quadratic. A breakpoint is
#'   read as a location only where the test rejects, the lines fit
#'   better than the bend, and the breakpoint is not at an end of the
#'   grid (`at_grid_end`).
#' - **Whether the association changes from beneficial to harmful** is
#'   the two-lines test: where the pooled slope is positive below the
#'   breakpoint and negative above it, the claim holds only if each is
#'   distinguishable from zero, so its p-value is the larger of the two.
#'   Any other pair of slopes makes no such claim and has no p-value.
#'
#' A group needs `curve_min_datasets` datasets, as a pooled curve does,
#' counted in specific outcomes that at least `min_datasets` of them
#' measure, since only those are pooled.
#'
#' The correlation between two outcome rows' slopes in a unit is taken as
#' that of their linear slopes.
#'
#' @param fits Rows of `fit_stage1_breakpoints()` for every dataset.
#' @param outcome_registry The outcome registry.
#' @param correlations From `stage1_correlations()`, with `exposure`.
#' @param settings From `analysis_settings()`: the tree's settings and
#'   `curve_min_datasets`.
#' @param grid The breakpoints the units were fitted at.
#' @param seed The seed of the resampling.
#' @param min_interval The fewest datasets an interval is given for.
#' @param resamples The number of resamples.
#' @return One row per exposure and group (`tree_level` L0 or L1): the
#'   datasets and units, `breakpoint_hours` with `breakpoint_low`,
#'   `breakpoint_high` and `at_grid_end`, the pooled `below`, `above` and
#'   `change` at it with their intervals and degrees of freedom,
#'   `change_p` (the Davies bound) with `change_status`, `sign_change`
#'   (`beneficial to harmful`, `harmful to beneficial` or `none`) and
#'   `sign_change_p` with `sign_status`, the comparison with a smooth
#'   bend, and `status`.
pool_breakpoints <- function(
  fits,
  outcome_registry,
  correlations = NULL,
  settings = default_analysis_settings(),
  grid,
  seed = 1L,
  min_interval = 8L,
  resamples = 2000L
) {
  if (is.null(fits) || nrow(fits) == 0) {
    return(tibble::tibble())
  }
  if (is.null(settings$curve_min_datasets) || is.null(settings$min_datasets)) {
    stop(
      "pool_breakpoints(): `settings` needs `curve_min_datasets` and ",
      "`min_datasets`.",
      call. = FALSE
    )
  }
  fits <- fits[fits$status %in% "fitted", ]
  place <- tree_place(fits$outcome, outcome_registry)
  fits$node <- place$node
  fits$family <- place$family
  fits <- fits[is.na(place$left_out) & !is.na(fits$node), ]
  if (nrow(fits) == 0) {
    return(tibble::tibble())
  }
  # Only a specific outcome with the minimum number of datasets is pooled,
  # and only those inform a breakpoint.
  group_key <- paste(fits$exposure, fits$node, sep = "\r")
  k_node <- tapply(fits$dataset_id, group_key, dplyr::n_distinct)
  fits <- fits[k_node[group_key] >= settings$min_datasets, ]
  if (nrow(fits) == 0) {
    return(tibble::tibble())
  }
  # The slopes at one breakpoint of the grid, as stage 1 rows, pooled up
  # the tree. `above` is the slope below plus the change.
  slopes_at <- function(g, part) {
    pick <- function(name) {
      vapply(fits[[name]], function(values) values[g], numeric(1))
    }
    out <- fits[c("dataset_id", "unit", "exposure", "outcome")]
    out$estimate <- switch(
      part,
      below = pick("below"),
      change = pick("change"),
      above = pick("below") + pick("change")
    )
    out$se <- sqrt(switch(
      part,
      below = pick("v_below"),
      change = pick("v_change"),
      above = pick("v_below") + pick("v_change") + 2 * pick("v_both")
    ))
    out$status <- "fitted"
    out$effect_measure <- "sd_per_hour"
    out
  }
  pooled <- list()
  pooled_at <- function(g, part) {
    key <- paste(part, g)
    if (is.null(pooled[[key]])) {
      tree <- pool_tree(
        slopes_at(g, part),
        outcome_registry,
        correlations,
        settings
      )
      pooled[[key]] <<- tree[tree$level %in% c("L0", "L1"), ]
    }
    pooled[[key]]
  }
  row_of <- function(tree, group) {
    at <- tree$exposure %in%
      group$exposure &
      tree$level %in% group$tree_level &
      tree$family %in% group$family &
      (group$tree_level == "L0" | tree$node %in% group$node)
    tree[at, ][1, ]
  }
  nodes <- dplyr::distinct(fits[c("exposure", "family", "node")])
  several <- dplyr::summarise(
    nodes,
    nodes = dplyr::n(),
    .by = c("exposure", "family")
  )
  # A family of one specific outcome is that specific outcome.
  families <- several[several$nodes > 1, c("exposure", "family")]
  groups <- dplyr::bind_rows(
    dplyr::mutate(families, tree_level = "L0", node = NA_character_),
    dplyr::mutate(nodes, tree_level = "L1")
  )
  groups <- groups[order(groups$exposure, groups$family, groups$tree_level), ]
  out <- lapply(seq_len(nrow(groups)), function(i) {
    group <- groups[i, ]
    rows <- fits[
      fits$exposure == group$exposure &
        fits$family == group$family &
        (group$tree_level == "L0" | fits$node %in% group$node),
    ]
    k_datasets <- dplyr::n_distinct(rows$dataset_id)
    result <- function(status, ...) {
      values <- list(
        k_datasets = k_datasets,
        k_units = dplyr::n_distinct(rows$unit),
        k_slopes = nrow(rows),
        breakpoint_hours = NA_real_,
        breakpoint_low = NA_real_,
        breakpoint_high = NA_real_,
        at_grid_end = NA,
        below = NA_real_,
        below_ci_low = NA_real_,
        below_ci_high = NA_real_,
        below_df = NA_real_,
        above = NA_real_,
        above_ci_low = NA_real_,
        above_ci_high = NA_real_,
        above_df = NA_real_,
        change = NA_real_,
        change_ci_low = NA_real_,
        change_ci_high = NA_real_,
        change_df = NA_real_,
        change_p = NA_real_,
        change_status = NA_character_,
        sign_change = NA_character_,
        sign_change_p = NA_real_,
        sign_status = NA_character_,
        criterion_gain = NA_real_,
        criterion_gain_bend = NA_real_,
        bend_fits_better = NA,
        status = status
      )
      extra <- list(...)
      values[names(extra)] <- extra
      dplyr::bind_cols(group, tibble::as_tibble(values))
    }
    if (k_datasets < settings$curve_min_datasets) {
      return(result("insufficient data"))
    }
    profile <- breakpoint_profile(rows)
    total <- colSums(profile$lines)
    best <- which.min(total)
    interval <- c(NA_real_, NA_real_)
    if (k_datasets >= min_interval) {
      interval <- resample_breakpoint(
        profile$lines,
        grid,
        imputation_seed(seed, group$exposure, group$family, group$node),
        resamples
      )
    }
    # How much better than a straight line each fits, on the same profile.
    # Two joined lines and a quadratic have the same terms in each unit;
    # the lines also have the breakpoint.
    gain <- sum(profile$linear) - total[best]
    gain_bend <- sum(profile$linear) - sum(profile$quadratic)

    # The pooled change at every breakpoint of the grid, for the test.
    changes <- dplyr::bind_rows(lapply(seq_along(grid), function(g) {
      row_of(pooled_at(g, "change"), group)[
        c("estimate", "se", "df", "ci_low", "ci_high", "status")
      ]
    }))
    run <- changes$status %in% c("pooled", "too few studies to say")
    z <- sign(changes$estimate) *
      stats::qnorm(
        stats::pt(-abs(changes$estimate / changes$se), changes$df),
        lower.tail = FALSE
      )
    # The test is of the whole path: it is run where every breakpoint of
    # the grid was pooled.
    tested <- all(run) && all(is.finite(z))
    at_best <- changes[best, ]
    below <- row_of(pooled_at(best, "below"), group)
    above <- row_of(pooled_at(best, "above"), group)
    p_of <- function(row) {
      2 * stats::pt(-abs(row$estimate / row$se), row$df)
    }
    read <- !is.na(below$estimate) && !is.na(above$estimate)
    direction <- if (!read) {
      NA_character_
    } else if (below$estimate > 0 && above$estimate < 0) {
      "beneficial to harmful"
    } else if (below$estimate < 0 && above$estimate > 0) {
      "harmful to beneficial"
    } else {
      "none"
    }
    claimed <- direction %in% "beneficial to harmful"
    both <- below$status %in% "pooled" && above$status %in% "pooled"
    result(
      if (is.na(at_best$estimate)) "not estimated" else "fitted",
      breakpoint_hours = grid[best],
      breakpoint_low = interval[1],
      breakpoint_high = interval[2],
      at_grid_end = best %in% c(1L, length(grid)),
      below = below$estimate,
      below_ci_low = below$ci_low,
      below_ci_high = below$ci_high,
      below_df = below$df,
      above = above$estimate,
      above_ci_low = above$ci_low,
      above_ci_high = above$ci_high,
      above_df = above$df,
      change = at_best$estimate,
      change_ci_low = at_best$ci_low,
      change_ci_high = at_best$ci_high,
      change_df = at_best$df,
      change_p = if (tested) davies_bound(z) else NA_real_,
      change_status = dplyr::case_when(
        !tested ~ "not estimated",
        all(changes$status %in% "pooled") ~ "pooled",
        .default = "too few studies to say"
      ),
      sign_change = direction,
      sign_change_p = if (claimed) max(p_of(below), p_of(above)) else NA_real_,
      sign_status = dplyr::case_when(
        !read ~ "not estimated",
        !claimed ~ "no change from beneficial to harmful to test",
        both ~ "pooled",
        .default = "too few studies to say"
      ),
      criterion_gain = gain,
      criterion_gain_bend = gain_bend,
      # The lines pay for the breakpoint: two units of the criterion.
      bend_fits_better = gain_bend > gain - 2
    )
  })
  dplyr::relocate(
    dplyr::bind_rows(out),
    "exposure",
    "tree_level",
    "family",
    "node"
  )
}

#' Each dataset's profile over the grid of breakpoints
#'
#' A unit's criterion is averaged over its outcome rows within a specific
#' outcome and then over its specific outcomes, so a unit counts once,
#' with its own number of rows, whatever it measured. A dataset's profile
#' is the sum over its units, scaled down where the dataset has more rows
#' than the median dataset of the group, so that none counts for more
#' than that.
#'
#' @param rows Fitted rows of `fit_stage1_breakpoints()` for one group,
#'   with `node`.
#' @return A list: `lines`, a matrix with one row per dataset and one
#'   column per breakpoint; and `linear` and `quadratic`, each dataset's
#'   criterion for a straight line and for a quadratic, on the same
#'   footing.
breakpoint_profile <- function(rows) {
  values <- cbind(
    do.call(rbind, rows$criterion),
    rows$criterion_linear,
    rows$criterion_quadratic,
    rows$n
  )
  average <- function(values, by) {
    sums <- rowsum(values, by, reorder = FALSE)
    sums / as.numeric(table(factor(by, levels = unique(by))))
  }
  by_node <- average(values, paste(rows$unit, rows$node, sep = "\r"))
  unit_of_node <- rows$unit[match(
    rownames(by_node),
    paste(rows$unit, rows$node, sep = "\r")
  )]
  by_unit <- average(by_node, unit_of_node)
  dataset_of_unit <- rows$dataset_id[match(rownames(by_unit), rows$unit)]
  by_dataset <- rowsum(by_unit, dataset_of_unit, reorder = FALSE)
  size <- by_dataset[, ncol(by_dataset)]
  scale <- pmin(1, stats::median(size) / size)
  by_dataset <- by_dataset * scale
  k <- ncol(by_dataset) - 3
  list(
    lines = by_dataset[, seq_len(k), drop = FALSE],
    linear = by_dataset[, k + 1],
    quadratic = by_dataset[, k + 2]
  )
}

#' An upper bound on the p-value of the largest of a path of statistics
#'
#' Davies' bound (1987) for a test whose nuisance parameter, here the
#' breakpoint, is present only under the alternative: the chance that the
#' largest absolute value of a standard normal path exceeds `M` is at most
#' the chance at one point plus a term for how far the path travels,
#' `V * exp(-M^2 / 2) / sqrt(8 * pi)` on each side, where `V` is the
#' path's total variation over the grid.
#'
#' @param z The test statistics along the grid, as standard normal
#'   deviates.
#' @return The two-sided bound, at most 1.
davies_bound <- function(z) {
  if (length(z) == 0 || !all(is.finite(z))) {
    return(NA_real_)
  }
  largest <- max(abs(z))
  travelled <- sum(abs(diff(z)))
  min(
    1,
    2 *
      (stats::pnorm(-largest) +
        travelled * exp(-largest^2 / 2) / sqrt(8 * pi))
  )
}

#' The breakpoint's interval from resampling datasets
#'
#' @param criteria A matrix of summed criteria, one row per dataset and
#'   one column per breakpoint of the grid.
#' @param grid The breakpoints, in hours.
#' @param seed An integer seed.
#' @param resamples The number of resamples.
#' @return The 2.5th and 97.5th percentiles of the breakpoint found in
#'   each resample of the datasets.
resample_breakpoint <- function(criteria, grid, seed, resamples = 2000L) {
  k <- nrow(criteria)
  found <- withr::with_seed(seed, {
    vapply(
      seq_len(resamples),
      function(i) {
        grid[which.min(colSums(criteria[
          sample.int(k, k, TRUE),
          ,
          drop = FALSE
        ]))]
      },
      numeric(1)
    )
  })
  unname(stats::quantile(found, c(0.025, 0.975), type = 1))
}

#' The breakpoint tests as rows of the results table
#'
#' @param breakpoints Rows of `pool_breakpoints()`.
#' @return For `breakpoints`, one row per group: the test that the
#'   association departs from a straight line, with the change in slope
#'   at the breakpoint. For `sign_change`, one row per group: the
#'   two-lines test, with a p-value only where the pooled slope is
#'   positive below the breakpoint and negative above it.
breakpoint_tests <- function(breakpoints) {
  if (is.null(breakpoints) || nrow(breakpoints) == 0) {
    return(tibble::tibble())
  }
  common <- tibble::tibble(
    exposure = breakpoints$exposure,
    level = breakpoints$tree_level,
    family = breakpoints$family,
    node = breakpoints$node,
    moderator = "hours",
    k_datasets = breakpoints$k_datasets,
    k_units = breakpoints$k_units
  )
  fitted <- breakpoints$status %in% "fitted"
  slope <- dplyr::mutate(
    common,
    model_name = "breakpoints",
    term = "departs from a straight line",
    effect_measure = "sd_per_hour_difference",
    estimate = breakpoints$change,
    ci_low = breakpoints$change_ci_low,
    ci_high = breakpoints$change_ci_high,
    df = breakpoints$change_df,
    p_test = ifelse(
      breakpoints$change_status %in% c("pooled", "too few studies to say"),
      breakpoints$change_p,
      NA_real_
    ),
    status = ifelse(fitted, breakpoints$change_status, breakpoints$status)
  )
  sign <- dplyr::mutate(
    common,
    model_name = "sign_change",
    term = "changes from beneficial to harmful at the breakpoint",
    effect_measure = NA_character_,
    estimate = NA_real_,
    ci_low = NA_real_,
    ci_high = NA_real_,
    df = NA_real_,
    p_test = ifelse(
      breakpoints$sign_status %in% c("pooled", "too few studies to say"),
      breakpoints$sign_change_p,
      NA_real_
    ),
    status = ifelse(fitted, breakpoints$sign_status, breakpoints$status)
  )
  dplyr::relocate(dplyr::bind_rows(slope, sign), "model_name")
}
