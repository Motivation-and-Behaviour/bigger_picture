#' Pool each pair of content classes' differences up the outcome tree
#'
#' The differences between two classes' slopes are pooled exactly as
#' slopes are (`pool_tree()`), each pair on its own (DR-0021). The
#' correlation between two outcome rows' differences in one unit is taken
#' as that of the first class's slopes, since none is estimated for a
#' difference.
#'
#' The pooled pairs are reported with their intervals and are not
#' confirmatory tests: the hypothesis is tested once for each family, by
#' `test_class_contrasts()`.
#'
#' @param estimates Rows of `fit_stage1_contrast()`, combined over
#'   imputations.
#' @param outcome_registry The outcome registry.
#' @param correlations From `stage1_correlations()`, with `exposure`.
#' @param settings From `analysis_settings()`.
#' @return The rows of `pool_tree()`, `exposure` naming the pair, with
#'   `exposure_first` and `exposure_second`.
pool_class_contrasts <- function(
  estimates,
  outcome_registry,
  correlations = NULL,
  settings = default_analysis_settings()
) {
  if (is.null(estimates) || nrow(estimates) == 0) {
    return(tibble::tibble())
  }
  pairs <- dplyr::distinct(
    estimates[c("exposure", "exposure_first", "exposure_second")]
  )
  out <- pool_tree(
    estimates,
    outcome_registry,
    contrast_correlations(pairs, correlations),
    settings
  )
  if (nrow(out) == 0) {
    return(out)
  }
  at <- match(out$exposure, pairs$exposure)
  out$exposure_first <- pairs$exposure_first[at]
  out$exposure_second <- pairs$exposure_second[at]
  dplyr::relocate(out, "exposure_first", "exposure_second", .after = "exposure")
}

# The first class's correlations under each pair's name.
contrast_correlations <- function(pairs, correlations) {
  if (is.null(correlations) || !"exposure" %in% names(correlations)) {
    return(correlations)
  }
  dplyr::bind_rows(lapply(seq_len(nrow(pairs)), function(i) {
    own <- correlations[correlations$exposure %in% pairs$exposure_first[i], ]
    own$exposure <- rep(pairs$exposure[i], nrow(own))
    own
  }))
}

#' Whether content type moderates the association, for each family
#'
#' H2's test (DR-0021): for each family, one robust small-sample test that
#' the pooled differences from the reference class are all zero. A pooled
#' difference is the family's (`pool_tree_family()`): the plain average of
#' the pair's specific outcomes, each pooled from at least the minimum
#' number of datasets. The test is built on the same model, so it tests
#' the differences that are reported:
#'
#' - each pair's slopes of each specific outcome are pooled as a group of
#'   the tree is (`pool_tree_group()`), and a group that does not pool is
#'   left out, as it is from the family's estimate;
#' - the slopes are then refitted with one mean per pair and specific
#'   outcome and each group's own working covariance;
#' - the pairs' averages over their specific outcomes are tested zero
#'   together, with the jackknife form of the robust variance clustered on
#'   dataset, as a family's estimate is (DR-0014). The test therefore
#'   holds whatever the dependence among a dataset's differences, across
#'   pairs that share the reference class and across outcome rows.
#'
#' The reference is `reference` where the family has a pooled difference
#' from it, and otherwise the first of `classes` that has one.
#'
#' @param estimates Rows of `fit_stage1_contrast()`, combined over
#'   imputations.
#' @param outcome_registry The outcome registry.
#' @param correlations From `stage1_correlations()`, with `exposure`.
#' @param settings From `analysis_settings()`.
#' @param classes The content classes, in the order they are tried as the
#'   reference after `reference`.
#' @param reference The reference class.
#' @param model_name The model the tests belong to.
#' @return One row per family with a difference from a reference class, in
#'   the columns of a test of the results table (`moderator_tests()`):
#'   `exposure` is the reference class, `term` names the classes compared
#'   with it, `p_test` and `df` are the test's, and `k_datasets` and
#'   `k_units` count what the compared differences rest on.
test_class_contrasts <- function(
  estimates,
  outcome_registry,
  correlations = NULL,
  settings = default_analysis_settings(),
  classes,
  reference = classes[1],
  model_name = "tier2_content_contrast"
) {
  if (is.null(estimates) || nrow(estimates) == 0) {
    return(tibble::tibble())
  }
  classes <- union(reference, classes)
  effects <- tree_effects(estimates, outcome_registry, settings)
  effects <- effects[effects$pools, ]
  if (nrow(effects) == 0) {
    return(tibble::tibble())
  }
  effects <- effects[
    order(effects$family, effects$exposure, effects$node, effects$unit),
  ]
  tests <- lapply(split(effects, effects$family), function(rows) {
    # Each pair's specific outcomes, pooled as groups of the tree are.
    rows$cell <- paste(rows$exposure, rows$node, sep = "\r")
    groups <- lapply(split(rows, rows$cell), function(cell) {
      own <- correlations
      if ("exposure" %in% names(own)) {
        own <- own[own$exposure %in% cell$exposure_first[1], ]
      }
      pool_tree_group(cell, own, settings)
    })
    pooled <- names(groups)[vapply(
      groups,
      function(group) !is.null(group$M) && !is.na(group$row$estimate),
      logical(1)
    )]
    used <- rows[rows$cell %in% pooled, ]
    # The reference: the first class with a pooled difference from it.
    has <- function(class) {
      any(used$exposure_first %in% class | used$exposure_second %in% class)
    }
    with_pooled <- classes[vapply(classes, has, logical(1))]
    chosen <- if (length(with_pooled) > 0) with_pooled[1] else classes[1]
    used <- used[
      used$exposure_first %in% chosen | used$exposure_second %in% chosen,
    ]
    pairs <- unique(used$exposure)
    others <- setdiff(union(used$exposure_first, used$exposure_second), chosen)
    result <- function(status, p = NA_real_, df = NA_real_) {
      tibble::tibble(
        model_name = model_name,
        exposure = chosen,
        level = "L0",
        family = rows$family[1],
        node = NA_character_,
        moderator = "content_class",
        term = if (length(others) == 0) {
          NA_character_
        } else {
          paste(
            "no difference from",
            paste(classes[classes %in% others], collapse = ", ")
          )
        },
        effect_measure = "sd_per_hour_difference",
        k_datasets = dplyr::n_distinct(used$dataset_id),
        k_units = dplyr::n_distinct(used$unit),
        df = df,
        p_test = p,
        status = status
      )
    }
    if (length(pairs) == 0) {
      return(result("insufficient data"))
    }
    cells <- unique(used$cell)
    blocks <- lapply(cells, function(cell) used[used$cell == cell, ])
    sizes <- vapply(blocks, nrow, integer(1))
    working <- matrix(0, sum(sizes), sum(sizes))
    end <- cumsum(sizes)
    for (b in seq_along(cells)) {
      keys <- paste(blocks[[b]]$unit, blocks[[b]]$outcome, sep = "\r")
      if (!identical(keys, groups[[cells[b]]]$keys)) {
        stop(
          "test_class_contrasts(): a group's rows are not in the order ",
          "it was fitted on.",
          call. = FALSE
        )
      }
      at <- seq(end[b] - sizes[b] + 1, end[b])
      working[at, at] <- groups[[cells[b]]]$M
    }
    data <- dplyr::bind_rows(blocks)
    data$cell <- factor(data$cell, levels = cells)
    fit <- tryCatch(
      metafor::rma.mv(
        estimate,
        working,
        mods = if (length(cells) > 1) ~ 0 + cell else ~1,
        data = data,
        method = "FE",
        test = "t"
      ),
      error = function(e) conditionMessage(e)
    )
    if (is.character(fit)) {
      return(result(paste("model failed:", fit)))
    }
    # One constraint per pair: the plain average of its specific outcomes.
    pair_of <- vapply(
      blocks,
      function(block) block$exposure[1],
      character(1)
    )
    constraints <- t(vapply(
      pairs,
      function(pair) (pair_of == pair) / sum(pair_of == pair),
      numeric(length(cells))
    ))
    if (length(cells) == 1) {
      constraints <- matrix(1, 1, 1)
    }
    test <- tryCatch(
      clubSandwich::Wald_test(
        fit,
        constraints = constraints,
        vcov = "CR3",
        cluster = data$dataset_id,
        test = "HTZ"
      ),
      error = function(e) conditionMessage(e)
    )
    if (is.character(test)) {
      return(result("could not be tested"))
    }
    if (is.na(test$p_val[1]) || is.na(test$df_denom[1])) {
      return(result("could not be tested"))
    }
    result(
      if (test$df_denom[1] < settings$min_robust_df) {
        "too few studies to say"
      } else {
        "pooled"
      },
      p = test$p_val[1],
      df = test$df_denom[1]
    )
  })
  dplyr::bind_rows(tests)
}
