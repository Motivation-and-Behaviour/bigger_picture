#' Stage 1 for a contrast between two content classes
#'
#' H2 asks whether content type moderates the association (DR-0021). For
#' each pair of content classes a unit measures on the same children, one
#' model holds both classes, and the estimand is the first class's slope
#' less the second's, each adjusted for the other.
#'
#' The model is the stage 1 unit model (`fit_stage1_unit()`) with the two
#' classes entered as the first class and the sum of the two. The
#' coefficient on the first class is then exactly the difference between
#' the two classes' slopes, with its standard error from that one model:
#' `b1 * x1 + b2 * x2` is `(b1 - b2) * x1 + b2 * (x1 + x2)`. Rows,
#' covariates, weights and clusters are those of the first tier.
#'
#' A difference is estimated only where each of the two slopes would be
#' fitted on its own: the model is checked with each class in the first
#' place, so that the minimum rows where an exposure varies (DR-0022)
#' apply to both, and a pair that fails for the second class says so.
#'
#' With `imputation`, a class missing from a row is imputed within the
#' model, as the rest of screen use is in the adjusted models
#' (`impute_cell_exposure()`): whichever class has gaps is imputed given
#' the other, the outcome and the covariates. A row whose value of either
#' class is excluded is left out.
#'
#' @param prepared Output of `prepare_analysis_data()` for one dataset.
#' @param cells A tibble of `exposure` and `outcome` rows; the pairs are
#'   those of its exposures, in its order.
#' @param outcome_registry The outcome registry.
#' @param dataschema The dataschema, for the level order of ordinal rows.
#' @param settings From `analysis_settings()`.
#' @param imputation NULL, or a list of `index` and `seed`, as
#'   `fit_stage1()` takes.
#' @return A tibble shaped like `fit_stage1()`'s, one row per unit, pair
#'   and outcome row that has data: `exposure` is the pair
#'   (`contrast_label()`), with `exposure_first` and `exposure_second`,
#'   and `estimate` the first slope less the second. NULL when the dataset
#'   is not included or holds no pair.
fit_stage1_contrast <- function(
  prepared,
  cells,
  outcome_registry,
  dataschema,
  settings = default_analysis_settings(),
  imputation = NULL
) {
  if (is.null(prepared) || nrow(prepared$base) == 0) {
    return(NULL)
  }
  base <- prepared$base
  cells <- cells[
    cells$exposure %in%
      names(prepared$exposures) &
      cells$outcome %in% names(prepared$outcomes),
  ]
  classes <- unique(cells$exposure)
  if (length(classes) < 2) {
    return(NULL)
  }
  pairs <- utils::combn(classes, 2, simplify = FALSE)
  registry <- outcome_registry$rows
  frame <- stage1_frame(base)
  unit_rows <- split(seq_len(nrow(frame)), frame$unit)
  other_waves <- lapply(
    stats::setNames(classes, classes),
    function(class) {
      if (is.null(imputation)) {
        return(NULL)
      }
      stage1_other_waves(prepared$exposures[[class]], base$participant_id)
    }
  )

  results <- list()
  for (pair in pairs) {
    first <- prepared$exposures[[pair[1]]]
    second <- prepared$exposures[[pair[2]]]
    excluded <- exposure_excluded(prepared, pair[1]) |
      exposure_excluded(prepared, pair[2])
    outcomes <- intersect(
      cells$outcome[cells$exposure == pair[1]],
      cells$outcome[cells$exposure == pair[2]]
    )
    for (outcome in outcomes) {
      score_type <- registry$score_type[match(outcome, registry$variable_name)]
      model <- stage1_model_type(
        score_type,
        schema_level_count(outcome, dataschema)
      )
      y <- if (model == "linear" && outcome %in% names(prepared$outcomes_z)) {
        prepared$outcomes_z[[outcome]]
      } else if (model == "linear") {
        standardise_within(
          prepared$outcomes[[outcome]],
          base$unit,
          settings$min_unit_rows
        )
      } else {
        prepared$outcomes[[outcome]]
      }
      for (unit in names(unit_rows)) {
        index <- unit_rows[[unit]]
        index <- index[!is.na(y[index])]
        n_excluded <- sum(excluded[index])
        index <- index[!excluded[index]]
        if (is.null(imputation)) {
          index <- index[!is.na(first[index]) & !is.na(second[index])]
        }
        # The unit must measure both classes on some of the same children.
        if (
          length(index) == 0 ||
            !any(!is.na(first[index]) & !is.na(second[index]))
        ) {
          next
        }
        data <- frame[index, ]
        data$y <- y[index]
        data$x <- first[index]
        data$other <- second[index]
        recorded <- list(!is.na(data$x), !is.na(data$other))
        n_imputed <- NA_integer_
        failed <- NA_character_
        if (!is.null(imputation)) {
          data$x_other_waves <- other_waves[[pair[1]]][index]
          if (stage1_may_impute(data, model, settings)) {
            filled <- impute_cell_exposure(
              data,
              imputation_seed(
                imputation$seed,
                base$dataset_id[1],
                unit,
                pair[1],
                pair[2],
                outcome,
                "contrast",
                imputation$index
              ),
              settings
            )
            # Rows where either class was missing and is now filled.
            n_imputed <- sum(
              (is.na(data$x) | is.na(data$other)) &
                !is.na(filled$x) &
                !is.na(filled$other)
            )
            failed <- attr(filled, "failed") %||% NA_character_
            data <- filled
          } else {
            n_imputed <- 0L
          }
        }
        keep <- !is.na(data$x) & !is.na(data$other)
        data <- data[keep, ]
        recorded <- lapply(recorded, function(rows) rows[keep])
        fit <- contrast_unit(data, recorded, model, settings)
        fit$n_no_other <- NA_integer_
        fit$n_other_inconsistent <- NA_integer_
        fit$n_exposure_imputed <- n_imputed
        fit$n_exposure_excluded <- n_excluded
        fit$exposure_imputation_failed <- failed
        fit$unit <- unit
        fit$exposure <- contrast_label(pair[1], pair[2])
        fit$exposure_first <- pair[1]
        fit$exposure_second <- pair[2]
        fit$outcome <- outcome
        fit$score_type <- score_type
        results[[length(results) + 1]] <- fit
      }
    }
  }
  out <- dplyr::bind_rows(results)
  if (nrow(out) == 0) {
    return(NULL)
  }
  units <- dplyr::distinct(base[c("unit", "dataset_id", "wave", "country")])
  out <- dplyr::left_join(out, units, by = "unit")
  dplyr::relocate(
    out,
    "dataset_id",
    "unit",
    "wave",
    "country",
    "exposure",
    "exposure_first",
    "exposure_second",
    "outcome",
    "score_type"
  )
}

#' The name of a pair of content classes
#'
#' @param first,second The two classes' rows.
#' @return `"<first> - <second>"`: the first slope less the second.
contrast_label <- function(first, second) {
  paste(first, second, sep = " - ")
}

# One unit's contrast: `data` has the first class in `x` and the second in
# `other`, both known on every row, and `recorded` says where each was
# recorded and not imputed. The model is fitted with each class in the
# first place: the two fits are one model, and each applies the unit
# model's minimums to the class it has in the first place.
contrast_unit <- function(data, recorded, model, settings) {
  total <- data$x + data$other
  forward <- data
  forward$x_recorded <- recorded[[1]]
  forward$other <- total
  fit <- fit_stage1_unit(forward, model, settings, 1L, extra_terms = "other")
  if (!fit$status %in% "fitted") {
    return(fit)
  }
  refuse <- function(status) {
    fit$status <- status
    for (column in c(
      "estimate",
      "se",
      "df",
      "tier1_same_rows_estimate",
      "tier1_same_rows_se"
    )) {
      fit[[column]] <- NA_real_
    }
    fit
  }
  # Where one class is a linear function of the other the model drops one
  # of the two terms, and what is left is not a difference.
  apart <- function(fitted) {
    dropped <- strsplit(dplyr::coalesce(fitted$terms_dropped, ""), ", ")[[1]]
    !any(c("x", "other") %in% dropped)
  }
  if (!apart(fit)) {
    return(refuse("the two classes are not told apart in the unit"))
  }
  backward <- data
  backward$x <- data$other
  backward$x_recorded <- recorded[[2]]
  backward$other <- total
  swapped <- fit_stage1_unit(
    backward,
    model,
    settings,
    1L,
    extra_terms = "other"
  )
  if (!swapped$status %in% "fitted") {
    return(refuse(paste("the second class:", swapped$status)))
  }
  if (!apart(swapped)) {
    return(refuse("the two classes are not told apart in the unit"))
  }
  fit
}

#' The contrasts between content classes on imputed data: each imputation
#'
#' As `fit_stage1_imputations()` is for the slopes: for each imputation
#' the dataset's covariates are filled in and the contrasts fitted, a
#' class missing from a row being imputed within its model. The rows are
#' combined by `combine_stage1_imputations()`.
#'
#' @inheritParams fit_stage1_imputations
#' @return The rows of `fit_stage1_contrast()` for each imputation, with
#'   `imputation`; NULL where nothing was fitted.
fit_contrast_imputations <- function(
  prepared,
  imputed,
  review,
  indexes,
  cells,
  outcome_registry,
  dataschema,
  settings = default_analysis_settings()
) {
  if (is.null(prepared) || nrow(prepared$base) == 0) {
    return(NULL)
  }
  dataset <- as.character(prepared$base$dataset_id[1])
  # The same conditions as the slopes' fits: a seed, the dataset's own
  # review, so that nothing is fitted on imputations that have not passed
  # their checks, and every imputation asked for.
  if (
    is.null(settings$seed) ||
      !is.list(review) ||
      !identical(review$dataset_id, dataset) ||
      !all(indexes %in% imputed$made)
  ) {
    stop(
      "fit_contrast_imputations(): needs a seed, the dataset's own ",
      "`review_imputation()` and every imputation asked for (dataset ",
      dataset,
      ").",
      call. = FALSE
    )
  }
  fits <- lapply(indexes, function(index) {
    out <- fit_stage1_contrast(
      apply_imputation(prepared, imputed, index),
      cells,
      outcome_registry,
      dataschema,
      settings,
      imputation = list(index = index, seed = settings$seed)
    )
    if (!is.null(out)) {
      out$imputation <- rep(index, nrow(out))
    }
    out
  })
  fits <- dplyr::bind_rows(fits)
  if (nrow(fits) == 0) {
    return(NULL)
  }
  fits
}
