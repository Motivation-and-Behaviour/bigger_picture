#' A dataset's prepared tables under one sensitivity analysis
#'
#' Several sensitivity analyses are the main model fitted again after one
#' change to the data. Each change here is made to the prepared tables as
#' they stand, row for row, so the dataset's stored imputations of its
#' covariates still apply and nothing upstream is built again:
#'
#' - `total_over_24_excluded`: a summed total over the plausibility limit
#'   is excluded, where the main analysis caps it at the limit (DR-0013);
#' - `unweighted`: no survey weights, so a row without a weight in a
#'   weighted unit is no longer left out;
#' - `continuous_exposure_only`: screen use is excluded on every row where
#'   it was not recorded as a continuous measure;
#' - `weekday_rows`: in a unit that records an exposure for weekdays and
#'   has no usual-day value of it, the weekday row stands in for the usual
#'   day, and a unit with no total gets one derived from those rows;
#' - `mad_exposure`: within each unit, a non-zero value of a screen-time
#'   row more than three scaled median absolute deviations from the median
#'   of the unit's non-zero values is excluded, each row judged on its own;
#' - `mad_outcome`: a scale score more than three scaled median absolute
#'   deviations from the median is set to missing, where that deviation is
#'   above zero, and the row is standardised again on what is left. Both
#'   are worked out within the groups the row is standardised in, which
#'   are the unit or, for a few rows, groups within it whose raw scores
#'   are not on one scale;
#' - `top_band_scoring`: an open top band, scored in the main analysis at
#'   its lower bound, is scored at that bound plus half the width of the
#'   band below it (`vary_top_band()`);
#' - `implausible_retained`: the screen-time values over the plausibility
#'   limit, which the preparation step sets to missing, are put back
#'   (`list_over_limit()`). A dedicated total takes its value as recorded;
#'   a summed total is the sum of its rows again and is still capped at
#'   the limit, which is the rule for sums and has its own sensitivity
#'   analysis.
#'
#' A missing value of screen use is imputed within each model, so blanking
#' a value does not leave its row out. A variant that excludes values
#' marks them as excluded (`mark_excluded_exposures()`), as the
#' preparation step marks the values over the plausibility limit, and a
#' model leaves a row out where its exposure is marked.
#'
#' The result says whether the variant changed anything (`changed`): where
#' it did not, the dataset's slopes are the main model's and need not be
#' fitted again.
#'
#' @param prepared Output of `prepare_analysis_data()` for one dataset.
#' @param variant One of `bp_prepared_variants()`.
#' @param exposure_registry,outcome_registry The registries.
#' @param exceptions The dataset's analysis exceptions, for the keys an
#'   outcome row is standardised within.
#' @param settings From `analysis_settings()`.
#' @param over_limit The dataset's `list_over_limit()`, for
#'   `implausible_retained`.
#' @return `prepared` with the variant applied, and `changed`, TRUE or
#'   FALSE; NULL where `prepared` is NULL. For `top_band_scoring` it also
#'   has `top_band`, one row per unit and screen-time row saying what was
#'   rescored or why not.
vary_prepared <- function(
  prepared,
  variant,
  exposure_registry,
  outcome_registry,
  exceptions = NULL,
  settings = default_analysis_settings(),
  over_limit = NULL
) {
  if (!variant %in% bp_prepared_variants()) {
    stop("vary_prepared(): unknown variant `", variant, "`.", call. = FALSE)
  }
  if (is.null(prepared) || nrow(prepared$base) == 0) {
    return(NULL)
  }
  out <- switch(
    variant,
    total_over_24_excluded = vary_total_over_limit(prepared),
    unweighted = vary_unweighted(prepared),
    continuous_exposure_only = vary_continuous_only(
      prepared,
      exposure_registry
    ),
    weekday_rows = vary_weekday_rows(prepared, exposure_registry, settings),
    mad_exposure = vary_mad_exposure(prepared, exposure_registry),
    mad_outcome = vary_mad_outcome(
      prepared,
      outcome_registry,
      exceptions,
      settings
    ),
    top_band_scoring = vary_top_band(prepared, exposure_registry, settings),
    implausible_retained = vary_implausible(prepared, over_limit, settings)
  )
  tables <- c("base", "exposures", "excluded", "outcomes", "outcomes_z")
  if (!identical(nrow(out$base), nrow(prepared$base))) {
    stop("vary_prepared(): a variant must keep the rows.", call. = FALSE)
  }
  out$changed <- !identical(out[tables], prepared[tables])
  out
}

#' The sensitivity analyses that change the prepared tables in place
#'
#' @return The `variant` values of `models.csv` that `vary_prepared()`
#'   knows.
bp_prepared_variants <- function() {
  c(
    "total_over_24_excluded",
    "unweighted",
    "continuous_exposure_only",
    "weekday_rows",
    "mad_exposure",
    "mad_outcome",
    "top_band_scoring",
    "implausible_retained"
  )
}

# The screen-time rows in hours that a dataset has.
hours_rows <- function(prepared, exposure_registry) {
  intersect(
    exposure_registry$variable_name[exposure_registry$unit %in% "hours"],
    names(prepared$exposures)
  )
}

# Exclude an exposure's values on some rows: the values go and are marked,
# so that the rows are left out of that exposure's models and nothing is
# imputed for them.
exclude_exposure <- function(prepared, column, rows) {
  if (!any(rows) || !column %in% names(prepared$exposures)) {
    return(prepared)
  }
  n <- nrow(prepared$exposures)
  if (is.null(prepared$excluded)) {
    prepared$excluded <- tibble::tibble(.rows = n)
  }
  prepared$exposures[[column]][rows] <- NA_real_
  prepared$excluded[[column]] <- exposure_excluded(prepared, column) | rows
  prepared
}

vary_total_over_limit <- function(prepared) {
  exposures <- prepared$exposures
  if (!all(c("total_screen", "total_capped") %in% names(exposures))) {
    return(prepared)
  }
  exclude_exposure(prepared, "total_screen", exposures$total_capped %in% TRUE)
}

vary_unweighted <- function(prepared) {
  prepared$base$survey_weight_norm <- rep(
    NA_real_,
    nrow(prepared$base)
  )
  prepared
}

vary_continuous_only <- function(prepared, exposure_registry) {
  format <- if ("st_measure_type" %in% names(prepared$base)) {
    as.character(prepared$base$st_measure_type)
  } else {
    rep(NA_character_, nrow(prepared$base))
  }
  drop <- !format %in% "Continuous"
  columns <- c(
    hours_rows(prepared, exposure_registry),
    grep("^(total_screen|other_)", names(prepared$exposures), value = TRUE)
  )
  for (column in unique(columns)) {
    # Every such row, with a value or not: a missing value there is not
    # one to impute from the rows that stay.
    prepared <- exclude_exposure(prepared, column, drop)
  }
  prepared
}

vary_weekday_rows <- function(prepared, exposure_registry, settings) {
  exposures <- prepared$exposures
  unit <- as.character(prepared$base$unit)
  pairs <- day_rows(exposure_registry, "weekday")
  pairs <- pairs[pairs$variable_name_day %in% names(exposures), ]
  filled <- rep(FALSE, nrow(exposures))
  for (i in seq_len(nrow(pairs))) {
    to <- pairs$variable_name_usual[i]
    from <- exposures[[pairs$variable_name_day[i]]]
    current <- if (to %in% names(exposures)) {
      exposures[[to]]
    } else {
      rep(NA_real_, nrow(exposures))
    }
    # Unit by unit: only where the usual day has no value at all.
    none <- !tapply(!is.na(current), unit, any)[unit]
    take <- none & !is.na(from)
    if (any(take)) {
      current[take] <- from[take]
      exposures[[to]] <- current
      filled <- filled | take
      # A weekday value that was excluded is excluded as the usual day's
      # too, not left as a gap to impute.
      carried <- none &
        exposure_excluded(prepared, pairs$variable_name_day[i])
      if (any(carried)) {
        if (is.null(prepared$excluded)) {
          prepared$excluded <- tibble::tibble(.rows = nrow(exposures))
        }
        prepared$excluded[[to]] <- exposure_excluded(prepared, to) | carried
      }
    }
  }
  if (!any(filled)) {
    return(prepared)
  }
  # A total for the units that had none, derived by the usual rules from
  # the rows now standing in for the usual day. Those rules read settings
  # of the preparation step, which the models' settings do not hold.
  needed <- c("total_required", "total_row_min_share", "exposure_max_hours")
  if (any(vapply(settings[needed], is.null, logical(1)))) {
    stop(
      "vary_prepared(): `weekday_rows` needs the settings that derive the ",
      "total: ",
      paste(needed, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  # A dataset whose dedicated total is a partial item keeps that reading.
  partial <- "total_source" %in%
    names(exposures) &&
    any(grepl("partial", exposures$total_source))
  derived <- derive_total_screen(
    exposures[setdiff(
      names(exposures),
      grep("^(total_|other_)", names(exposures), value = TRUE)
    )],
    unit,
    exposure_registry,
    settings,
    total_partial = partial,
    wave = as.character(prepared$base$wave)
  )
  had_total <- if ("total_screen" %in% names(exposures)) {
    tapply(!is.na(exposures$total_screen), unit, any)[unit]
  } else {
    rep(FALSE, nrow(exposures))
  }
  new_total <- !had_total & tapply(filled, unit, any)[unit]
  for (column in names(derived)) {
    if (!column %in% names(exposures)) {
      exposures[[column]] <- derived[[column]][NA_integer_][
        seq_len(nrow(exposures))
      ]
    }
    exposures[[column]][new_total] <- derived[[column]][new_total]
  }
  prepared$exposures <- exposures
  # The new totals, and the rest of screen use beside each class, are
  # excluded where a value they are built from is.
  if (!is.null(prepared$excluded) && ncol(prepared$excluded) > 0) {
    items <- setdiff(
      names(prepared$excluded),
      grep("^(total_screen|other_)", names(prepared$excluded), value = TRUE)
    )
    marked <- mark_excluded_exposures(exposures, prepared$excluded[items])
    for (column in grep(
      "^(total_screen|other_)",
      names(marked),
      value = TRUE
    )) {
      prepared$excluded[[column]] <- ifelse(
        new_total,
        marked[[column]],
        exposure_excluded(prepared, column)
      )
    }
  }
  prepared
}

# Each usual-day row in hours beside its weekday or weekend row.
day_rows <- function(exposure_registry, day) {
  hours <- exposure_registry[exposure_registry$unit %in% "hours", ]
  usual <- hours[hours$day %in% "usual" & hours$context %in% "any", ]
  other <- hours[hours$day %in% day & hours$context %in% "any", ]
  merge(
    usual[c("exposure", "variable_name")],
    other[c("exposure", "variable_name")],
    by = "exposure",
    suffixes = c("_usual", "_day")
  )
}

# Values more than `width` scaled median absolute deviations from the
# median of `among`; none where that deviation is zero or cannot be worked
# out.
beyond_mad <- function(values, among, width = 3) {
  reference <- values[among & !is.na(values)]
  if (length(reference) < 2) {
    return(rep(FALSE, length(values)))
  }
  centre <- stats::median(reference)
  spread <- stats::mad(reference, center = centre)
  if (is.na(spread) || spread <= 0) {
    return(rep(FALSE, length(values)))
  }
  among & !is.na(values) & abs(values - centre) > width * spread
}

vary_mad_exposure <- function(prepared, exposure_registry) {
  unit <- as.character(prepared$base$unit)
  columns <- unique(c(
    hours_rows(prepared, exposure_registry),
    intersect("total_screen", names(prepared$exposures))
  ))
  for (column in columns) {
    values <- prepared$exposures[[column]]
    flagged <- rep(FALSE, length(values))
    for (index in split(seq_along(values), unit)) {
      own <- values[index]
      flagged[index] <- beyond_mad(own, among = !is.na(own) & own > 0)
    }
    prepared <- exclude_exposure(prepared, column, flagged)
  }
  prepared
}

vary_mad_outcome <- function(prepared, outcome_registry, exceptions, settings) {
  registry <- outcome_registry$rows
  scales <- intersect(
    registry$variable_name[registry$score_type %in% "continuous"],
    names(prepared$outcomes)
  )
  keys_exception <- if (is.null(exceptions)) {
    NULL
  } else {
    exceptions[exceptions$action %in% "standardise_by", ]
  }
  for (variable in scales) {
    # The groups the row is standardised in, as the preparation step made
    # them.
    keys <- registry$standardise_by[match(variable, registry$variable_name)]
    override <- keys_exception$value[
      keys_exception$variable_name %in% variable
    ]
    if (length(override) > 0) {
      keys <- override[1]
    }
    if (is.na(keys)) {
      keys <- "dataset|wave|country"
    }
    groups <- standardise_groups(keys, prepared$base, prepared$base)
    group <- do.call(paste, c(lapply(groups, as.character), sep = "\r"))
    values <- as.numeric(prepared$outcomes[[variable]])
    removed <- rep(FALSE, length(values))
    for (index in split(seq_along(values), group)) {
      own <- values[index]
      removed[index] <- beyond_mad(own, among = !is.na(own))
    }
    if (!any(removed)) {
      next
    }
    values[removed] <- NA_real_
    prepared$outcomes[[variable]] <- values
    if (variable %in% names(prepared$outcomes_z)) {
      prepared$outcomes_z[[variable]] <- standardise_within(
        values,
        groups,
        settings$min_unit_rows
      )
    }
  }
  prepared
}

#' Score open top bands above their lower bound
#'
#' In harmonisation an open top band took the lower bound its label states
#' ('5 or more' is 5). The harmonised rows do not say which values are top
#' bands, so they are found from the data, unit by unit, among the rows
#' recorded in bands:
#'
#' - an item is a screen-time row in hours that is not built from other
#'   rows. Its highest value in the unit is taken as an open top band and
#'   scored at that value plus its distance from the next value down,
#'   which is the lower bound plus half the width of the band below. It is
#'   only read as banded where it takes at most `max_levels` values in the
#'   unit and at least `min_top` rows hold the highest;
#' - a usual-day value that is the weighted mean of a weekday and a weekend
#'   item (five days and two) is not an item: its day items are rescored
#'   and it is worked out from them again, row by row, so a unit that
#'   takes some children's usual day from another source keeps those rows
#'   as an item;
#' - a row with too few children at its highest value is rescored all the
#'   same where another row of the unit has the same highest value and the
#'   same value below it, since the rows of one questionnaire share their
#'   bands;
#' - a row that sums or averages several banded items in harmonisation
#'   takes too many values to be read as banded and is left as it is: the
#'   harmonised data do not hold its items;
#' - the derived total moves by the change in the rows it was built from.
#'
#' No value is scored above the plausibility limit.
#'
#' @param prepared A dataset's prepared tables.
#' @param exposure_registry The exposure registry.
#' @param settings From `analysis_settings()`.
#' @param max_levels,min_top When a row is read as banded.
#' @return `prepared` with the rows rescored and `top_band`, one row per
#'   unit and screen-time row with banded values: `method` (`item`, `from
#'   day items`, or why it was left), the top value and the next (`top`,
#'   `below`), the new score (`rescored`) and the rows it applies to
#'   (`rows`).
vary_top_band <- function(
  prepared,
  exposure_registry,
  settings,
  max_levels = 12L,
  min_top = 5L
) {
  exposures <- prepared$exposures
  unit <- as.character(prepared$base$unit)
  banded <- if ("st_measure_type" %in% names(prepared$base)) {
    as.character(prepared$base$st_measure_type) %in% "Categorical"
  } else {
    rep(FALSE, nrow(exposures))
  }
  limit <- settings$exposure_max_hours
  before <- exposures
  columns <- hours_rows(prepared, exposure_registry)
  weekday <- day_rows(exposure_registry, "weekday")
  weekend <- day_rows(exposure_registry, "weekend")
  days <- merge(
    weekday[c("variable_name_usual", "variable_name_day")],
    weekend[c("variable_name_usual", "variable_name_day")],
    by = "variable_name_usual",
    suffixes = c("_wd", "_we")
  )
  days <- days[
    days$variable_name_usual %in%
      columns &
      days$variable_name_day_wd %in% columns &
      days$variable_name_day_we %in% columns,
  ]
  mean_of_days <- function(wd, we) (5 * wd + 2 * we) / 7
  notes <- new.env()
  notes$rows <- list()
  record <- function(unit, variable, method, top, below, rescored, rows) {
    notes$rows[[length(notes$rows) + 1]] <- tibble::tibble(
      unit = unit,
      variable = variable,
      method = method,
      top = top,
      below = below,
      rescored = rescored,
      rows = as.integer(rows)
    )
  }
  for (key in unique(unit)) {
    in_unit <- which(unit == key & banded)
    if (length(in_unit) == 0) {
      next
    }
    # The rows of each usual-day column that are the mean of their day
    # items here. A unit can mix them with rows from another source, which
    # are then an item of their own.
    from_days <- list()
    for (i in seq_len(nrow(days))) {
      usual <- exposures[[days$variable_name_usual[i]]][in_unit]
      wd <- exposures[[days$variable_name_day_wd[i]]][in_unit]
      we <- exposures[[days$variable_name_day_we[i]]][in_unit]
      is_mean <- !is.na(usual) &
        !is.na(wd) &
        !is.na(we) &
        abs(usual - mean_of_days(wd, we)) < 1e-6
      if (any(is_mean)) {
        from_days[[days$variable_name_usual[i]]] <- in_unit[is_mean]
      }
    }
    # Each column's rows that are an item, and whether they read as bands.
    found <- lapply(columns, function(column) {
      values <- exposures[[column]]
      index <- setdiff(in_unit[!is.na(values[in_unit])], from_days[[column]])
      steps <- sort(unique(values[index]), decreasing = TRUE)
      if (length(steps) == 0) {
        return(NULL)
      }
      top <- index[values[index] == steps[1]]
      reason <- if (length(steps) < 2) {
        "one value only"
      } else if (length(steps) > max_levels) {
        paste("not read as banded:", length(steps), "values")
      } else if (length(top) < min_top) {
        "too few rows at the highest value"
      } else {
        NA_character_
      }
      list(
        column = column,
        top = top,
        high = steps[1],
        below = if (length(steps) > 1) steps[2] else NA_real_,
        reason = reason
      )
    })
    found <- Filter(Negate(is.null), found)
    # Rows of one questionnaire share their bands: a row with too few
    # children at the top is rescored where another row of the unit with
    # the same top value and the same value below it is.
    banded_pairs <- unique(vapply(
      Filter(function(item) is.na(item$reason), found),
      function(item) paste(item$high, item$below),
      character(1)
    ))
    for (item in found) {
      shared <- item$reason %in%
        "too few rows at the highest value" &&
        paste(item$high, item$below) %in% banded_pairs
      if (!is.na(item$reason) && !shared) {
        record(
          key,
          item$column,
          item$reason,
          item$high,
          item$below,
          NA_real_,
          length(item$top)
        )
        next
      }
      score <- min(item$high + (item$high - item$below), limit)
      exposures[[item$column]][item$top] <- score
      record(
        key,
        item$column,
        if (shared) "item, bands shared with another row" else "item",
        item$high,
        item$below,
        score,
        length(item$top)
      )
    }
    for (i in which(days$variable_name_usual %in% names(from_days))) {
      column <- days$variable_name_usual[i]
      rows <- from_days[[column]]
      again <- pmin(
        mean_of_days(
          exposures[[days$variable_name_day_wd[i]]][rows],
          exposures[[days$variable_name_day_we[i]]][rows]
        ),
        limit
      )
      old <- exposures[[column]][rows]
      moved <- abs(again - old) > 1e-9
      exposures[[column]][rows[moved]] <- again[moved]
      record(
        key,
        column,
        "from day items",
        max(old),
        NA_real_,
        max(again),
        sum(moved)
      )
    }
  }
  # The derived total moves by the change in the rows it was built from.
  if (all(c("total_screen", "total_rows") %in% names(exposures))) {
    built_from <- strsplit(
      dplyr::coalesce(exposures$total_rows, ""),
      "|",
      fixed = TRUE
    )
    change <- rep(0, nrow(exposures))
    for (column in intersect(unique(unlist(built_from)), names(exposures))) {
      uses <- vapply(built_from, function(rows) column %in% rows, logical(1))
      moved <- exposures[[column]] - before[[column]]
      change[uses] <- change[uses] + dplyr::coalesce(moved[uses], 0)
    }
    exposures$total_screen <- pmin(exposures$total_screen + change, limit)
  }
  prepared$exposures <- exposures
  prepared$top_band <- dplyr::bind_rows(c(
    list(tibble::tibble(
      unit = character(),
      variable = character(),
      method = character(),
      top = numeric(),
      below = numeric(),
      rescored = numeric(),
      rows = integer()
    )),
    notes$rows
  ))
  prepared
}

vary_implausible <- function(prepared, over_limit, settings) {
  if (is.null(over_limit)) {
    stop(
      "vary_prepared(): `implausible_retained` needs `over_limit`.",
      call. = FALSE
    )
  }
  exposures <- prepared$exposures
  if (!identical(attr(over_limit, "rows"), nrow(exposures))) {
    stop(
      "vary_prepared(): `over_limit` is not of this dataset's prepared rows.",
      call. = FALSE
    )
  }
  if (nrow(over_limit) == 0) {
    return(prepared)
  }
  # A value put back is no longer excluded.
  excluded <- prepared$excluded
  for (variable in unique(over_limit$variable)) {
    own <- over_limit[over_limit$variable == variable, ]
    if (
      !variable %in% names(exposures) ||
        any(!is.na(exposures[[variable]][own$row]))
    ) {
      stop(
        "vary_prepared(): a value over the limit is listed where `",
        variable,
        "` has a value already.",
        call. = FALSE
      )
    }
    exposures[[variable]][own$row] <- own$value
    if (variable %in% names(excluded)) {
      excluded[[variable]][own$row] <- FALSE
    }
  }
  # The totals of the rows that got a value back, from the rows each was
  # built from: a dedicated item as recorded, a sum capped as sums are.
  # The rest of screen use beside a class is not built again, and stays
  # excluded where it was: these models do not read it.
  if (all(c("total_screen", "total_rows") %in% names(exposures))) {
    back <- unique(over_limit$row)
    built_from <- strsplit(
      dplyr::coalesce(exposures$total_rows[back], ""),
      "|",
      fixed = TRUE
    )
    for (i in seq_along(back)) {
      parts <- built_from[[i]]
      if (
        length(parts) == 0 ||
          !any(parts %in% over_limit$variable[over_limit$row == back[i]])
      ) {
        next
      }
      total <- sum(unlist(exposures[back[i], parts]))
      summed <- exposures$total_source[back[i]] %in%
        c("summed", "summed_for_partial")
      if (summed && !is.na(total) && total > settings$exposure_max_hours) {
        total <- settings$exposure_max_hours
        exposures$total_capped[back[i]] <- TRUE
      }
      exposures$total_screen[back[i]] <- total
      # The total is excluded only while a row it is built from is: one
      # that is merely missing now is imputed like any other.
      still <- any(vapply(
        intersect(parts, names(excluded)),
        function(part) excluded[[part]][back[i]],
        logical(1)
      ))
      if (!still && "total_screen" %in% names(excluded)) {
        excluded$total_screen[back[i]] <- FALSE
      }
    }
  }
  prepared$exposures <- exposures
  prepared$excluded <- excluded
  prepared
}
