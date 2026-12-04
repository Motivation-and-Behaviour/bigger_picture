#' The exposure table of one dataset, aligned with its base table
#'
#' Keeps every screen-time row measured in hours or as an index, applies the
#' plausibility limit to hours (DR-0011) and adds the derived total
#' (DR-0013). Nothing else is excluded on the exposure.
#'
#' @param rows The dataset's kept primary rows, in base-table order.
#' @param wave The wave of each row.
#' @param unit The stage 1 unit of each row.
#' @param exposure_registry The exposure registry.
#' @param settings From `analysis_settings()`.
#' @param total_partial,dedicated_waves,parts See `derive_total_screen()`.
#' @param left_out The dataset's `exclude` exceptions about exposure rows
#'   (`variable_name`, `wave` and `reason`): each blanks its row at that
#'   wave, or at every wave, and is recorded in the audit.
#' @return A list: `exposures` (one row per base row), `audit` (one row
#'   per wave and exposure row with any value) and `excluded`, which marks
#'   the values the plausibility limit excluded (`mark_excluded_exposures()`).
prepare_exposures <- function(
  rows,
  wave,
  unit,
  exposure_registry,
  settings = default_analysis_settings(),
  total_partial = FALSE,
  dedicated_waves = character(),
  parts = NULL,
  left_out = NULL
) {
  registry <- exposure_registry[
    exposure_registry$unit %in%
      c("hours", "index") &
      exposure_registry$variable_name %in% names(rows),
  ]
  wave <- as.character(wave)
  exposures <- tibble::tibble(.rows = nrow(rows))
  over_limit <- tibble::tibble(.rows = nrow(rows))
  audit <- list()

  for (i in seq_len(nrow(registry))) {
    variable <- registry$variable_name[i]
    values <- as.numeric(rows[[variable]])
    if (all(is.na(values))) {
      next
    }
    over <- registry$unit[i] == "hours" &
      !is.na(values) &
      values > settings$exposure_max_hours
    observed <- !is.na(values)
    values[over] <- NA_real_
    exposures[[variable]] <- values
    if (any(over)) {
      over_limit[[variable]] <- over
    }
    audit[[variable]] <- dplyr::summarise(
      tibble::tibble(wave = wave, observed = observed, over = over),
      n_values = sum(.data$observed),
      n_used = sum(.data$observed & !.data$over),
      .by = "wave"
    )
    audit[[variable]]$variable_name <- variable
  }

  audit <- dplyr::bind_rows(
    tibble::tibble(
      wave = character(),
      n_values = integer(),
      n_used = integer(),
      variable_name = character()
    ),
    dplyr::bind_rows(audit)
  )
  audit <- audit[audit$n_values > 0, ]
  excluded <- audit$n_values - audit$n_used
  audit$kind <- rep("exposure", nrow(audit))
  audit$status <- rep("used", nrow(audit))
  audit$detail <- as.character(ifelse(
    excluded > 0,
    paste0(excluded, " values over ", settings$exposure_max_hours, " hours"),
    NA_character_
  ))

  # An exception can leave an exposure row out at a wave, or at every wave:
  # its values there are not used for anything, and the audit says so. One
  # that names a row or a wave the dataset does not have is a mistake.
  for (i in seq_len(NROW(left_out))) {
    name <- left_out$variable_name[i]
    at_wave <- left_out$wave[i]
    if (!name %in% names(exposures)) {
      stop(
        "prepare_exposures(): an exception excludes `",
        name,
        "`, which is not an exposure with values in this dataset.",
        call. = FALSE
      )
    }
    if (!is.na(at_wave) && !at_wave %in% wave) {
      stop(
        "prepare_exposures(): an exception excludes `",
        name,
        "` at wave `",
        at_wave,
        "`, which is not a wave of this dataset.",
        call. = FALSE
      )
    }
    at <- is.na(at_wave) | wave %in% at_wave
    exposures[[name]][at] <- NA
    noted <- audit$variable_name == name &
      (is.na(at_wave) | audit$wave %in% at_wave)
    audit$n_used[noted] <- 0L
    audit$status[noted] <- "excluded"
    audit$detail[noted] <- paste0("exception: ", left_out$reason[i])
  }
  total <- derive_total_screen(
    exposures,
    unit,
    exposure_registry,
    settings,
    total_partial = total_partial,
    wave = wave,
    dedicated_waves = dedicated_waves,
    parts = parts
  )
  exposures <- dplyr::bind_cols(exposures, total)
  list(
    exposures = exposures,
    audit = audit,
    excluded = mark_excluded_exposures(exposures, over_limit)
  )
}

#' Which screen-time values are excluded, not merely missing
#'
#' A value excluded from the analysis stays excluded and is not imputed
#' (DR-0011), where a missing value is imputed within each model. The two
#' look the same in the exposure table, so the excluded ones are marked
#' here, and a model leaves a row out where its exposure is marked
#' (`exposure_excluded()`).
#'
#' A derived value is excluded where it is missing because a value it is
#' built from is excluded: the total where one of its rows is, and the
#' rest of a child's screen use beside a class where the total or one of
#' the other rows is.
#'
#' @param exposures The exposure table, with the derived total's columns.
#' @param excluded A tibble with a logical column for each screen-time row
#'   that has excluded values, TRUE where a value was excluded.
#' @return `excluded` with `total_screen` and `other_<class>` columns
#'   added where any of their values is excluded. A column that is absent
#'   has no excluded value.
mark_excluded_exposures <- function(exposures, excluded) {
  n <- nrow(exposures)
  if (ncol(excluded) == 0 || !"total_rows" %in% names(exposures)) {
    return(excluded)
  }
  marked <- function(columns) {
    out <- rep(FALSE, n)
    for (column in intersect(columns, names(excluded))) {
      out <- out | excluded[[column]]
    }
    out
  }
  built_from <- strsplit(
    dplyr::coalesce(exposures$total_rows, ""),
    "|",
    fixed = TRUE
  )
  sets <- unique(exposures$total_rows[!is.na(exposures$total_rows)])
  total <- rep(FALSE, n)
  others <- grep("^other_", names(exposures), value = TRUE)
  rest <- stats::setNames(
    lapply(others, function(column) rep(FALSE, n)),
    others
  )
  for (set in sets) {
    rows <- exposures$total_rows %in% set
    parts <- strsplit(set, "|", fixed = TRUE)[[1]]
    total[rows] <- marked(parts)[rows]
    for (column in others) {
      own <- paste0("st_", sub("^other_", "", column))
      # A dedicated total less the class, or the sum of the other rows.
      from <- if (identical(parts, "st_total")) parts else setdiff(parts, own)
      rest[[column]][rows] <- marked(from)[rows]
    }
  }
  total <- total & is.na(exposures$total_screen)
  if (any(total)) {
    excluded$total_screen <- total
  }
  for (column in others) {
    flag <- rest[[column]] & is.na(exposures[[column]])
    if (any(flag)) {
      excluded[[column]] <- flag
    }
  }
  excluded
}

#' Whether each row's value of an exposure is excluded
#'
#' @param prepared A dataset's prepared tables.
#' @param column A column of the exposure table.
#' @return A logical vector, one element per row: TRUE where the value was
#'   excluded, so that the row is left out of the exposure's models and
#'   the value is not imputed.
exposure_excluded <- function(prepared, column) {
  marker <- prepared$excluded[[column]]
  if (is.null(marker)) {
    return(rep(FALSE, nrow(prepared$base)))
  }
  marker %in% TRUE
}
