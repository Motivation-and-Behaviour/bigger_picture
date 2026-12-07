#' The screen measures the report's descriptive tables lead with
#'
#' @return Usual-day variable names, in the order the report shows them.
bp_report_screen_measures <- function() {
  c(
    "st_watch",
    "st_game",
    "st_socmedia",
    "st_educational",
    "st_comp",
    "st_phone",
    "st_tablet"
  )
}

#' Screen use described, labelled for the report
#'
#' The pooled descriptive tables with plain names, cut to what the report
#' shows, plus how the answers differ by response format and by who
#' reported, which are pooled here with the same rule as the others
#' (`pool_unit_table()`), within school stage so that the comparison is not
#' one of younger against older children.
#'
#' @param screen_pooled The table from `pool_descriptives()`.
#' @param week_pooled The pooled weekday and weekend table.
#' @param relations_pooled The pooled table of relations between measures.
#' @param screen Combined `screen` tables from `describe_dataset()`.
#' @param units Combined `units` tables from `describe_dataset()`.
#' @param exposure_registry The exposure registry.
#' @param settings Settings with `min_datasets` and the school stages.
#' @return A list of tibbles: `overall`, `total`, `by_stage`, `by_group`,
#'   `week`, `relations`, `asked` (units by response format and reporter),
#'   `by_format` and `by_responder`.
summarise_report_screen <- function(
  screen_pooled,
  week_pooled,
  relations_pooled,
  screen,
  units,
  exposure_registry,
  settings
) {
  measures <- bp_report_screen_measures()
  label <- function(x) label_report_measure(x, exposure_registry)
  shown <- screen_pooled[screen_pooled$variable_name %in% measures, ]
  shown$measure <- factor(
    label(shown$variable_name),
    levels = label(measures)
  )
  shown <- shown[order(shown$measure), ]
  overall <- shown[shown$grouping == "all", ]

  total <- screen_pooled[
    screen_pooled$variable_name == "total_screen" &
      screen_pooled$grouping == "all",
  ]
  built <- c(
    "dedicated item" = "One question about all screen use",
    "dedicated item covering part of screen use" = "One question covering part of screen use",
    "sum of 2 content classes" = "Sum of two kinds of use",
    "sum of 3 content classes" = "Sum of three kinds of use",
    "sum of 4 content classes" = "Sum of four kinds of use"
  )
  total$built <- factor(unname(built[total$built]), levels = unname(built))
  total <- total[order(total$built), ]

  by_stage <- shown[shown$grouping == "school_stage", ]
  by_stage$stage <- order_report_stage(by_stage$group, settings)
  by_stage <- by_stage[order(by_stage$measure, by_stage$stage), ]

  groups <- c("Female", "Male", "Low", "Medium", "High")
  by_group <- shown[
    shown$grouping %in% c("sex", "ses_household") & shown$group %in% groups,
  ]
  by_group$group <- factor(by_group$group, levels = groups)
  by_group$grouping <- ifelse(
    by_group$grouping == "sex",
    "Sex",
    "Household socioeconomic position"
  )
  by_group <- by_group[order(by_group$measure, by_group$group), ]

  week <- week_pooled
  week$measure <- label_report_exposure(week$exposure)
  week <- week[order(-week$datasets), ]

  relations <- relations_pooled
  relations$measure_a <- label(relations$variable_a)
  relations$measure_b <- label(relations$variable_b)
  relations <- relations[order(-relations$datasets), ]

  asked <- dplyr::summarise(
    units[!is.na(units$measure_type) & !is.na(units$responder), ],
    datasets = dplyr::n_distinct(.data$dataset_id),
    units = dplyr::n(),
    observations = sum(.data$rows),
    .by = c("measure_type", "responder")
  )
  asked$format <- ifelse(
    asked$measure_type == "Categorical",
    "Response bands",
    "Open entry"
  )
  asked <- asked[order(-asked$observations), ]

  staged <- screen[
    screen$grouping == "school_stage" &
      screen$variable_name %in% c("st_watch", "st_game"),
  ]
  staged <- dplyr::inner_join(
    staged,
    units[c("unit", "measure_type", "responder")],
    by = "unit"
  )
  compare <- function(column, keep) {
    rows <- staged[staged[[column]] %in% keep, ]
    out <- pool_unit_table(
      rows,
      c("median", "share_zero", "share_2plus"),
      c("variable_name", "group", column),
      settings
    )
    # Only stages where both sides have enough datasets are a comparison.
    out <- dplyr::filter(
      out,
      dplyr::n() == length(keep),
      .by = c("variable_name", "group")
    )
    out$measure <- label(out$variable_name)
    out$stage <- order_report_stage(out$group, settings)
    out[order(out$variable_name != "st_watch", out$stage, out[[column]]), ]
  }
  by_format <- compare("measure_type", c("Categorical", "Continuous"))
  by_format$format <- ifelse(
    by_format$measure_type == "Categorical",
    "Response bands",
    "Open entry"
  )
  by_responder <- compare("responder", c("Parent or carer", "Self"))

  list(
    overall = overall,
    total = total,
    by_stage = by_stage,
    by_group = by_group,
    week = week,
    relations = relations,
    asked = asked,
    by_format = by_format,
    by_responder = by_responder
  )
}

#' Change in screen use over the years, labelled for the report
#'
#' @param by_year `trend_across_datasets()` on mean hours.
#' @param by_year_share The same on the share at two hours or more.
#' @param breaks The table from `read_series_breaks()`.
#' @param exposure_registry The exposure registry.
#' @return A list: `trends` (one row per usual-day measure with a fitted
#'   trend and statistic, `statistic` being `hours` or `share`), `periods`
#'   (mean hours by five-year period for the usual-day measures) and
#'   `breaks` (one row: `changes` and `datasets`).
summarise_report_trends <- function(
  by_year,
  by_year_share,
  breaks,
  exposure_registry
) {
  usual <- exposure_registry$variable_name[exposure_registry$day %in% "usual"]
  label <- function(x) label_report_measure(x, exposure_registry)
  one <- function(trend, statistic) {
    out <- trend$trends
    out <- out[out$status %in% "fitted" & out$variable_name %in% usual, ]
    out$statistic <- rep(statistic, nrow(out))
    out$measure <- label(out$variable_name)
    out[order(-out$k_datasets), ]
  }
  periods <- by_year$periods
  periods <- periods[periods$variable_name %in% bp_report_screen_measures(), ]
  periods$measure <- factor(
    label(periods$variable_name),
    levels = label(bp_report_screen_measures())
  )
  list(
    trends = dplyr::bind_rows(
      one(by_year, "hours"),
      one(by_year_share, "share")
    ),
    periods = periods[order(periods$measure, periods$period), ],
    breaks = tibble::tibble(
      changes = nrow(breaks),
      datasets = dplyr::n_distinct(breaks$dataset_id)
    )
  )
}

#' Prevalence of the binary outcomes, labelled for the report
#'
#' The pooled prevalences with plain names, and the same by five-year
#' collection period, pooled here with `pool_unit_table()`. Different
#' datasets make up each period, so the periods are the unadjusted picture.
#'
#' @param outcomes_pooled The pooled prevalence table.
#' @param outcomes Combined `outcomes` tables from `describe_dataset()`.
#' @param dataschema The dataschema.
#' @param settings Settings with `min_datasets` and the school stages.
#' @param min_periods An outcome is shown by period only with this many
#'   periods.
#' @param figure_panels How many outcomes the figures show: those most
#'   datasets hold, among the ones with `min_periods` points or more.
#' @return A list of tibbles: `overall`, `by_stage` and `by_period`, the
#'   last two with `in_figure`.
summarise_report_outcomes <- function(
  outcomes_pooled,
  outcomes,
  dataschema,
  settings,
  min_periods = 3,
  figure_panels = 9
) {
  label <- function(x) label_report_outcome(x, dataschema)
  overall <- outcomes_pooled[outcomes_pooled$grouping == "all", ]
  overall$outcome <- label(overall$variable_name)
  overall <- overall[order(-overall$datasets), ]

  by_stage <- outcomes_pooled[outcomes_pooled$grouping == "school_stage", ]
  by_stage$outcome <- factor(
    label(by_stage$variable_name),
    levels = overall$outcome
  )
  by_stage$stage <- order_report_stage(by_stage$group, settings)
  by_stage <- by_stage[order(by_stage$outcome, by_stage$stage), ]

  all_ages <- outcomes[outcomes$grouping == "all" & !is.na(outcomes$year), ]
  all_ages$period <- 5 * floor(all_ages$year / 5)
  by_period <- pool_unit_table(
    all_ages,
    "prevalence",
    c("variable_name", "period"),
    settings
  )
  by_period <- dplyr::filter(
    by_period,
    dplyr::n() >= min_periods,
    .by = "variable_name"
  )
  by_period$outcome <- factor(
    label(by_period$variable_name),
    levels = overall$outcome
  )
  by_period <- by_period[order(by_period$outcome, by_period$period), ]

  # The figures show the outcomes most datasets hold, where there are
  # enough points to see a pattern.
  in_figure <- function(table) {
    counts <- table(table$variable_name)
    enough <- names(counts)[counts >= min_periods]
    lead <- utils::head(intersect(overall$variable_name, enough), figure_panels)
    table$variable_name %in% lead
  }
  by_stage$in_figure <- in_figure(by_stage)
  by_period$in_figure <- in_figure(by_period)

  list(overall = overall, by_stage = by_stage, by_period = by_period)
}
