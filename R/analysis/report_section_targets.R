#' Formatting targets for the descriptive sections of a report
#'
#' Tables and figures that label, cut and arrange the descriptive results
#' for a reader: plain names, the measures a report leads with, school
#' stages in order. They read only combined targets of `analysis_targets()`,
#' never a dataset's rows, and are kept in their own function so that the
#' analysis targets are not touched when a table is rearranged.
#'
#' @param harmonise_plan The dataset plan rows that have a harmonisation
#'   mapping. With none, the combined targets these read do not exist and
#'   the list is empty.
#' @return A list of targets.
report_section_targets <- function(harmonise_plan) {
  if (nrow(harmonise_plan) == 0) {
    return(list())
  }
  target <- function(name, command) {
    targets::tar_target_raw(name, command, packages = c("dplyr", "ggplot2"))
  }
  list(
    target(
      "sample_grids",
      quote(summarise_sample_grids(
        described_units,
        dataset_table,
        settings_model
      ))
    ),
    target(
      "measured_tables",
      quote(summarise_report_measured(
        measured,
        analysis_row_audit,
        outcome_registry,
        cell_units_all,
        coverage
      ))
    ),
    target(
      "missingness_by_domain",
      quote(summarise_report_missingness(missingness, dataschema))
    ),
    target(
      "check_tables",
      quote(summarise_report_checks(
        violations,
        rows_dropped_all,
        day_check_all,
        data_manifest
      ))
    ),
    target(
      "screen_tables",
      quote(summarise_report_screen(
        screen_pooled,
        week_pooled,
        relations_pooled,
        described_screen,
        described_units,
        exposure_registry,
        settings_model
      ))
    ),
    target(
      "trend_tables",
      quote(summarise_report_trends(
        screen_by_year,
        screen_by_year_share,
        series_breaks,
        exposure_registry
      ))
    ),
    target(
      "outcome_tables",
      quote(summarise_report_outcomes(
        outcomes_pooled,
        described_outcomes,
        dataschema,
        settings_model
      ))
    ),
    target("fig_sample_grid", quote(plot_report_sample_grid(sample_grids))),
    target(
      "fig_screen_by_stage",
      quote(plot_report_pooled(
        screen_tables$by_stage[
          screen_tables$by_stage$variable_name != "st_tablet",
        ],
        "stage",
        "median",
        "measure",
        "Median hours a day"
      ))
    ),
    target(
      "fig_screen_by_period",
      quote(plot_report_pooled(
        trend_tables$periods[
          trend_tables$periods$variable_name != "st_tablet",
        ],
        "period",
        "",
        "measure",
        "Mean hours a day",
        "Collection years (five-year periods, by first year)",
        connect = TRUE
      ))
    ),
    target(
      "fig_outcomes_by_stage",
      quote(plot_report_pooled(
        outcome_tables$by_stage[outcome_tables$by_stage$in_figure, ],
        "stage",
        "prevalence",
        "outcome",
        "Prevalence",
        percent = TRUE
      ))
    ),
    target(
      "fig_outcomes_by_period",
      quote(plot_report_pooled(
        outcome_tables$by_period[outcome_tables$by_period$in_figure, ],
        "period",
        "prevalence",
        "outcome",
        "Prevalence",
        "Collection years (five-year periods, by first year)",
        percent = TRUE,
        connect = TRUE
      ))
    )
  )
}
