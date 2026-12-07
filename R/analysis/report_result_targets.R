#' Formatting targets for the results sections of a report
#'
#' Tables and figures that label and arrange the pooled results for a
#' reader: plain names, a reading order, effects on the contrast of 1
#' against 4 hours a day. They read only the pooled targets of
#' `analysis_targets()`, never a dataset's rows, and estimate nothing: a
#' number in them is a number of the results, rescaled or set beside
#' another. They are kept in their own function so that the analysis
#' targets are not touched when a table is rearranged.
#'
#' @param harmonise_plan The dataset plan rows that have a harmonisation
#'   mapping. With none, the pooled targets these read do not exist and
#'   the list is empty.
#' @return A list of targets.
report_result_targets <- function(harmonise_plan) {
  if (nrow(harmonise_plan) == 0) {
    return(list())
  }
  target <- function(name, command) {
    targets::tar_target_raw(name, command, packages = c("dplyr", "ggplot2"))
  }
  list(
    target(
      "result_tables",
      quote(summarise_report_results(
        results_development,
        outcome_registry,
        exposure_registry
      ))
    ),
    target(
      "contrast_tables",
      quote(summarise_report_contrasts(
        contrast_pairs,
        results_development,
        outcome_registry,
        exposure_registry
      ))
    ),
    target(
      "curve_tables",
      quote(summarise_report_curves(
        curves_development,
        breakpoints_pooled,
        list(
          sex = thresholds_by_sex,
          ses = thresholds_by_ses,
          school_stage = thresholds_by_age
        ),
        list(
          continuous_only = curves_continuous_only,
          measure_type = curves_by_measure_type
        ),
        outcome_registry,
        exposure_registry,
        dataschema
      ))
    ),
    target(
      "moderation_tables",
      quote(summarise_report_moderation(
        results_development,
        tree_by_stage,
        age_trends,
        outcome_registry,
        exposure_registry,
        settings_model
      ))
    ),
    target(
      "time_tables",
      quote(summarise_report_time(
        results_development,
        trend_development,
        outcome_registry,
        exposure_registry
      ))
    ),
    target(
      "robustness_tables",
      quote(summarise_report_robustness(
        sensitivity_comparison,
        leave_one_out_summary,
        results_development,
        model_spec,
        outcome_registry,
        exposure_registry,
        dataschema,
        settings_tree
      ))
    ),
    # Every screen measure against every family, then each family's
    # specific outcomes.
    target(
      "fig_results_families",
      quote(plot_report_forest(
        result_tables$families,
        row = "measure",
        panel = "family_label",
        settings = settings_tree
      ))
    ),
    target(
      "fig_results_specific",
      quote(plot_report_forests(
        result_tables$specific,
        by = "family_label",
        row = "outcome_label",
        panel = "measure",
        settings = settings_tree
      ))
    ),
    target(
      "fig_curves",
      quote(plot_report_curves(curve_tables$curves, settings_tree))
    ),
    # The association in each school stage, a figure for each family.
    target(
      "fig_by_stage",
      quote(plot_report_forests(
        moderation_tables$by_stage[
          moderation_tables$by_stage$level %in% "L0",
        ],
        by = "family_label",
        row = "stage",
        panel = "measure",
        settings = settings_tree
      ))
    ),
    # Each family estimate under every sensitivity model, a figure for
    # each screen measure.
    target(
      "fig_robustness",
      quote(plot_report_forests(
        robustness_tables$compared[
          robustness_tables$compared$level %in%
            "L0" &
            robustness_tables$compared$main_model %in%
              c("tier1_total", "tier2_content"),
        ],
        by = "measure",
        row = "variant",
        panel = "family_label",
        settings = settings_tree
      ))
    )
  )
}
