#' The analysis section of the pipeline
#'
#' Everything downstream of harmonisation (DR-0007). Per-dataset targets read
#' that dataset's harmonised table and its one-row `dataset_info`, so a new or
#' changed dataset reruns only its own targets and the combined targets they
#' feed. Nothing here names a dataset: the plan comes from the dataset specs.
#'
#' @param harmonise_plan The dataset plan rows that have a harmonisation
#'   mapping, with `dataset_key` and `dataset_id`.
#' @return A list of targets.
analysis_targets <- function(harmonise_plan) {
  shared <- list(
    targets::tar_target_raw("settings", quote(analysis_settings())),
    # Each stage reads only the settings it uses, so changing one threshold
    # reruns that stage and not every dataset's preparation.
    targets::tar_target_raw(
      "settings_prepare",
      quote(settings[bp_prepare_settings()])
    ),
    targets::tar_target_raw(
      "settings_summary",
      quote(settings[bp_summary_settings()])
    ),
    targets::tar_target_raw(
      "settings_model",
      quote(settings[bp_model_settings()])
    ),
    targets::tar_target_raw(
      "settings_fit",
      quote(settings[bp_fit_settings()])
    ),
    targets::tar_target_raw(
      "settings_longitudinal",
      quote(settings[bp_longitudinal_settings()])
    ),
    targets::tar_target_raw(
      "settings_curve",
      quote(settings[bp_curve_settings()])
    ),
    targets::tar_target_raw(
      "settings_simulation",
      quote(settings[c(bp_curve_settings(), "seed")])
    ),
    targets::tar_target_raw(
      "settings_imputation",
      quote(settings[bp_imputation_settings()])
    ),
    targets::tar_target_raw(
      "settings_imputed_model",
      quote(settings[bp_imputed_model_settings()])
    ),
    # One branch of each dataset's imputation per number, so raising the
    # number of imputations makes only the new ones.
    targets::tar_target_raw(
      "imputation_index",
      quote(seq_len(bp_imputations(settings)))
    ),
    # A dataset's imputations are fitted a few at a time, each group a
    # target of its own, so that a large dataset's fits spread over the
    # workers and an interrupted build loses one group, not all of them.
    targets::tar_target_raw(
      "imputation_groups",
      quote(split_imputations(imputation_index)),
      iteration = "list"
    ),
    targets::tar_target_raw(
      "settings_tree",
      quote(settings[bp_tree_settings()])
    ),
    targets::tar_target_raw(
      "dataset_spec_files",
      quote(list_dataset_spec_files()),
      format = "file"
    ),
    targets::tar_target_raw(
      "analysis_datasets_file",
      quote(bp_analysis_datasets_path()),
      format = "file"
    ),
    targets::tar_target_raw(
      "analysis_datasets",
      bquote(read_analysis_datasets(
        analysis_datasets_file,
        .(as.character(harmonise_plan$dataset_id))
      ))
    )
  )
  shared <- c(
    shared,
    list(
      targets::tar_target_raw(
        "development_cells_file",
        quote(bp_development_cells_path()),
        format = "file"
      ),
      targets::tar_target_raw(
        "development_cells",
        quote(read_development_cells(
          development_cells_file,
          outcome_registry,
          exposure_registry
        ))
      ),
      targets::tar_target_raw(
        "models_file",
        quote(bp_models_path()),
        format = "file"
      ),
      targets::tar_target_raw(
        "model_spec",
        quote(read_model_spec(models_file))
      ),
      targets::tar_target_raw(
        "hypotheses_file",
        quote(bp_hypotheses_path()),
        format = "file"
      ),
      targets::tar_target_raw(
        "hypotheses",
        quote(read_hypotheses(
          hypotheses_file,
          outcome_registry,
          exposure_registry
        ))
      ),
      # Every model's cells. Until the freeze these are the development
      # cells that fall in each model's sets, and nothing else is fitted.
      targets::tar_target_raw(
        "model_cells",
        quote(expand_model_cells(
          model_spec,
          outcome_registry,
          exposure_registry,
          development_cells,
          frozen = bp_specification_frozen()
        ))
      ),
      targets::tar_target_raw(
        "fit_cells",
        quote(dplyr::distinct(model_cells[
          model_cells$model_name %in% bp_stage1_models(),
          c("exposure", "outcome")
        ]))
      ),
      targets::tar_target_raw(
        "other_cells",
        quote(dplyr::distinct(model_cells[
          model_cells$model_name %in% "tier2_content_adjusted",
          c("exposure", "outcome")
        ]))
      ),
      targets::tar_target_raw(
        "sex_cells",
        quote(dplyr::distinct(model_cells[
          model_cells$model_name %in%
            c("moderation_sex", "moderation_sex_other"),
          c("exposure", "outcome")
        ]))
      ),
      targets::tar_target_raw(
        "ses_cells",
        quote(dplyr::distinct(model_cells[
          model_cells$model_name %in%
            c("moderation_ses", "moderation_ses_other"),
          c("exposure", "outcome")
        ]))
      ),
      targets::tar_target_raw(
        "longitudinal_cells",
        quote(dplyr::distinct(model_cells[
          model_cells$model_name %in% "longitudinal_lagged",
          c("exposure", "outcome")
        ]))
      ),
      targets::tar_target_raw(
        "dataset_outcomes_file",
        quote(bp_dataset_outcomes_path()),
        format = "file"
      ),
      targets::tar_target_raw(
        "dataset_outcomes",
        quote(read_dataset_outcomes(dataset_outcomes_file))
      ),
      targets::tar_target_raw(
        "series_breaks_file",
        quote(bp_series_breaks_path()),
        format = "file"
      ),
      targets::tar_target_raw(
        "series_breaks",
        quote(read_series_breaks(series_breaks_file, exposure_registry))
      ),
      targets::tar_target_raw(
        "publication_years_file",
        quote(bp_publication_years_path()),
        format = "file"
      ),
      targets::tar_target_raw(
        "publication_years",
        quote(read_publication_years(
          publication_years_file,
          analysis_datasets
        ))
      ),
      targets::tar_target_raw(
        "onestage_cell",
        quote(check_onestage_cell(settings$onestage_cell, development_cells))
      ),
      targets::tar_target_raw(
        "invariants_file",
        quote(bp_invariants_path()),
        format = "file"
      ),
      targets::tar_target_raw(
        "invariants",
        quote(read_registry_csv(invariants_file, bp_invariants_columns()))
      )
    )
  )
  # A variant changes the prepared tables and then fits, so it reads the
  # preparation step's settings as well as the imputed models'.
  shared <- c(
    shared,
    list(targets::tar_target_raw(
      "settings_variant",
      quote(settings[union(bp_imputed_model_settings(), bp_prepare_settings())])
    ))
  )
  # The cells of each sensitivity analysis fitted on changed prepared
  # tables: its own target, so a change to another model's cells does not
  # fit it again.
  refit_variants <- bp_refit_variants()
  shared <- c(
    shared,
    lapply(seq_len(nrow(refit_variants)), function(i) {
      targets::tar_target_raw(
        paste0("cells_", refit_variants$short[i]),
        bquote(dplyr::distinct(model_cells[
          model_cells$model_name %in% .(refit_variants$model_name[i]),
          c("exposure", "outcome")
        ]))
      )
    })
  )
  shared <- c(
    shared,
    list(targets::tar_target_raw(
      "cells_family",
      quote(dplyr::distinct(model_cells[
        model_cells$model_name %in% "covariates_family",
        c("exposure", "outcome")
      ]))
    )),
    list(targets::tar_target_raw(
      "cells_arms",
      quote(dplyr::distinct(model_cells[
        model_cells$model_name %in% "sens_all_arms",
        c("exposure", "outcome")
      ]))
    ))
,
    list(
      targets::tar_target_raw(
        "cells_negative",
        quote(dplyr::distinct(model_cells[
          model_cells$model_name %in% "negative_controls",
          c("exposure", "outcome")
        ]))
      ),
      targets::tar_target_raw(
        "cells_contrast",
        quote(dplyr::distinct(model_cells[
          model_cells$model_name %in% "tier2_content_contrast",
          c("exposure", "outcome")
        ]))
      ),
      targets::tar_target_raw(
        "cells_age",
        quote(dplyr::distinct(model_cells[
          model_cells$model_name %in% "moderation_age",
          c("exposure", "outcome")
        ]))
      ),
      targets::tar_target_raw(
        "cells_breakpoint",
        quote(dplyr::distinct(model_cells[
          model_cells$model_name %in% c("breakpoints", "sign_change"),
          c("exposure", "outcome")
        ]))
      ),
      # The curves fitted again for a check or within groups of children
      # share one set of cells: the models' own names are given to the
      # pooled curves.
      targets::tar_target_raw(
        "cells_curve",
        quote(dplyr::distinct(model_cells[
          model_cells$model_name %in% bp_curve_group_models(),
          c("exposure", "outcome")
        ]))
      ),
      # Curves within groups read the school stages as well.
      targets::tar_target_raw(
        "settings_strata",
        quote(settings[c(bp_curve_settings(), "school_stage_labels")])
      )
    )
  )
  if (nrow(harmonise_plan) == 0) {
    return(shared)
  }

  values <- tibble::tibble(
    dataset_key = harmonise_plan$dataset_key,
    dataset_id = as.character(harmonise_plan$dataset_id),
    harmonised = rlang::syms(paste0("harmonised_", harmonise_plan$dataset_key)),
    harmonisation_config = rlang::syms(
      paste0("harmonisation_config_", harmonise_plan$dataset_key)
    ),
    resource_index = rlang::syms(
      paste0("resource_index_", harmonise_plan$dataset_key)
    ),
    has_exceptions = vapply(
      as.character(harmonise_plan$dataset_id),
      function(id) length(find_analysis_exceptions(id)) > 0,
      logical(1)
    )
  )
  row_level <- targets::tar_resources(
    qs = targets::tar_resources_qs(nthreads = 4L),
    crew = targets::tar_resources_crew(controller = "row_level")
  )
  # The targets that fit or count on a prepared dataset run in a wider pool.
  model_level <- targets::tar_resources(
    qs = targets::tar_resources_qs(nthreads = 4L),
    crew = targets::tar_resources_crew(controller = "model")
  )
  # Three targets per dataset read row-level data: the summaries, the
  # prepared tables and their review. Keeping it to three bounds how many
  # copies of one dataset are in memory at once. They are transient, with a
  # garbage collection first, so a worker does not keep each dataset it has
  # loaded for the rest of the run, and they run in the small `row_level`
  # worker pool.
  # A family of fits on imputed data: the imputations fitted in groups,
  # one branch a group, then combined by Rubin's rules. `...` goes to
  # `fit_stage1_imputations()`.
  imputed_fits <- function(name, cells, ...) {
    fits <- paste0(name, "_fits")
    command <- bquote(fit_stage1_imputations(
      prepared,
      bind_imputations(imputed),
      imputation_review,
      imputation_groups,
      .(cells),
      outcome_registry,
      dataschema,
      settings_imputed_model
    ))
    list(
      targets::tar_target_raw(
        fits,
        as.call(c(as.list(command), list(...))),
        pattern = quote(map(imputation_groups)),
        iteration = "list",
        # Each worker reads the dataset itself. Left to the default, a
        # branch over a fixed list has its data loaded by the main process
        # and sent to the worker, and the main process then holds a copy
        # of the dataset for every branch waiting to start.
        retrieval = "worker",
        memory = "transient",
        garbage_collection = TRUE,
        resources = model_level
      ),
      targets::tar_target_raw(
        name,
        bquote(combine_stage1_imputations(.(as.name(fits)), imputation_index)),
        memory = "transient",
        garbage_collection = TRUE,
        resources = model_level
      )
    )
  }
  # A sensitivity analysis fitted on changed prepared tables: the first
  # tier in groups of imputations, as the main fits are, then combined, or
  # the main model's slopes where the variant changes nothing.
  variant_fits <- function(short, variant) {
    fits <- paste0("stage1_", short, "_fits")
    cells <- as.name(paste0("cells_", short))
    list(
      targets::tar_target_raw(
        fits,
        bquote(fit_stage1_variant(
          prepared,
          .(variant),
          exceptions,
          bind_imputations(imputed),
          imputation_review,
          imputation_groups,
          .(cells),
          outcome_registry,
          exposure_registry,
          dataschema,
          settings_variant,
          over_limit = .(
            if (variant == "implausible_retained") quote(over_limit)
          )
        )),
        pattern = quote(map(imputation_groups)),
        iteration = "list",
        retrieval = "worker",
        memory = "transient",
        garbage_collection = TRUE,
        resources = model_level
      ),
      targets::tar_target_raw(
        paste0("stage1_", short),
        bquote(combine_stage1_variant(
          .(as.name(fits)),
          imputation_index,
          stage1_imputed,
          .(cells)
        )),
        memory = "transient",
        garbage_collection = TRUE,
        resources = model_level
      )
    )
  }
  per_dataset <- tarchetypes::tar_map(
    values = values,
    names = "dataset_key",
    lapply(seq_len(nrow(refit_variants)), function(i) {
      variant_fits(refit_variants$short[i], refit_variants$variant[i])
    }),
    targets::tar_target_raw(
      "dataset_info",
      quote(analysis_dataset_info(analysis_datasets, dataset_id))
    ),
    targets::tar_target_raw(
      "dataset_summary",
      quote(summarise_dataset(
        harmonised,
        dataset_info,
        dataschema,
        invariants,
        exposure_registry,
        settings_summary
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = row_level
    ),
    # The values over the plausibility limit, for the sensitivity analysis
    # that keeps them: read from the harmonised rows, so it runs with the
    # targets that load whole datasets.
    targets::tar_target_raw(
      "over_limit",
      quote(list_over_limit(
        harmonised,
        dataset_info,
        exposure_registry,
        exceptions,
        settings_prepare
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = row_level
    ),
    targets::tar_target_raw(
      "exceptions_file",
      # `has_exceptions` is worked out when the pipeline is defined, so adding
      # or removing a dataset's file changes this target's command and it
      # reruns; a file target with no path would otherwise never notice.
      quote(find_analysis_exceptions(dataset_id, has_exceptions)),
      format = "file"
    ),
    targets::tar_target_raw(
      "exceptions",
      quote(read_analysis_exceptions(
        exceptions_file,
        dataschema,
        outcome_registry
      ))
    ),
    targets::tar_target_raw(
      "prepared",
      quote(prepare_analysis_data(
        harmonised,
        dataset_info,
        outcome_registry,
        exposure_registry,
        derivation_registry,
        dataschema,
        exceptions,
        settings_prepare,
        total_status = total_mapping_status(harmonisation_config$variables)
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = row_level
    ),
    targets::tar_target_raw(
      "stage1",
      quote(fit_stage1(
        prepared,
        fit_cells,
        outcome_registry,
        dataschema,
        settings_fit
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    targets::tar_target_raw(
      "curves",
      quote(fit_stage1_curves(
        prepared,
        fit_cells,
        outcome_registry,
        dataschema,
        settings_curve
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    targets::tar_target_raw(
      "cell_counts",
      quote(count_cells(
        prepared,
        outcome_registry,
        exposure_registry,
        dataschema,
        settings_model
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    targets::tar_target_raw(
      "stage1_adjusted",
      quote(fit_stage1(
        prepared,
        fit_cells,
        outcome_registry,
        dataschema,
        settings_fit,
        tiers = 2:3
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    targets::tar_target_raw(
      "stage1_other",
      quote(fit_stage1(
        prepared,
        other_cells,
        outcome_registry,
        dataschema,
        settings_fit,
        adjust_other = TRUE
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    targets::tar_target_raw(
      "longitudinal",
      quote(fit_stage1_longitudinal(
        prepared,
        longitudinal_cells,
        outcome_registry,
        exposure_registry,
        dataschema,
        series_breaks,
        settings_longitudinal
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    targets::tar_target_raw(
      "imputed",
      quote(impute_dataset(
        prepared,
        outcome_registry,
        exposure_registry,
        imputation_index,
        settings_imputation
      )),
      pattern = quote(map(imputation_index)),
      iteration = "list",
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    targets::tar_target_raw(
      "imputation_review",
      quote(review_imputation(
        prepared,
        bind_imputations(imputed),
        outcome_registry,
        exposure_registry,
        settings_imputation
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    imputed_fits("stage1_imputed", quote(fit_cells), tiers = 1:3),
    imputed_fits(
      "stage1_other_imputed",
      quote(other_cells),
      adjust_other = TRUE
    ),
    # The family tier (DR-0015), a sensitivity analysis: tier 2 and the
    # family covariates each unit records.
    imputed_fits("stage1_family_imputed", quote(cells_family), tiers = 4L),
    # Negative-control outcomes (Step 14): the main model with an outcome
    # that precedes any screen use.
    imputed_fits("stage1_negative_imputed", quote(cells_negative)),
    # The contrasts between content classes (H2, DR-0021) and the units
    # split into school-stage bands (moderation by age): fitted in groups
    # of imputations, as the main fits are, then combined.
    lapply(
      list(
        list(
          name = "stage1_contrast",
          fit = quote(fit_contrast_imputations(
            prepared,
            bind_imputations(imputed),
            imputation_review,
            imputation_groups,
            cells_contrast,
            outcome_registry,
            dataschema,
            settings_imputed_model
          )),
          combine = quote(combine_stage1_imputations(
            stage1_contrast_fits,
            imputation_index
          ))
        ),
        list(
          name = "stage1_age",
          fit = quote(fit_stage1_stage_split(
            prepared,
            bind_imputations(imputed),
            imputation_review,
            imputation_groups,
            cells_age,
            outcome_registry,
            dataschema,
            settings_imputed_model
          )),
          combine = quote(combine_stage_split(
            stage1_age_fits,
            imputation_index,
            stage1_imputed,
            cells_age
          ))
        )
      ),
      function(model) {
        list(
          targets::tar_target_raw(
            paste0(model$name, "_fits"),
            model$fit,
            pattern = quote(map(imputation_groups)),
            iteration = "list",
            retrieval = "worker",
            memory = "transient",
            garbage_collection = TRUE,
            resources = model_level
          ),
          targets::tar_target_raw(
            model$name,
            model$combine,
            memory = "transient",
            garbage_collection = TRUE,
            resources = model_level
          )
        )
      }
    ),
    # The piecewise model (H3): two joined lines in each unit, at each
    # breakpoint of a grid.
    targets::tar_target_raw(
      "breakpoint_fits",
      quote(fit_stage1_breakpoints(
        prepared,
        cells_breakpoint,
        outcome_registry,
        dataschema,
        settings_curve,
        grid = bp_breakpoint_grid()
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    # The check on band effects: curves where screen use was recorded as a
    # continuous measure only.
    targets::tar_target_raw(
      "curves_continuous",
      quote(fit_stage1_curves(
        vary_prepared(
          prepared,
          "continuous_exposure_only",
          exposure_registry,
          outcome_registry,
          exceptions,
          settings_variant
        ),
        cells_curve,
        outcome_registry,
        dataschema,
        settings_curve
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    # Curves within groups of a unit's children, for the threshold
    # duration by sex, socioeconomic position and school stage (RQ5).
    lapply(c("sex", "ses", "school_stage"), function(by) {
      targets::tar_target_raw(
        paste0("curves_by_", by),
        bquote(fit_stage1_curves_by(
          prepared,
          cells_curve,
          outcome_registry,
          dataschema,
          settings_strata,
          by = .(by)
        )),
        memory = "transient",
        garbage_collection = TRUE,
        resources = model_level
      )
    }),
    imputed_fits("stage1_sex_imputed", quote(sex_cells), moderator = "sex"),
    imputed_fits("stage1_ses_imputed", quote(ses_cells), moderator = "ses"),
    targets::tar_target_raw(
      "panel_pairs",
      quote(describe_panel_pairs(
        prepared,
        unique(longitudinal_cells$exposure)
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    targets::tar_target_raw(
      "total_items",
      quote(list_total_items(prepared)),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    targets::tar_target_raw(
      "slope_correlations",
      quote(stage1_correlations(
        prepared,
        fit_cells,
        outcome_registry,
        settings_tree
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = model_level
    ),
    targets::tar_target_raw(
      "descriptives",
      quote(describe_dataset(
        prepared,
        outcome_registry,
        exposure_registry,
        settings_model
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = row_level
    ),
    targets::tar_target_raw(
      "resource_count",
      quote(count_resources(resource_index, dataset_id))
    ),
    targets::tar_target_raw(
      "mapping_count",
      quote(count_mapping(harmonisation_config$variables, dataset_id))
    ),
    targets::tar_target_raw(
      "onestage_rows",
      quote(extract_cell_rows(
        prepared,
        onestage_cell[["exposure"]],
        onestage_cell[["outcome"]]
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = row_level
    ),
    targets::tar_target_raw(
      "mapping_status",
      quote(list_mapping_status(harmonisation_config$variables, dataset_id))
    ),
    targets::tar_target_raw(
      "prepared_review",
      quote(review_prepared(
        prepared,
        harmonisation_config$variables,
        outcome_registry,
        settings_prepare
      )),
      memory = "transient",
      garbage_collection = TRUE,
      resources = row_level
    )
  )

  # The sensitivity analysis that keeps every trial arm, with the arm as a
  # covariate: only the trials are prepared, imputed and fitted again, and
  # which datasets those are is read from their mappings when the pipeline
  # is defined.
  trials <- find_trial_datasets(values$dataset_id)
  arm_values <- values[values$dataset_id %in% trials, ]
  arm_values$arm_info <- rlang::syms(
    paste0("dataset_info_", arm_values$dataset_key)
  )
  arm_values$arm_exceptions <- rlang::syms(
    paste0("exceptions_", arm_values$dataset_key)
  )
  per_trial <- if (nrow(arm_values) == 0) {
    NULL
  } else {
    tarchetypes::tar_map(
      values = arm_values,
      names = "dataset_key",
      targets::tar_target_raw(
        "prepared_arms",
        quote(prepare_analysis_data(
          harmonised,
          arm_info,
          outcome_registry,
          exposure_registry,
          derivation_registry,
          dataschema,
          arm_exceptions,
          settings_prepare,
          total_status = total_mapping_status(harmonisation_config$variables),
          all_arms = TRUE
        )),
        memory = "transient",
        garbage_collection = TRUE,
        resources = row_level
      ),
      targets::tar_target_raw(
        "imputed_arms",
        quote(impute_dataset(
          prepared_arms,
          outcome_registry,
          exposure_registry,
          imputation_index,
          settings_imputation
        )),
        pattern = quote(map(imputation_index)),
        iteration = "list",
        memory = "transient",
        garbage_collection = TRUE,
        resources = model_level
      ),
      targets::tar_target_raw(
        "imputation_review_arms",
        quote(review_imputation(
          prepared_arms,
          bind_imputations(imputed_arms),
          outcome_registry,
          exposure_registry,
          settings_imputation
        )),
        memory = "transient",
        garbage_collection = TRUE,
        resources = model_level
      ),
      targets::tar_target_raw(
        "stage1_arms_fits",
        quote(fit_stage1_imputations(
          prepared_arms,
          bind_imputations(imputed_arms),
          imputation_review_arms,
          imputation_groups,
          cells_arms,
          outcome_registry,
          dataschema,
          settings_imputed_model,
          tiers = 1L,
          extra_covariates = "rct_arm"
        )),
        pattern = quote(map(imputation_groups)),
        iteration = "list",
        retrieval = "worker",
        memory = "transient",
        garbage_collection = TRUE,
        resources = model_level
      ),
      targets::tar_target_raw(
        "stage1_arms",
        quote(combine_stage1_imputations(stage1_arms_fits, imputation_index)),
        memory = "transient",
        garbage_collection = TRUE,
        resources = model_level
      )
    )
  }

  bind <- function(name, from, part) {
    tarchetypes::tar_combine_raw(
      name,
      per_dataset[[from]],
      command = bquote(bind_part(list(!!!.x), .(part)))
    )
  }
  summaries <- function(name, part) bind(name, "dataset_summary", part)
  reviews_of_imputation <- function(name, part) {
    bind(name, "imputation_review", part)
  }
  imputed_tree <- function(name, tier) {
    targets::tar_target_raw(
      name,
      bquote(pool_tree(
        stage1_imputed_all[stage1_imputed_all$tier %in% .(tier), ],
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    )
  }
  # A sensitivity analysis that pools a subset of the fitted slopes again
  # (`select_variant_slopes()`), so it adds no stage 1 fitting. `main` is
  # the tree pooled from all of the slopes.
  variant_tree <- function(name, variant, slopes, main) {
    targets::tar_target_raw(
      name,
      bquote(pool_variant_tree(
        .(slopes),
        .(variant),
        .(main),
        described_units,
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    )
  }
  primary_slopes <- quote(stage1_imputed_all[stage1_imputed_all$tier %in% 1L, ])
  reviews <- function(name, part) bind(name, "prepared_review", part)
  combined <- list(
    tarchetypes::tar_combine_raw(
      "data_manifest",
      per_dataset[["dataset_summary"]],
      command = quote(combine_data_manifest(bind_part(list(!!!.x), "manifest")))
    ),
    # The report's recorded manifest, and the datasets added, removed or
    # changed since. Whether the file exists is worked out when the
    # pipeline is defined, so recording it for the first time is noticed.
    targets::tar_target_raw(
      "report_manifest_file",
      substitute(
        find_recorded_manifest(has_manifest = recorded),
        list(recorded = length(find_recorded_manifest()) > 0)
      ),
      format = "file"
    ),
    targets::tar_target_raw(
      "manifest_changes",
      quote(compare_data_manifest(
        data_manifest,
        report_manifest_file,
        required = bp_specification_frozen()
      ))
    ),
    summaries("grain_all", "grain"),
    summaries("numeric_summary_all", "numeric_summary"),
    summaries("level_summary_all", "level_summary"),
    summaries("unit_summary_all", "unit_summary"),
    summaries("unit_counts_all", "unit_counts"),
    summaries("invariant_check_all", "invariant_check"),
    summaries("day_check_all", "day_check"),
    reviews("analysis_row_audit", "row_audit"),
    reviews("rows_dropped_all", "dropped"),
    reviews("prepared_summary_all", "summary"),
    reviews("prepared_flags_all", "flags"),
    bind("described_screen", "descriptives", "screen"),
    bind("described_week", "descriptives", "week"),
    bind("described_relations", "descriptives", "relations"),
    bind("described_outcomes", "descriptives", "outcomes"),
    bind("described_units", "descriptives", "units"),
    targets::tar_target_raw(
      "screen_pooled",
      quote(pool_descriptives(
        described_screen,
        described_units,
        settings_model
      ))
    ),
    targets::tar_target_raw(
      "series_breaks_unused",
      quote(check_series_breaks(
        series_breaks,
        described_units,
        described_screen,
        exposure_registry
      ))
    ),
    targets::tar_target_raw(
      "screen_by_year",
      quote(trend_across_datasets(
        described_screen,
        described_units,
        exposure_registry,
        series_breaks,
        "mean",
        settings_model
      ))
    ),
    targets::tar_target_raw(
      "screen_by_year_share",
      quote(trend_across_datasets(
        described_screen,
        described_units,
        exposure_registry,
        series_breaks,
        "share_2plus",
        settings_model
      ))
    ),
    targets::tar_target_raw(
      "week_pooled",
      quote(pool_unit_table(
        described_week,
        c("mean_weekday", "mean_weekend", "share_more_on_weekend"),
        "exposure",
        settings_model
      ))
    ),
    targets::tar_target_raw(
      "relations_pooled",
      quote(pool_unit_table(
        described_relations,
        c("spearman", "share_both"),
        c("variable_a", "variable_b"),
        settings_model
      ))
    ),
    targets::tar_target_raw(
      "outcomes_pooled",
      quote(pool_unit_table(
        described_outcomes,
        "prevalence",
        c("variable_name", "grouping", "group"),
        settings_model
      ))
    ),
    targets::tar_target_raw(
      "dataset_outcome_flow",
      quote(summarise_dataset_outcomes(dataset_outcomes, data_manifest))
    ),
    targets::tar_target_raw(
      "dataset_table",
      quote(summarise_dataset_table(
        described_units,
        mapping_counts,
        dataset_citations
      ))
    ),
    targets::tar_target_raw(
      "measured",
      quote(summarise_measured(
        analysis_row_audit,
        outcome_registry,
        exposure_registry
      ))
    ),
    tarchetypes::tar_combine_raw(
      "resource_counts",
      per_dataset[["resource_count"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    tarchetypes::tar_combine_raw(
      "mapping_counts",
      per_dataset[["mapping_count"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    targets::tar_target_raw(
      "work_scale",
      quote(summarise_work_scale(
        resource_counts,
        mapping_counts,
        dataschema,
        data_manifest,
        prepared_summary_all
      ))
    ),
    tarchetypes::tar_combine_raw(
      "stage1_all",
      per_dataset[["stage1"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    tarchetypes::tar_combine_raw(
      "curves_all",
      per_dataset[["curves"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    targets::tar_target_raw(
      "curves_development",
      quote(pool_curve_cells(curves_all, settings_curve, outcome_registry))
    ),
    tarchetypes::tar_combine_raw(
      "curves_continuous_all",
      per_dataset[["curves_continuous"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    targets::tar_target_raw(
      "curves_continuous_only",
      quote(pool_curve_cells(
        curves_continuous_all,
        settings_curve,
        outcome_registry
      ))
    ),
    # The main curves pooled within each way of measuring screen use.
    targets::tar_target_raw(
      "curves_by_measure_type",
      quote(pool_curve_strata(
        label_curve_units(
          dplyr::semi_join(
            curves_all,
            cells_curve,
            by = c("exposure", "outcome")
          ),
          described_units,
          "measure_type"
        ),
        settings_curve,
        outcome_registry
      ))
    ),
    # The simulation runs its replicates in processes of its own.
    targets::tar_target_raw(
      "curve_simulation",
      quote(simulate_curve_recovery(
        onestage_rows_all,
        described_units,
        reps = 200L,
        settings = settings_simulation,
        cores = bp_simulation_cores()
      ))
    ),
    targets::tar_target_raw(
      "curve_simulation_summary",
      quote(summarise_curve_recovery(curve_simulation))
    ),
    tarchetypes::tar_combine_raw(
      "cell_counts_all",
      per_dataset[["cell_counts"]],
      command = quote(bind_part(list(!!!.x), "cells"))
    ),
    tarchetypes::tar_combine_raw(
      "cell_units_all",
      per_dataset[["cell_counts"]],
      command = quote(bind_part(list(!!!.x), "units"))
    ),
    targets::tar_target_raw(
      "feasibility",
      quote(summarise_feasibility(
        cell_counts_all,
        cell_units_all,
        described_units,
        outcome_registry,
        exposure_registry,
        analysis_datasets,
        mapping_status_all,
        settings_model
      ))
    ),
    tarchetypes::tar_combine_raw(
      "stage1_adjusted_all",
      per_dataset[["stage1_adjusted"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    targets::tar_target_raw(
      "tiers_development",
      quote(compare_stage2_tiers(
        stage1_all,
        stage1_adjusted_all,
        fit_cells,
        settings_model
      ))
    ),
    tarchetypes::tar_combine_raw(
      "total_items_all",
      per_dataset[["total_items"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    tarchetypes::tar_combine_raw(
      "slope_correlations_all",
      per_dataset[["slope_correlations"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    tarchetypes::tar_combine_raw(
      "onestage_rows_all",
      per_dataset[["onestage_rows"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    # The one-stage model holds several gigabytes while it fits, so it takes
    # a place in the small pool with the targets that load whole datasets.
    targets::tar_target_raw(
      "onestage_check",
      quote(fit_onestage_check(
        onestage_rows_all,
        c(settings_model, settings["onestage_trigger"])
      )),
      resources = row_level
    ),
    targets::tar_target_raw(
      "stage2_development",
      quote(pool_stage2_cells(stage1_all, fit_cells, settings_model))
    ),
    targets::tar_target_raw(
      "tree_development",
      quote(pool_tree(
        stage1_all,
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    ),
    tarchetypes::tar_combine_raw(
      "stage1_other_all",
      per_dataset[["stage1_other"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    targets::tar_target_raw(
      "tree_other",
      quote(pool_tree(
        stage1_other_all,
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    ),
    targets::tar_target_raw(
      "tree_tier2",
      quote(pool_tree(
        stage1_adjusted_all[stage1_adjusted_all$tier %in% 2L, ],
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    ),
    targets::tar_target_raw(
      "tree_tier3",
      quote(pool_tree(
        stage1_adjusted_all[stage1_adjusted_all$tier %in% 3L, ],
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    ),
    tarchetypes::tar_combine_raw(
      "panel_pairs_all",
      per_dataset[["panel_pairs"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    tarchetypes::tar_combine_raw(
      "longitudinal_all",
      per_dataset[["longitudinal"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    targets::tar_target_raw(
      "longitudinal_development",
      quote(pool_longitudinal(
        longitudinal_all,
        longitudinal_cells,
        outcome_registry,
        settings_tree
      ))
    ),
    reviews_of_imputation("imputation_units_all", "units"),
    reviews_of_imputation("imputation_levels_all", "levels"),
    tarchetypes::tar_combine_raw(
      "stage1_imputed_all",
      per_dataset[["stage1_imputed"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    tarchetypes::tar_combine_raw(
      "stage1_other_imputed_all",
      per_dataset[["stage1_other_imputed"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    # The models of moderation by sex and by socioeconomic position
    # (DR-0021): each row is a difference between two groups' slopes.
    tarchetypes::tar_combine_raw(
      "stage1_sex_imputed_all",
      per_dataset[["stage1_sex_imputed"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    tarchetypes::tar_combine_raw(
      "stage1_ses_imputed_all",
      per_dataset[["stage1_ses_imputed"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    targets::tar_target_raw(
      "tree_sex_imputed",
      quote(pool_tree(
        stage1_sex_imputed_all,
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    ),
    targets::tar_target_raw(
      "tree_ses_imputed",
      quote(pool_tree(
        stage1_ses_imputed_all,
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    ),
    targets::tar_target_raw(
      "imputation_summary",
      quote(summarise_imputation(
        imputation_units_all,
        dplyr::bind_rows(stage1_imputed_all, stage1_other_imputed_all),
        dplyr::bind_rows(stage1_all, stage1_adjusted_all, stage1_other_all)
      ))
    ),
    targets::tar_target_raw(
      "stage2_imputed",
      quote(pool_stage2_cells(
        stage1_imputed_all[stage1_imputed_all$tier %in% 1L, ],
        fit_cells,
        settings_model
      ))
    ),
    imputed_tree("tree_imputed", 1L),
    imputed_tree("tree_imputed_tier2", 2L),
    imputed_tree("tree_imputed_tier3", 3L),
    targets::tar_target_raw(
      "tree_other_imputed",
      quote(pool_tree(
        stage1_other_imputed_all,
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    ),
    variant_tree(
      "tree_total_partial_excluded",
      "total_partial_excluded",
      primary_slopes,
      quote(tree_imputed)
    ),
    variant_tree(
      "tree_total_dedicated",
      "total_dedicated_only",
      primary_slopes,
      quote(tree_imputed)
    ),
    variant_tree(
      "tree_other_partial_excluded",
      "other_partial_excluded",
      quote(stage1_other_imputed_all),
      quote(tree_other_imputed)
    ),
    variant_tree(
      "tree_binary_excluded",
      "binary_rows_excluded",
      primary_slopes,
      quote(tree_imputed)
    ),
    # Rows mapped as compatible only, where five or more datasets remain.
    targets::tar_target_raw(
      "tree_compatible_only",
      bquote(pool_variant_tree(
        .(primary_slopes),
        "compatible_only",
        tree_imputed,
        described_units,
        outcome_registry,
        slope_correlations_all,
        settings_tree,
        mapping_status = mapping_status_all,
        total_items = total_items_all,
        min_datasets = 5L,
        derivations = derivation_registry
      ))
    ),
    # Without the datasets whose collection year is a publication's.
    targets::tar_target_raw(
      "tree_year_recorded",
      bquote(pool_variant_tree(
        .(primary_slopes),
        "year_fallback_excluded",
        tree_imputed,
        described_units,
        outcome_registry,
        slope_correlations_all,
        settings_tree,
        excluded_datasets = publication_years$dataset_id
      ))
    ),
    # Study as a fixed effect: one mean across datasets.
    targets::tar_target_raw(
      "tree_fixed_study",
      bquote(pool_tree(
        .(primary_slopes),
        outcome_registry,
        slope_correlations_all,
        c(settings_tree, list(tree_fixed_study = TRUE))
      ))
    ),
    # The total as an average of each unit's content-class slopes.
    targets::tar_target_raw(
      "tree_class_average",
      bquote(mark_rows_gone(
        pool_tree(
          average_class_slopes(
            .(primary_slopes),
            unique(model_cells$exposure[
              model_cells$model_name %in% "sens_total_class_average"
            ]),
            settings_tree
          ),
          outcome_registry,
          slope_correlations_all,
          settings_tree
        ),
        tree_imputed[tree_imputed$exposure %in% bp_total_exposure(), ]
      ))
    ),
    # Each headline estimate without each dataset in turn: one branch per
    # exposure, since every one pools its families many times over.
    targets::tar_target_raw(
      "leave_one_out_exposures",
      quote(unique(model_cells$exposure[
        model_cells$model_name %in% "sens_leave_one_out"
      ]))
    ),
    targets::tar_target_raw(
      "leave_one_out",
      quote(pool_leave_one_out(
        stage1_imputed_all[
          stage1_imputed_all$tier %in%
            1L &
            stage1_imputed_all$exposure %in% leave_one_out_exposures,
        ],
        outcome_registry,
        slope_correlations_all,
        settings_tree
      )),
      pattern = quote(map(leave_one_out_exposures))
    ),
    targets::tar_target_raw(
      "leave_one_out_summary",
      quote(summarise_leave_one_out(
        leave_one_out,
        tree_imputed,
        data_manifest
      ))
    ),
    # One table of every model built so far, with p, q and equivalence
    # tests. Before the freeze it holds development results only. The
    # models are fitted on imputed data, with the primary models and the
    # third covariate tier on complete cases beside them (DR-0019); the
    # longitudinal strand is on complete cases for now.
    targets::tar_target_raw(
      "results_development",
      quote(assemble_results(
        dplyr::bind_rows(
          label_models(
            tree_imputed,
            model_cells,
            setdiff(bp_stage1_models(), "report_rows")
          ),
          dplyr::mutate(
            tree_by_datasets(
              label_models(
                tree_imputed,
                model_cells,
                c("tier1_total", "tier2_content")
              ),
              settings_tree
            ),
            model_name = "sens_family_by_datasets"
          ),
          dplyr::mutate(
            tree_other_imputed,
            model_name = "tier2_content_adjusted"
          ),
          label_models(tree_imputed_tier2, model_cells, "covariates_tier2"),
          label_models(tree_imputed_tier3, model_cells, "covariates_tier3"),
          label_models(
            tree_tier3,
            model_cells,
            "covariates_tier3_complete_case"
          ),
          dplyr::mutate(
            label_models(
              tree_development,
              model_cells,
              c("tier1_total", "tier2_content")
            ),
            model_name = "sens_complete_case"
          ),
          label_models(
            tree_total_partial_excluded,
            model_cells,
            "sens_total_partial_excluded"
          ),
          label_models(
            tree_total_dedicated,
            model_cells,
            "sens_total_dedicated"
          ),
          dplyr::mutate(
            tree_other_partial_excluded,
            model_name = "sens_other_partial_excluded"
          ),
          label_models(
            tree_binary_excluded,
            model_cells,
            "sens_binary_excluded"
          ),
          label_models(
            tree_compatible_only,
            model_cells,
            "sens_compatible_only"
          ),
          label_models(tree_fixed_study, model_cells, "sens_fixed_study"),
          variant_trees,
          label_models(
            tree_year_recorded,
            model_cells,
            "sens_year_fallback_excluded"
          ),
          dplyr::mutate(
            tree_class_average,
            model_name = "sens_total_class_average"
          ),
          longitudinal_development$tree,
          support_location,
          label_moderation(
            tree_sex_imputed,
            model_cells,
            outcome_registry,
            "moderation_sex",
            "sex"
          ),
          label_moderation(
            tree_ses_imputed,
            model_cells,
            outcome_registry,
            "moderation_ses",
            "ses"
          )
        ),
        dplyr::bind_rows(
          label_models(
            stage2_imputed,
            model_cells,
            bp_stage1_models()
          ),
          longitudinal_development$cells,
          dplyr::mutate(stage2_negative, model_name = "negative_controls"),
          support_rare_binary
        ),
        model_spec,
        hypotheses,
        outcome_registry,
        settings_tree,
        frozen = bp_specification_frozen(),
        tests = keep_model_exposures(
          dplyr::bind_rows(
            moderator_tests(
              dplyr::bind_rows(moderation_development, moderation_family),
              trend_development
            ),
            lag_tests(longitudinal_by_lag),
            contrast_tests,
            age_tests(age_trends),
            breakpoint_tests(breakpoints_pooled)
          ),
          model_cells
        ),
        seen = development_cells
      ))
    ),
    # The robustness table: each sensitivity row beside its main row.
    targets::tar_target_raw(
      "sensitivity_comparison",
      quote(compare_sensitivity(
        results_development,
        sensitivity_pairs(model_spec)
      ))
    ),
    tarchetypes::tar_combine_raw(
      "mapping_status_all",
      per_dataset[["mapping_status"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    targets::tar_target_raw(
      "moderation_development",
      quote(moderate_tree(
        stage1_all,
        described_units,
        outcome_registry,
        slope_correlations_all,
        mapping_status_all,
        analysis_datasets,
        settings_tree
      ))
    ),
    # Whether the longitudinal slopes differ with the gap between waves.
    targets::tar_target_raw(
      "longitudinal_by_lag",
      quote(trend_by_lag(longitudinal_all, outcome_registry, settings_tree))
    ),
    # The same moderators within a family, across its specific outcomes.
    targets::tar_target_raw(
      "moderation_family",
      quote(moderate_tree(
        stage1_all,
        described_units,
        outcome_registry,
        slope_correlations_all,
        mapping_status_all,
        analysis_datasets,
        settings_tree,
        levels = "L0"
      ))
    ),
    # The year trend up the outcome tree reads the tree's settings and the
    # year rules of the model settings.
    targets::tar_target_raw(
      "trend_development",
      quote(trend_tree(
        stage1_all,
        described_units,
        outcome_registry,
        exposure_registry,
        series_breaks,
        slope_correlations_all,
        utils::modifyList(settings_model, settings_tree)
      ))
    ),
    # The same trend without the datasets whose year is a publication's,
    # which are the least certain years, and the two side by side.
    targets::tar_target_raw(
      "trend_year_recorded",
      quote(trend_tree(
        stage1_all[!stage1_all$dataset_id %in% publication_years$dataset_id, ],
        described_units,
        outcome_registry,
        exposure_registry,
        series_breaks,
        slope_correlations_all,
        utils::modifyList(settings_model, settings_tree)
      ))
    ),
    targets::tar_target_raw(
      "year_trend_comparison",
      quote(compare_year_trends(trend_development, trend_year_recorded))
    ),
    targets::tar_target_raw(
      "year_moderation_development",
      quote(moderate_by_year(
        stage1_all,
        described_units,
        exposure_registry,
        series_breaks,
        settings_model
      ))
    ),
    targets::tar_target_raw(
      "derived_codebook",
      quote(derived_variable_codebook(derivation_registry, settings))
    ),
    targets::tar_target_raw(
      "violations",
      quote(check_analysis_data(
        numeric_summary_all,
        level_summary_all,
        grain_all,
        invariant_check_all,
        day_check_all,
        invariants,
        dataschema,
        exposure_registry
      ))
    ),
    targets::tar_target_raw(
      "coverage",
      quote(summarise_coverage(
        numeric_summary_all,
        level_summary_all,
        grain_all,
        dataschema
      ))
    ),
    targets::tar_target_raw(
      "missingness",
      quote(summarise_missingness(unit_counts_all, unit_summary_all))
    ),
    targets::tar_target_raw(
      "dataset_flow",
      bquote(summarise_dataset_flow(
        dataset_spec_files,
        .(as.character(harmonise_plan$dataset_id)),
        data_manifest
      ))
    )
  )

  reports <- list(
    tarchetypes::tar_quarto_raw(
      "report_data_health",
      path = fs::path(bp_analysis_reports_dir(), "data_health.qmd")
    ),
    tarchetypes::tar_quarto_raw(
      "report_harmonisation_diagnostics",
      path = fs::path(
        bp_analysis_reports_dir(),
        "harmonisation_diagnostics.qmd"
      )
    ),
    tarchetypes::tar_quarto_raw(
      "report_preparation",
      path = fs::path(bp_analysis_reports_dir(), "preparation.qmd")
    ),
    tarchetypes::tar_quarto_raw(
      "report_descriptives",
      path = fs::path(bp_analysis_reports_dir(), "descriptives.qmd")
    ),
    tarchetypes::tar_quarto_raw(
      "report_feasibility",
      path = fs::path(bp_analysis_reports_dir(), "feasibility.qmd")
    ),
    tarchetypes::tar_quarto_raw(
      "report_imputation",
      path = fs::path(bp_analysis_reports_dir(), "imputation.qmd")
    ),
    tarchetypes::tar_quarto_raw(
      "report_thin_slice",
      path = fs::path(bp_analysis_reports_dir(), "thin_slice.qmd")
    )
  )

  # Each refitted sensitivity analysis: its slopes from every dataset,
  # pooled up the tree with a row for anything the main model has and it
  # does not, and the trees together under their models' names.
  variant_combined <- lapply(seq_len(nrow(refit_variants)), function(i) {
    short <- refit_variants$short[i]
    slopes <- as.name(paste0("stage1_", short, "_all"))
    cells <- as.name(paste0("cells_", short))
    list(
      tarchetypes::tar_combine_raw(
        paste0("stage1_", short, "_all"),
        per_dataset[[paste0("stage1_", short)]],
        command = quote(dplyr::bind_rows(!!!.x))
      ),
      targets::tar_target_raw(
        paste0("tree_", short),
        bquote(mark_rows_gone(
          pool_tree(
            .(slopes),
            outcome_registry,
            slope_correlations_all,
            settings_tree
          ),
          tree_imputed[tree_imputed$exposure %in% .(cells)$exposure, ]
        ))
      )
    )
  })
  labelled <- lapply(seq_len(nrow(refit_variants)), function(i) {
    bquote(label_models(
      .(as.name(paste0("tree_", refit_variants$short[i]))),
      model_cells,
      .(refit_variants$model_name[i])
    ))
  })
  variant_combined <- c(
    variant_combined,
    list(
      tarchetypes::tar_combine_raw(
        "stage1_family_imputed_all",
        per_dataset[["stage1_family_imputed"]],
        command = quote(dplyr::bind_rows(!!!.x))
      ),
      targets::tar_target_raw(
        "tree_family",
        quote(pool_tree(
          stage1_family_imputed_all,
          outcome_registry,
          slope_correlations_all,
          settings_tree
        ))
      )
    )
  )
  labelled <- c(
    labelled,
    list(quote(label_models(tree_family, model_cells, "covariates_family")))
  )
  if (!is.null(per_trial)) {
    variant_combined <- c(
      variant_combined,
      list(
        tarchetypes::tar_combine_raw(
          "stage1_arms_all",
          per_trial[["stage1_arms"]],
          command = bquote(combine_arm_slopes(
            dplyr::bind_rows(!!!.x),
            stage1_imputed_all,
            cells_arms,
            .(trials)
          ))
        ),
        targets::tar_target_raw(
          "tree_arms",
          quote(mark_rows_gone(
            pool_tree(
              stage1_arms_all,
              outcome_registry,
              slope_correlations_all,
              settings_tree
            ),
            tree_imputed[tree_imputed$exposure %in% cells_arms$exposure, ]
          ))
        )
      )
    )
    labelled <- c(
      labelled,
      list(quote(label_models(tree_arms, model_cells, "sens_all_arms")))
    )
  }
  variant_combined <- c(
    variant_combined,
    list(targets::tar_target_raw(
      "variant_trees",
      as.call(c(list(quote(dplyr::bind_rows)), labelled))
    ))
  )

  # The threshold duration by a moderator: each group's curves from every
  # dataset, pooled within the group and named for their models.
  by_group <- list(
    sex = c("thresholds_by_sex", "thresholds_by_sex_other"),
    ses = c("thresholds_by_ses", "thresholds_by_ses_other"),
    school_stage = "thresholds_by_age"
  )
  # The groups whose curves are read side by side: both sexes, and the
  # lowest and highest socioeconomic groups (DR-0021); any two stages.
  compared <- list(sex = c("girls", "boys"), ses = c("lowest", "highest"))
  group_curves <- lapply(names(by_group), function(by) {
    fits <- paste0("curves_by_", by)
    list(
      tarchetypes::tar_combine_raw(
        paste0(fits, "_all"),
        per_dataset[[fits]],
        command = quote(dplyr::bind_rows(!!!.x))
      ),
      targets::tar_target_raw(
        by_group[[by]][1],
        bquote(label_curve_models(
          pool_curve_strata(
            .(as.name(paste0(fits, "_all"))),
            settings_curve,
            outcome_registry,
            compare = .(compared[[by]])
          ),
          model_cells,
          .(by_group[[by]])
        ))
      )
    )
  })
  further <- list(
    tarchetypes::tar_combine_raw(
      "stage1_negative_imputed_all",
      per_dataset[["stage1_negative_imputed"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    # Each negative-control row is pooled on its own, as an outcome row is.
    targets::tar_target_raw(
      "stage2_negative",
      quote(pool_stage2_cells(
        stage1_negative_imputed_all,
        cells_negative,
        settings_model
      ))
    ),
    tarchetypes::tar_combine_raw(
      "stage1_contrast_all",
      per_dataset[["stage1_contrast"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    # Each pair of classes pooled up the tree, reported with its interval,
    # and the one test of H2 for each family.
    targets::tar_target_raw(
      "contrast_pairs",
      quote(pool_class_contrasts(
        stage1_contrast_all,
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    ),
    targets::tar_target_raw(
      "contrast_tests",
      quote(test_class_contrasts(
        stage1_contrast_all,
        outcome_registry,
        slope_correlations_all,
        settings_tree,
        classes = unique(cells_contrast$exposure),
        reference = bp_contrast_reference()
      ))
    ),
    tarchetypes::tar_combine_raw(
      "stage1_age_all",
      per_dataset[["stage1_age"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    # The trend of the association over age, within and between datasets,
    # and the association in each school stage.
    targets::tar_target_raw(
      "age_trends",
      quote(moderate_by_age(
        stage1_age_all,
        outcome_registry,
        slope_correlations_all,
        settings_tree
      ))
    ),
    targets::tar_target_raw(
      "tree_by_stage",
      quote(pool_tree_by_stage(
        stage1_age_all,
        outcome_registry,
        slope_correlations_all,
        c(settings_tree, settings_strata["school_stage_labels"])
      ))
    ),
    tarchetypes::tar_combine_raw(
      "breakpoint_fits_all",
      per_dataset[["breakpoint_fits"]],
      command = quote(dplyr::bind_rows(!!!.x))
    ),
    # One common breakpoint for each exposure and family or specific
    # outcome, with the tests that the slope changes and changes sign.
    targets::tar_target_raw(
      "breakpoints_pooled",
      quote(pool_breakpoints(
        breakpoint_fits_all,
        outcome_registry,
        slope_correlations_all,
        c(settings_tree, settings_curve["curve_min_datasets"]),
        grid = bp_breakpoint_grid(),
        seed = settings_simulation$seed
      ))
    ),
    # Models settled by counting: too few datasets hold what they compare.
    targets::tar_target_raw(
      "support_location",
      quote(location_support(
        cell_counts_all,
        model_cells,
        outcome_registry,
        settings_model
      ))
    ),
    targets::tar_target_raw(
      "support_rare_binary",
      quote(rare_binary_support(cell_counts_all, model_cells, settings_model))
    )
  )

  list(
    shared,
    per_dataset,
    per_trial,
    combined,
    variant_combined,
    group_curves,
    further,
    reports
  )
}
