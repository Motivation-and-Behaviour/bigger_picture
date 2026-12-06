bp_data_dir <- function() {
  dotenv::load_dot_env()
  dataset_path <- Sys.getenv("DATASET_PATH", unset = NA)
  if (is.na(dataset_path)) {
    stop(
      "DATASET_PATH environment variable is not set. Please set in .env file."
    )
  }
  dataset_path
}

bp_dataset_dir_pattern <- function() {
  # In the format "BPIPD-[ID_number] - [Dataset_name]"
  "^BPIPD-\\d+\\s-\\s.+$"
}

bp_harmonisation_dir <- function() {
  "harmonisation"
}

bp_dataset_specs_dir <- function() {
  fs::path(bp_harmonisation_dir(), "datasets")
}

bp_dataset_template_dir <- function() {
  fs::path(bp_harmonisation_dir(), "templates", "dataset")
}

bp_dataschema_path <- function() {
  fs::path(bp_harmonisation_dir(), "dataschema.csv")
}

bp_shared_lookup_dir <- function() {
  fs::path(bp_harmonisation_dir(), "lookups")
}

# The private funder report: its own repository, cloned or linked in here.
bp_private_report_dir <- function() {
  "DoEreport"
}

bp_harmonisation_dataset_dir <- function(dataset_id) {
  fs::path(bp_harmonisation_dir(), "datasets", paste0("BPIPD-", dataset_id))
}

bp_harmonisation_status_values <- function() {
  # Definitions from Maelstrom Research
  # `compatible`: the study variable can generate the target DataSchema variable
  # with an explicit, scientifically defensible transformation and without
  # meaningful loss of meaning.
  # `partial`: the study only supports part of the target construct, or the
  # harmonised value requires a simplification that should be interpreted with
  # caution.
  # `proximate`: a categorical subtype of partial; use when the study captures
  # a close but not fully equivalent category structure relative to the target
  # DataSchema variable.
  # `inferred`: the value is derived from study metadata or surrounding context
  # rather than being captured directly as a like-for-like study variable.
  # `incompatible`: related information exists, but it cannot be transformed
  # into a scientifically defensible version of the target DataSchema variable.
  # `unavailable`: the study does not collect the required information.
  # `in_progress`: the mapping has not yet been completed and should be skipped
  # by the harmoniser for now.
  c(
    "compatible",
    "partial",
    "proximate",
    "incompatible",
    "unavailable",
    "inferred",
    "in_progress" # default - tells harmoniser to skip
  )
}

bp_system_schema_variables <- function() {
  c("dataset_id", "dataset_name", "st_measure_id")
}

# The screen-time variables that describe a measure rather than quantify it.
# A `measure` block in variables.csv must map all three so the extra rows say
# what instrument and respondent they came from.
bp_measure_metadata_variables <- function() {
  c("st_measure_type", "st_measure_name", "st_responder")
}

# The variables a `measure` block in variables.csv may re-specify: everything
# in the screen_time domain except the system-injected id. Every other schema
# variable is copied from the dataset's primary rows.
bp_measure_scoped_variables <- function(dataschema) {
  if (!"domain" %in% names(dataschema)) {
    return(character(0))
  }
  in_domain <- !is.na(dataschema$domain) & dataschema$domain == "screen_time"
  setdiff(
    as.character(dataschema$variable_name[in_domain]),
    bp_system_schema_variables()
  )
}

bp_schema <- function() {
  # Minimal default schema contract.
  list(
    required = c(
      "dataset_id",
      "dataset_name",
      "participant_id",
      "wave",
      "age_years",
      "sex"
    ),
    types = c(
      dataset_id = "character",
      dataset_name = "character",
      participant_id = "character",
      wave = "character",
      age_years = "double",
      sex = "character"
    )
  )
}

# Analysis registries: spec CSVs under analysis/.
bp_analysis_dir <- function() {
  "analysis"
}

bp_outcome_tree_path <- function() {
  fs::path(bp_analysis_dir(), "outcome_tree.csv")
}

bp_outcome_rows_path <- function() {
  fs::path(bp_analysis_dir(), "outcome_rows.csv")
}

bp_exposures_path <- function() {
  fs::path(bp_analysis_dir(), "exposures.csv")
}

bp_invariants_path <- function() {
  fs::path(bp_analysis_dir(), "invariants.csv")
}

bp_analysis_datasets_path <- function() {
  fs::path(bp_analysis_dir(), "datasets.csv")
}

bp_derivations_path <- function() {
  fs::path(bp_analysis_dir(), "derivations.csv")
}

bp_publication_years_path <- function() {
  fs::path(bp_analysis_dir(), "publication_years.csv")
}

bp_deviations_path <- function() {
  fs::path(bp_analysis_dir(), "deviations.csv")
}

# Hand-entered counts of what became of every dataset the project sought.
bp_dataset_outcomes_path <- function() {
  fs::path(bp_analysis_dir(), "dataset_outcomes.csv")
}

# Points where a dataset's screen item changed (R/analysis/read_series_breaks.R).
bp_series_breaks_path <- function() {
  fs::path(bp_analysis_dir(), "series_breaks.csv")
}

bp_series_breaks_columns <- function() {
  c("dataset_id", "exposure", "day", "from_year", "waves", "scope", "reason")
}

# The settings each stage reads, so a change to one reruns only that stage.
bp_prepare_settings <- function() {
  c(
    "age_limit",
    "exposure_max_hours",
    "min_unit_rows",
    "school_stage_breaks",
    "school_stage_labels",
    "total_required",
    "total_row_min_share",
    "part_cover_min",
    "repeat_min_rows",
    "repeat_min_minority"
  )
}

bp_summary_settings <- function() {
  c("max_levels", "age_limit")
}

# The longitudinal strand reads the model settings and its own minimum for
# a pair of waves.
bp_longitudinal_settings <- function() {
  c(bp_fit_settings(), "longitudinal_min_pair")
}

# The settings a unit's model reads: the model settings and the minimums
# for the rows where the exposure varies (DR-0022). They are kept apart
# from `bp_model_settings()`, which the counts, the descriptives and the
# simulation also read and which those two minimums do not concern.
bp_fit_settings <- function() {
  c(bp_model_settings(), "support_min_rows", "support_min_class")
}

bp_model_settings <- function() {
  c(
    "min_unit_rows",
    "min_datasets",
    "min_robust_df",
    "sex_known_min",
    "covariate_known_min",
    "min_clusters",
    "year_min_datasets",
    "year_min_span",
    "school_stage_breaks",
    "school_stage_labels"
  )
}

# The settings pooling up the outcome tree reads, kept apart so changing
# one does not refit stage 1.
bp_tree_settings <- function() {
  c(
    "min_unit_rows",
    "min_datasets",
    "min_robust_df",
    "sex_known_min",
    "covariate_known_min",
    "log_odds_per_sd",
    "tree_default_correlation",
    "smallest_effect_per_hour",
    "smallest_effect",
    "rating_bands"
  )
}

# The settings the curve functions read: stage 1's row rules and the curve's
# own.
bp_curve_settings <- function() {
  c(
    "min_unit_rows",
    "min_datasets",
    "min_robust_df",
    "sex_known_min",
    "covariate_known_min",
    "min_clusters",
    "curve_min_datasets",
    "curve_knots",
    "curve_boundary",
    "curve_grid",
    "curve_reference",
    "curve_interval_rows",
    "curve_window",
    "smallest_effect"
  )
}

# The categorical stage 2 moderators, as
# columns of `tree_moderators()`.
bp_tree_moderators <- function() {
  c(
    "informant",
    "reporter",
    "measure_type",
    "responder",
    "instrument",
    "score_type",
    "outcome_status",
    "exposure_status",
    "total_source",
    "risk_of_bias"
  )
}

# The cells fitted before the freeze, to build the engine on real data.
bp_development_cells_path <- function() {
  fs::path(bp_analysis_dir(), "development_cells.csv")
}

bp_development_cells_columns <- function() {
  c("exposure", "family", "variable_name", "reason")
}

# Workers for the analysis targets that load a whole dataset. Each can hold
# well over 10 GB, so this pool is kept small whatever the machine's cores.
bp_row_level_workers <- function() {
  4L
}

# Workers for the targets that fit models on a prepared dataset.
bp_model_workers <- function() {
  asked <- suppressWarnings(as.integer(Sys.getenv("BP_MODEL_WORKERS", "4")))
  if (is.na(asked) || asked < 1L) {
    asked <- 4L
  }
  max(1L, min(parallel::detectCores() - 2L, asked))
}

# The sections `make.R` builds in, in order: each is the per-dataset targets
# whose names start with one of these, and everything they need. Whatever
# is left is built last. Section one loads whole datasets; section two only
# fits and counts on prepared ones, and is the one given more workers.
bp_build_sections <- function() {
  list(
    datasets = c(
      "prepared",
      "dataset_summary",
      "prepared_review",
      "descriptives",
      "onestage_rows",
      "mapping_status",
      "mapping_count",
      "over_limit",
      "prepared_arms"
    ),
    models = c(
      "stage1",
      "stage1_adjusted",
      "slope_correlations",
      "cell_counts",
      "curves",
      "stage1_other",
      "longitudinal",
      "panel_pairs",
      "imputed",
      "imputation_review",
      "stage1_imputed_fits",
      "stage1_imputed",
      "stage1_other_imputed_fits",
      "stage1_other_imputed",
      "stage1_sex_imputed_fits",
      "stage1_sex_imputed",
      "stage1_ses_imputed_fits",
      "stage1_ses_imputed",
      "total_items",
      paste0("stage1_", bp_refit_variants()$short, "_fits"),
      paste0("stage1_", bp_refit_variants()$short),
      "stage1_family_imputed_fits",
      "stage1_family_imputed",
      "imputed_arms",
      "imputation_review_arms",
      "stage1_arms_fits",
      "stage1_arms",
      "stage1_negative_imputed_fits",
      "stage1_negative_imputed",
      "stage1_contrast_fits",
      "stage1_contrast",
      "stage1_age_fits",
      "stage1_age",
      "breakpoint_fits",
      "curves_continuous",
      "curves_by_sex",
      "curves_by_ses",
      "curves_by_school_stage"
    )
  )
}

# The pattern of a build section's target names: its prefixes, each
# followed by a dataset's key. `keys` keeps the section to some datasets.
bp_section_pattern <- function(prefixes, keys = NULL) {
  datasets <- if (is.null(keys)) "BPIPD_[0-9]+" else paste(keys, collapse = "|")
  paste0("^(", paste(prefixes, collapse = "|"), ")_(", datasets, ")$")
}

# The pattern of the names a build section leaves out: the targets of the
# datasets in `skip`. With none to skip it matches no dataset.
bp_section_skip_pattern <- function(skip = NULL) {
  paste0("_(", paste(c(skip, "none"), collapse = "|"), ")$")
}

# Whether a build section has anything to build: whether any outdated
# target is one of its own. A target is outdated whenever something it
# depends on is, so a section with none of its targets outdated has
# nothing to do, and `make.R` does not start it.
bp_section_outdated <- function(outdated, prefixes, keys = NULL, skip = NULL) {
  any(
    grepl(bp_section_pattern(prefixes, keys), outdated) &
      !grepl(bp_section_skip_pattern(skip), outdated)
  )
}

# The analysis targets that belong to no dataset and are defined before
# any: the settings, the registries, the model list and each model's
# cells. They are small, and `make.R` builds them before it asks what is
# outdated: after a change to the model list or the settings every fit
# looks outdated until they are rebuilt and found to be as they were.
bp_shared_targets <- function() {
  shared <- analysis_targets(data.frame(
    dataset_key = character(),
    dataset_id = character()
  ))
  vapply(shared, function(target) target$settings$name, character(1))
}

# The model workers `make.R` uses for the models section. A worker holds a
# dataset's prepared tables, a changed copy where it fits a sensitivity
# analysis, and all of the dataset's imputations, and keeps what it has
# grown to between targets: about 5 GB each on 125 GB of memory, and over
# 12 GB for the larger datasets. Sixteen workers ran the machine down to
# 24 GB available on 3 December 2026; nine left 52 GB at the lowest.
bp_model_workers_wide <- function() {
  9L
}

# The model workers `make.R` uses for a dataset whose prepared table is
# large. Each worker fitting such a dataset holds the whole table and its
# imputations, so far fewer fit at once; the other datasets need a
# fraction of that.
bp_model_workers_heavy <- function() {
  4L
}

# A dataset is fitted with the smaller pool where its stored prepared
# table is larger than this many bytes.
bp_heavy_prepared_bytes <- function() {
  1e8
}

# The keys of the datasets `make.R` fits with the smaller pool: those
# whose prepared table, as stored, is over the size above.
bp_heavy_datasets <- function() {
  stored <- targets::tar_meta(
    names = tidyselect::starts_with("prepared_BPIPD_"),
    fields = tidyselect::all_of("bytes")
  )
  stored <- stored[!is.na(stored$bytes), ]
  sub("^prepared_", "", stored$name[stored$bytes > bp_heavy_prepared_bytes()])
}

# How many imputations of a dataset one target fits. The fits of a
# dataset's imputations are split into groups of this size, each a target,
# so they spread over the model workers.
bp_imputation_group_size <- function() {
  5L
}

# Processes for a simulation target.
bp_simulation_cores <- function() {
  asked <- suppressWarnings(as.integer(Sys.getenv("BP_SIMULATION_CORES", "")))
  cap <- if (is.na(asked) || asked < 1L) 24L else min(asked, 24L)
  max(1L, min(parallel::detectCores() - 2L, cap))
}

# The manifest that fixes the datasets of the Department report.
bp_report_manifest_label <- function() {
  "doe-report"
}

# Recorded data manifests, tracked.
bp_manifest_dir <- function() {
  fs::path(bp_analysis_dir(), "manifests")
}

bp_analysis_reports_dir <- function() {
  fs::path(bp_analysis_dir(), "reports")
}

# Schema domains whose every row must appear in outcome_rows.csv.
bp_outcome_registry_domains <- function() {
  c(
    "academic",
    "behaviour",
    "cognition",
    "mental_health",
    "wellbeing",
    "health"
  )
}

# The vocabularies of the outcome registry. `node` takes a tree node, or one of
# the placeholders: `unassigned` before the freeze, `post_freeze` after it.
bp_outcome_registry_values <- function() {
  list(
    level = c("L0", "L1"),
    prereg_status = c("named", "expected", "added"),
    role = c("outcome", "measure", "negative_control", "mediator", "covariate"),
    informant = c("self", "parent", "teacher", "task", "mixed"),
    score_type = c("continuous", "ordinal", "binary", "nominal", "diagnosis"),
    direction = c("higher_better", "higher_worse", "none"),
    use = c("core", "report", "archive"),
    node_placeholder = c("unassigned", "post_freeze"),
    # Besides these, any `*_measure` schema row can be a standardisation key.
    standardise_key = c("dataset", "wave", "country", "age_band", "sex")
  )
}

bp_exposure_registry_values <- function() {
  list(
    content_class = c(
      "educational",
      "non_interactive",
      "interactive",
      "social_media"
    ),
    axis = c(
      "activity",
      "device",
      "subset",
      "context",
      "aggregate",
      "metadata"
    ),
    context = c("any", "school"),
    day = c("usual", "weekday", "weekend"),
    unit = c("hours", "index")
  )
}

bp_outcome_tree_columns <- function() {
  c("node", "parent", "label", "level", "prereg_status", "headline", "notes")
}

bp_outcome_rows_columns <- function() {
  c(
    "variable_name",
    "node",
    "informant",
    "role",
    "score_type",
    "direction",
    "standardise_by",
    "part_of",
    "synthesis",
    "use",
    "prereg_family",
    "schema_domain",
    "frozen",
    "notes"
  )
}

bp_exposures_columns <- function() {
  c(
    "exposure",
    "variable_name",
    "content_class",
    "axis",
    "context",
    "day",
    "unit",
    "include",
    "headline",
    "notes"
  )
}

bp_invariants_columns <- function() {
  c("variable_name", "rule", "notes")
}

# How the harmonisation guide treats a row within a participant: one value
# always, carried from the earliest observed value, or carried except to
# waves before onset.
bp_invariant_rules <- function() {
  c("constant", "carried", "onset")
}

bp_analysis_datasets_columns <- function() {
  c(
    "dataset_id",
    "baseline_wave",
    "wave_order",
    "team_contributed",
    "signed_off",
    "overlap_group",
    "risk_of_bias",
    "notes"
  )
}

bp_derivations_columns <- function() {
  c("target", "sources", "method", "weights", "dataset_id", "notes")
}

# The deviations ledger: where the analysis departs from the preregistration.
bp_deviations_columns <- function() {
  c(
    "id",
    "date_logged",
    "status",
    "prereg_plan",
    "deviation",
    "reason",
    "validity",
    "severity",
    "assessment",
    "decision_record"
  )
}

bp_deviation_statuses <- function() {
  c("made", "planned")
}

bp_deviation_ratings <- function() {
  c("improves", "no_change", "reduces", "unclear")
}

bp_derivation_methods <- function() {
  c("sum", "mean", "weighted_mean")
}

# Dataset citations and acknowledgements (references/)
bp_references_dir <- function() {
  "references"
}

bp_dataset_bib_path <- function() {
  fs::path(bp_references_dir(), "datasets.bib")
}

bp_dataset_citations_path <- function() {
  fs::path(bp_references_dir(), "dataset_citations.csv")
}

bp_acknowledgements_path <- function() {
  fs::path(bp_references_dir(), "dataset_acknowledgements.csv")
}

bp_dataset_citations_columns <- function() {
  c("dataset_id", "citekey")
}

bp_acknowledgements_columns <- function() {
  c("dataset_id", "acknowledgement")
}

# Spec statuses whose datasets must each have at least one citation
bp_citation_required_statuses <- function() {
  character()
}

# The only Airtable tables and fields the sync may request.
bp_airtable_reference_fields <- function() {
  list(
    datasets_table = "Datasets",
    dataset_fields = c("Dataset ID", "Citations", "Required Acknowledgements"),
    included_filter = "{Status} = 'Included'",
    citations_table = "Citations",
    citation_fields = "Citation Key"
  )
}

bp_airtable_api_url <- function() {
  "https://api.airtable.com/v0"
}

# The model list (analysis/README.md).
bp_models_path <- function() {
  fs::path(bp_analysis_dir(), "models.csv")
}

bp_models_columns <- function() {
  c(
    "model_name",
    "step",
    "tier",
    "levels",
    "exposure_set",
    "outcome_set",
    "moderator",
    "covariate_tier",
    "sample",
    "engine",
    "variant",
    "analysis_class",
    "built",
    "notes"
  )
}

bp_model_classes <- function() {
  c(
    "confirmatory",
    "prereg_secondary",
    "post_freeze",
    "exploratory",
    "descriptive"
  )
}

bp_model_engines <- function() {
  c(
    "two_stage",
    "class_contrast",
    "one_stage",
    "one_stage_logistic",
    "curve",
    "breakpoint",
    "two_lines",
    "stage1_interaction",
    "stage2_moderator",
    "lagged",
    "within_child"
  )
}

bp_model_exposure_sets <- function() {
  c(
    "total",
    "content_classes",
    "social_media",
    "other_included",
    "school_content",
    "school_other"
  )
}

bp_model_outcome_sets <- function() {
  c(
    "core",
    "core_h5b",
    "core_h5c",
    "core_other_h5c",
    "report",
    "negative_control",
    "core_rare_binary",
    "headline_cells"
  )
}

# The preregistered predictions, by exposure and outcome family.
bp_hypotheses_path <- function() {
  fs::path(bp_analysis_dir(), "hypotheses.csv")
}

bp_hypotheses_columns <- function() {
  c("hypothesis", "test", "exposure", "family", "prediction", "notes")
}

# The derived total's name among the exposures (DR-0013).
bp_total_exposure <- function() {
  "total_screen"
}

# Whether the specification is frozen.
bp_specification_frozen <- function() {
  TRUE
}

# How many imputations a build makes
bp_imputations <- function(settings) {
  if (bp_specification_frozen()) {
    settings$imputations_confirmatory
  } else {
    settings$imputations
  }
}

# The models whose cells the cross-sectional stage 1 fits
bp_stage1_models <- function() {
  c("tier1_total", "tier2_content", "other_exposures", "report_rows")
}

# The breakpoints the piecewise model tries, in hours a day: every half
# hour from the curve's first knot to four and a half hours. Many items
# stop at five hours, and a unit needs rows above the last breakpoint
# (DR-0016).
bp_breakpoint_grid <- function() {
  seq(1, 4.5, by = 0.5)
}

# The content class the others are compared with in H2's test (DR-0021).
bp_contrast_reference <- function() {
  "st_watch"
}

# The models whose curves are fitted again, for a check or within groups
# of a unit's children; their cells are fitted together.
bp_curve_group_models <- function() {
  c(
    "curves_continuous_only",
    "curves_by_measure_type",
    "thresholds_by_sex",
    "thresholds_by_sex_other",
    "thresholds_by_ses",
    "thresholds_by_ses_other",
    "thresholds_by_age"
  )
}

# The settings imputation reads.
bp_imputation_settings <- function() {
  c(
    "seed",
    "min_unit_rows",
    "imputation_iterations",
    "impute_min_observed",
    "impute_min_observed_age",
    "impute_exposure_models",
    "impute_min_correlation",
    "exposure_max_hours"
  )
}

# The settings stage 1 reads when it fits imputed data.
bp_imputed_model_settings <- function() {
  union(bp_fit_settings(), bp_imputation_settings())
}

# The kinds of test a registered prediction is about, and what each may
# predict (analysis/hypotheses.csv).
bp_hypothesis_predictions <- function() {
  list(
    slope = c("negative", "positive", "none"),
    threshold = "threshold",
    moderation_location = "none",
    moderation_sex = "stronger_for_girls",
    moderation_ses = "stronger_for_lower_ses"
  )
}
