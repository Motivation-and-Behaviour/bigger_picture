#' Who is in the data: grids of counts for the report
#'
#' Counts of datasets and observations by country, by collection period and
#' school stage, and by study design, from the per-unit descriptions. A cell
#' with fewer observations than the minimum unit size is left out. A unit's
#' school stage is that of its median age, so a unit spanning two stages is
#' counted in one.
#'
#' @param units Combined `units` tables from `describe_dataset()`.
#' @param dataset_table The table from `summarise_dataset_table()`.
#' @param settings Settings with `min_unit_rows`, `school_stage_breaks` and
#'   `school_stage_labels`.
#' @param min_country_datasets Countries in fewer datasets than this are
#'   gathered into one last row of `countries`.
#' @return A list of tibbles: `countries` (`country`, `datasets`,
#'   `observations`, with the gathered row last and `countries_gathered`
#'   saying how many it holds), `year_stage` (`period`, `stage`, `datasets`,
#'   `observations`), `stages` (`stage`, `datasets`, `units`,
#'   `observations`) and `design` (`design`, `datasets`, `weighted`,
#'   `observations`); and `n_countries`, the number of countries and
#'   territories as the studies record them.
summarise_sample_grids <- function(
  units,
  dataset_table,
  settings,
  min_country_datasets = 5
) {
  minimum <- settings$min_unit_rows
  by_country <- dplyr::summarise(
    units[!is.na(units$country), ],
    datasets = dplyr::n_distinct(.data$dataset_id),
    observations = sum(.data$rows),
    .by = "country"
  )
  shown <- by_country[by_country$datasets >= min_country_datasets, ]
  shown <- shown[order(-shown$datasets, -shown$observations), ]
  shown$countries_gathered <- NA_integer_
  rest <- units[
    !is.na(units$country) & !units$country %in% shown$country,
  ]
  gathered <- tibble::tibble(
    country = "Other countries and territories",
    datasets = dplyr::n_distinct(rest$dataset_id),
    observations = sum(rest$rows),
    countries_gathered = dplyr::n_distinct(rest$country)
  )
  countries <- dplyr::bind_rows(shown, gathered)

  staged <- units[!is.na(units$age_median) & !is.na(units$year), ]
  staged$stage <- order_report_stage(
    settings$school_stage_labels[findInterval(
      staged$age_median,
      settings$school_stage_breaks,
      left.open = FALSE
    )],
    settings
  )
  staged$period <- 5 * floor(staged$year / 5)
  year_stage <- dplyr::summarise(
    staged,
    datasets = dplyr::n_distinct(.data$dataset_id),
    observations = sum(.data$rows),
    .by = c("period", "stage")
  )
  year_stage <- year_stage[year_stage$observations >= minimum, ]
  year_stage <- year_stage[order(year_stage$period, year_stage$stage), ]
  stages <- dplyr::summarise(
    staged,
    datasets = dplyr::n_distinct(.data$dataset_id),
    units = dplyr::n(),
    observations = sum(.data$rows),
    .by = "stage"
  )
  stages <- stages[order(stages$stage), ]

  design <- dplyr::summarise(
    dataset_table,
    datasets = dplyr::n(),
    weighted = sum(.data$weighted),
    observations = sum(.data$participants_rows),
    .by = "design"
  )
  design <- design[order(-design$datasets), ]

  list(
    countries = countries,
    year_stage = year_stage,
    stages = stages,
    design = design,
    n_countries = dplyr::n_distinct(units$country, na.rm = TRUE)
  )
}

#' What was measured, labelled for the report
#'
#' The coverage tables of `summarise_measured()` with plain names, a row per
#' outcome family, and the characteristics the models adjust for or compare
#' by.
#'
#' @param measured The list from `summarise_measured()`.
#' @param row_audit The combined row audit.
#' @param outcome_registry The outcome registry.
#' @param cell_units The combined per-unit table of which socioeconomic,
#'   ethnicity and urbanicity measure each unit uses.
#' @param coverage The table from `summarise_coverage()`.
#' @return A list of tibbles: `exposures` (usual-day measures in any
#'   setting), `families` (one row per outcome family), `outcomes` (one row
#'   per specific outcome) and `characteristics`.
summarise_report_measured <- function(
  measured,
  row_audit,
  outcome_registry,
  cell_units,
  coverage
) {
  exposures <- measured$exposures
  exposures <- exposures[
    exposures$day %in% "usual" & exposures$context %in% "any",
  ]
  kinds <- c(
    activity = "Activity",
    device = "Device",
    subset = "Part of an activity",
    aggregate = "Combined measure"
  )
  exposures <- tibble::tibble(
    measure = label_report_exposure(exposures$exposure),
    kind = unname(kinds[exposures$axis]),
    datasets = exposures$datasets,
    dataset_waves = exposures$dataset_waves,
    values = exposures$scores
  )

  outcomes <- measured$outcomes
  outcomes$family <- label_report_family(outcomes$prereg_family)

  used <- row_audit[
    row_audit$status %in% c("used", "derived") & row_audit$kind %in% "outcome",
  ]
  rows <- outcome_registry$rows
  rows <- rows[!is.na(rows$node), c("variable_name", "node", "prereg_family")]
  used <- dplyr::inner_join(used, rows, by = "variable_name")
  families <- dplyr::summarise(
    used,
    specific_outcomes = dplyr::n_distinct(.data$node),
    shared_variables = dplyr::n_distinct(.data$variable_name),
    datasets = dplyr::n_distinct(.data$dataset_id),
    dataset_waves = dplyr::n_distinct(paste(.data$dataset_id, .data$wave)),
    .by = "prereg_family"
  )
  families$family <- label_report_family(families$prereg_family)
  families <- families[order(-families$datasets), ]

  count_measure <- function(column, value) {
    rows <- cell_units[cell_units[[column]] %in% value, ]
    c(dplyr::n_distinct(rows$dataset_id), nrow(rows))
  }
  count_variable <- function(variable) {
    rows <- coverage[coverage$variable_name %in% variable, ]
    c(dplyr::n_distinct(rows$dataset_id), NA_integer_)
  }
  entries <- list(
    list("Age", "Age in years", count_variable("age_years")),
    list("Sex", "Sex", count_variable("sex")),
    list(
      "Socioeconomic position",
      "A household measure, such as income or a family affluence scale",
      count_measure("ses_measure", "ses_household")
    ),
    list(
      "Socioeconomic position",
      "Parents' education, where there is no household measure",
      count_measure("ses_measure", "parental_education")
    ),
    list(
      "Socioeconomic position",
      "An area measure, where there is neither",
      count_measure("ses_measure", "ses_area")
    ),
    list(
      "Ethnicity or minority status",
      "Ethnic group",
      count_measure("ethnicity_measure", "ethnicity")
    ),
    list(
      "Ethnicity or minority status",
      "Member of a minority group, where ethnic group is not recorded",
      count_measure("ethnicity_measure", "minority")
    ),
    list(
      "Where the child lives",
      "City, town or rural area",
      count_measure("urbanicity_measure", "urbanicity")
    )
  )
  characteristics <- tibble::tibble(
    characteristic = vapply(entries, function(e) e[[1]], ""),
    measure = vapply(entries, function(e) e[[2]], ""),
    datasets = vapply(entries, function(e) e[[3]][[1]], 0),
    units = vapply(entries, function(e) e[[3]][[2]], 0)
  )

  list(
    exposures = exposures,
    families = families,
    outcomes = outcomes,
    characteristics = characteristics
  )
}

#' Missing values by domain of the shared schema
#'
#' Adds up the per-dataset counts of `summarise_missingness()` within each
#' domain, over the variables a dataset has any value for.
#'
#' @param missingness The table from `summarise_missingness()`.
#' @param dataschema The dataschema.
#' @return A tibble with one row per domain: `datasets`, `variables` (the
#'   most a dataset-variable pair can count is once), `cells`, and the shares
#'   `share_value`, `share_sporadic` and `share_systematic`.
summarise_report_missingness <- function(missingness, dataschema) {
  missingness$domain <- dataschema$domain[match(
    missingness$variable_name,
    dataschema$variable_name
  )]
  out <- dplyr::summarise(
    missingness[!missingness$domain %in% "provenance", ],
    datasets = dplyr::n_distinct(.data$dataset_id),
    variables = dplyr::n_distinct(.data$variable_name),
    cells = sum(.data$rows),
    share_value = sum(.data$n_value) / sum(.data$rows),
    share_sporadic = sum(.data$n_sporadic) / sum(.data$rows),
    share_systematic = sum(.data$n_systematic) / sum(.data$rows),
    .by = "domain"
  )
  labels <- c(
    academic = "Learning and school",
    behaviour = "Behaviour",
    cognition = "Cognition",
    demographics = "Child and family characteristics",
    family = "Family and parenting",
    health = "Health",
    mental_health = "Mental health",
    screen_time = "Screen use",
    wellbeing = "Wellbeing"
  )
  out$label <- ifelse(
    is.na(labels[out$domain]),
    out$domain,
    unname(labels[out$domain])
  )
  out[order(-out$datasets, -out$cells), ]
}

#' The checks on the harmonised data, summarised for the report
#'
#' @param violations The table from `check_analysis_data()`.
#' @param rows_dropped The combined table of rows the preparation step
#'   removed, by reason.
#' @param day_checks Combined output of `check_day_consistency()`.
#' @param manifest The data manifest.
#' @return A list of tibbles: `dropped` (`reason`, `datasets`,
#'   `observations`, and `share` of all observations), `findings` (one row
#'   per check that needs a look: `check`, `datasets`, `values`) and `days`
#'   (one row: `datasets`, `values`, `differing`).
summarise_report_checks <- function(
  violations,
  rows_dropped,
  day_checks,
  manifest
) {
  reasons <- c(
    age_over_limit = "Older than the age limit of the analysis",
    age_missing = "Age not recorded",
    trial_arm_after_baseline = "In a trial's intervention group, after the trial began"
  )
  dropped <- dplyr::summarise(
    rows_dropped,
    datasets = dplyr::n_distinct(.data$dataset_id),
    observations = sum(.data$n),
    .by = "reason"
  )
  dropped$share <- dropped$observations / sum(manifest$primary_rows)
  dropped$reason <- ifelse(
    is.na(reasons[dropped$reason]),
    dropped$reason,
    unname(reasons[dropped$reason])
  )
  dropped <- dropped[order(-dropped$observations), ]

  checks <- c(
    above_max = "Values above the highest the shared variable allows",
    below_min = "Values below the lowest the shared variable allows",
    screen_all_zero = "A screen measure that is zero for everyone in a wave",
    screen_constant = "A screen measure with one value for everyone in a wave",
    screen_scale = "A screen measure far higher or lower than in other datasets",
    usual_day_mismatch = "A usual day that does not match its weekdays and weekend days",
    invariant_varies = "A fixed characteristic, such as sex, that changes between waves",
    carry_gap = "A fixed characteristic missing at some waves",
    duplicate_key = "More than one record for a child at one wave",
    missing_participant_id = "Records with no participant identifier"
  )
  review <- violations[violations$severity %in% "review", ]
  findings <- dplyr::summarise(
    review,
    datasets = dplyr::n_distinct(.data$dataset_id),
    values = sum(.data$n),
    .by = "check"
  )
  never <- setdiff(names(checks), findings$check)
  findings <- dplyr::bind_rows(
    findings,
    tibble::tibble(check = never, datasets = 0L, values = 0)
  )
  findings <- findings[order(match(findings$check, names(checks))), ]
  findings$check <- ifelse(
    is.na(checks[findings$check]),
    findings$check,
    unname(checks[findings$check])
  )

  days <- tibble::tibble(
    datasets = dplyr::n_distinct(day_checks$dataset_id),
    values = sum(day_checks$n),
    differing = sum(day_checks$n_differs)
  )
  list(dropped = dropped, findings = findings, days = days)
}
