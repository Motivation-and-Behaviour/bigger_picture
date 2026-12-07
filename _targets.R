library(targets)
library(tarchetypes)

tar_source()

# One math thread per process: the workers already run in parallel, and
# multithreaded linear algebra in each of them starves the rest.
Sys.setenv(
  OMP_NUM_THREADS = "1",
  OPENBLAS_NUM_THREADS = "1",
  MKL_NUM_THREADS = "1"
)

# Set target options. Three worker pools: `main` for everything else; a small
# `row_level` pool for the analysis targets that load a whole harmonised
# dataset, the largest of which takes over 10 GB each time it is read
# (bp_row_level_workers()); and `model` for the targets that fit models on a
# prepared dataset, which is far smaller (bp_model_workers()).
tar_option_set(
  packages = c("dplyr"),
  controller = crew::crew_controller_group(
    crew::crew_controller_local(
      name = "main",
      workers = max(1, min(parallel::detectCores() - 2, 12)),
      seconds_idle = 15
    ),
    crew::crew_controller_local(
      name = "row_level",
      workers = bp_row_level_workers(),
      seconds_idle = 15
    ),
    crew::crew_controller_local(
      name = "model",
      workers = bp_model_workers(),
      seconds_idle = 15
    )
  ),
  format = "qs",
  resources = tar_resources(
    qs = tar_resources_qs(nthreads = 4L),
    crew = tar_resources_crew(controller = "main")
  )
)


# Static map expansion object for tar_map()
.dataset_plan_full <- create_dataset_plan(
  list_datasets(),
  read_dataset_specs()
)
.dataset_map_plan <- dplyr::select(
  .dataset_plan_full,
  dataset_key,
  dataset_id,
  dataset_dir,
  spec_path,
  has_harmonisation
)

.dataschema_targets <- list(
  tar_target(
    dataschema_file,
    bp_dataschema_path(),
    format = "file"
  ),
  tar_target(
    dataschema,
    read_dataschema(dataschema_file)
  )
)

if (nrow(.dataset_map_plan) == 0) {
  .dataset_targets <- list()
  .harmonisation_file_targets <- list()
  .harmonisation_config_targets <- list()
  .harmonised_targets <- list()
  .analysis_target <- tar_target(
    analysis_data,
    tibble::tibble(),
    format = "parquet"
  )
} else {
  .dataset_targets <- tar_map(
    values = .dataset_map_plan,
    names = dataset_key,
    list(
      tar_target(
        spec_file,
        spec_path,
        format = "file"
      ),
      tar_target(
        spec,
        yaml::read_yaml(spec_file)
      ),
      tar_target(
        tidier_file,
        find_tidier_file(dataset_id),
        format = "file"
      ),

      tar_target(
        resource_index,
        build_resource_index(dataset_dir, spec)
      ),
      tar_target(
        data_index,
        assign_read_batches(resource_index),
        iteration = "group"
      ),

      # Track DATA files, plus any repo-side layout file a read depends on
      # (`col_positions` for the `fwf` reader), so an edited layout rebuilds
      # the read.
      tar_target(
        data_files,
        unique(c(data_index$file, read_opt_files(data_index))),
        format = "file"
      ),

      # One branch per batch of data files, so `crew` spreads the reads.
      tar_target(
        raw_parts,
        {
          data_files
          read_resource_files(data_index)
        },
        pattern = map(data_index),
        iteration = "list"
      ),
      tar_target(
        raw,
        assemble_raw_dataset(raw_parts, resource_index, spec, dataset_dir)
      ),
      tar_target(
        tidied,
        {
          tidier_file
          tidy_from_spec(raw, spec)
        }
      )
    )
  )

  .harmonise_plan <- dplyr::filter(
    .dataset_map_plan,
    has_harmonisation
  )

  if (nrow(.harmonise_plan) == 0) {
    .harmonisation_file_targets <- list()
    .harmonisation_config_targets <- list()
    .harmonised_targets <- list()
    .analysis_target <- tar_target(
      analysis_data,
      tibble::tibble(),
      format = "parquet"
    )
  } else {
    .harmonisation_file_targets <- list()
    .harmonisation_config_targets <- list()
    .harmonised_targets <- list()

    for (i in seq_len(nrow(.harmonise_plan))) {
      row <- .harmonise_plan[i, ]

      dataset_id_value <- as.character(row$dataset_id)

      harmonisation_files_target <- as.name(
        paste0("harmonisation_files_", row$dataset_key)
      )
      harmonisation_config_target <- as.name(
        paste0("harmonisation_config_", row$dataset_key)
      )
      harmonised_target <- as.name(paste0("harmonised_", row$dataset_key))
      tidied_target <- as.name(paste0("tidied_", row$dataset_key))
      spec_target <- as.name(paste0("spec_", row$dataset_key))

      .harmonisation_file_targets[[
        length(.harmonisation_file_targets) + 1
      ]] <- eval(
        bquote(
          tar_target(
            .(harmonisation_files_target),
            list_harmonisation_files(.(dataset_id_value)),
            format = "file"
          )
        )
      )

      .harmonisation_config_targets[[
        length(.harmonisation_config_targets) + 1
      ]] <- eval(
        bquote(
          tar_target(
            .(harmonisation_config_target),
            {
              .(harmonisation_files_target)
              read_harmonisation_config(.(dataset_id_value), dataschema)
            }
          )
        )
      )

      harmonise_command <- bquote(
        harmonise_from_spec(
          .(tidied_target),
          .(spec_target),
          dataschema,
          .(harmonisation_config_target)
        )
      )

      .harmonised_targets[[length(.harmonised_targets) + 1]] <- eval(
        bquote(
          tar_target(
            .(harmonised_target),
            .(harmonise_command)
          )
        )
      )
    }

    .analysis_target <- tar_combine(
      analysis_data,
      .harmonised_targets,
      command = factorise_analysis_data(dplyr::bind_rows(!!!.x)),
      format = "parquet"
    )
  }
}

# The analysis reads each dataset's harmonised table (R/analysis/).
.analysis_section_targets <- analysis_targets(
  dplyr::filter(.dataset_map_plan, has_harmonisation)
)

.analysis_registry_targets <- list(
  tar_target(outcome_tree_file, bp_outcome_tree_path(), format = "file"),
  tar_target(outcome_rows_file, bp_outcome_rows_path(), format = "file"),
  tar_target(
    outcome_registry,
    read_outcome_registry(outcome_tree_file, outcome_rows_file, dataschema)
  ),
  tar_target(exposures_file, bp_exposures_path(), format = "file"),
  tar_target(
    exposure_registry,
    read_exposure_registry(exposures_file, dataschema)
  ),
  tar_target(derivations_file, bp_derivations_path(), format = "file"),
  tar_target(
    derivation_registry,
    read_derivations(derivations_file, dataschema)
  )
)

# Dataset citations and acknowledgements
.reference_targets <- list(
  tar_target(dataset_bib_file, bp_dataset_bib_path(), format = "file"),
  tar_target(
    dataset_citations_file,
    bp_dataset_citations_path(),
    format = "file"
  ),
  tar_target(
    dataset_citations,
    read_dataset_citations(dataset_citations_file, dataset_bib_file)
  ),
  tar_target(
    dataset_acknowledgements_file,
    bp_acknowledgements_path(),
    format = "file"
  ),
  tar_target(
    dataset_acknowledgements,
    read_dataset_acknowledgements(dataset_acknowledgements_file)
  )
)

list(
  .dataschema_targets,
  .dataset_targets,
  .harmonisation_file_targets,
  .harmonisation_config_targets,
  .harmonised_targets,
  .analysis_target,
  .analysis_registry_targets,
  .analysis_section_targets,
  .reference_targets,
  report_section_targets(dplyr::filter(.dataset_map_plan, has_harmonisation)),
  report_result_targets(dplyr::filter(.dataset_map_plan, has_harmonisation)),
  private_report_targets()
)
