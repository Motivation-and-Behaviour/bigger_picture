# Build the pipeline in sections, so that the work that loads whole datasets
# and the work that fits models never run at the same time.
#
#   Rscript make.R
#
# A plain `targets::tar_make()` builds the same targets and is safe, but
# keeps the model targets to four workers. Here the models section gets
# more, because nothing in it loads a harmonised dataset (see
# `bp_model_workers()` and `bp_build_sections()` in R/config.R).
#
# Each section is the per-dataset targets whose names start with its
# prefixes, and whatever they depend on; the last call builds the rest.
# The models of the few large datasets are a section of their own, with
# fewer workers.
#
# Every section reads the whole pipeline before it builds anything, which
# takes minutes. So the script first asks what is outdated, and starts
# only the sections that have something to build.

targets::tar_source()

sections <- bp_build_sections()
# The patterns are worked out here and handed over as text, because
# `tar_make()` reads `names` in a process of its own. `keys` keeps a section
# to some datasets; `skip` leaves some out.
build_section <- function(prefixes, keys = NULL, skip = NULL) {
  pattern <- bp_section_pattern(prefixes, keys)
  leave <- bp_section_skip_pattern(skip)
  targets::tar_make(
    names = tidyselect::matches(!!pattern) & !tidyselect::matches(!!leave)
  )
}

message("== Checking what is outdated")
outdated <- targets::tar_outdated()
# After a change to the model list or the settings, every fit looks
# outdated until the small shared targets are rebuilt and found unchanged:
# they are built first, and the question asked again.
shared <- intersect(outdated, bp_shared_targets())
if (length(shared) > 0) {
  message("== Shared settings and lists (", length(shared), " outdated)")
  targets::tar_make(names = tidyselect::any_of(!!shared))
  outdated <- targets::tar_outdated()
}
message(length(outdated), " targets outdated")
skipped <- function(section) {
  message("== ", section, ": nothing outdated, skipped")
}

if (bp_section_outdated(outdated, sections$datasets)) {
  message("== Section 1 of 4: datasets")
  build_section(sections$datasets)
} else {
  skipped("Section 1 of 4: datasets")
}

# A worker fitting a dataset holds its whole prepared table, so the few
# large datasets get a smaller pool than the rest (see
# `bp_model_workers_heavy()` in R/config.R). Which datasets are large is
# read from the stored prepared tables, so after the datasets are built.
heavy <- bp_heavy_datasets()

if (bp_section_outdated(outdated, sections$models, skip = heavy)) {
  message("== Section 2 of 4: models")
  Sys.setenv(BP_MODEL_WORKERS = bp_model_workers_wide())
  build_section(sections$models, skip = heavy)
} else {
  skipped("Section 2 of 4: models")
}

if (
  length(heavy) > 0 &&
    bp_section_outdated(outdated, sections$models, keys = heavy)
) {
  message("== Section 3 of 4: models of the large datasets")
  Sys.setenv(BP_MODEL_WORKERS = bp_model_workers_heavy())
  build_section(sections$models, keys = heavy)
} else {
  skipped("Section 3 of 4: models of the large datasets")
}
Sys.unsetenv("BP_MODEL_WORKERS")

if (length(outdated) > 0) {
  message("== Section 4 of 4: everything else")
  targets::tar_make()
} else {
  skipped("Section 4 of 4: everything else")
}
