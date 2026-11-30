#' Each sensitivity estimate beside the main estimate it varies
#'
#' The robustness table (Step 14): every family and specific-outcome row of
#' a sensitivity model set beside the same row of the model it is a variant
#' of. Many sensitivity rows change nothing, because the variant removes no
#' slope from that row (a family with no binary outcome is the same with
#' binary rows left out), and those must read as not affected, never as
#' robust: `affected` says which.
#'
#' @param results The results table, from `assemble_results()`.
#' @param pairs A table of `model_name` and `main_model`: which model each
#'   sensitivity model is set beside. A `main_model` may be several models
#'   that share no cell.
#' @return One row per sensitivity row at L0 and L1: its keys, the main
#'   model's `main_estimate`, interval, `main_status` and `main_q`, the
#'   sensitivity row's own, `affected` (the estimate, standard error or
#'   status differs), `shift` (the difference in the main estimate's
#'   standard errors), `same_sign`, and `main_model`. A sensitivity row
#'   with no main row to set it beside has NA for the main columns.
compare_sensitivity <- function(results, pairs) {
  keys <- c("exposure", "level", "family", "node")
  rows <- results[results$level %in% c("L0", "L1"), ]
  take <- c("estimate", "se", "ci_low", "ci_high", "status", "q")
  out <- lapply(seq_len(nrow(pairs)), function(i) {
    variant <- rows[rows$model_name %in% pairs$model_name[i], ]
    main <- rows[rows$model_name %in% pairs$main_model[[i]], ]
    if (anyDuplicated(main[keys]) > 0) {
      stop(
        "compare_sensitivity(): the main models of `",
        pairs$model_name[i],
        "` share a cell.",
        call. = FALSE
      )
    }
    main <- main[c(keys, "model_name", take)]
    names(main) <- c(keys, "main_model", paste0("main_", take))
    dplyr::left_join(variant[c("model_name", keys, take)], main, by = keys)
  })
  out <- dplyr::bind_rows(out)
  if (nrow(out) == 0) {
    return(tibble::tibble())
  }
  same <- function(a, b) {
    (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
  }
  out$affected <- !(same(out$estimate, out$main_estimate) &
    same(out$se, out$main_se) &
    same(out$status, out$main_status))
  out$affected[is.na(out$main_model)] <- NA
  out$shift <- (out$estimate - out$main_estimate) / out$main_se
  out$same_sign <- sign(out$estimate) == sign(out$main_estimate)
  out
}

#' Which model each built sensitivity model is a variant of
#'
#' The sensitivity models are the model list's two-stage rows named
#' `sens_*`. Each is set beside the primary models, bar the variant of the
#' adjusted content model, which is set beside that.
#'
#' @param model_spec From `read_model_spec()`.
#' @return A tibble of `model_name` and `main_model`, a list column.
sensitivity_pairs <- function(model_spec) {
  built <- model_spec[
    model_spec$built &
      grepl("^sens_", model_spec$model_name) &
      model_spec$engine %in% "two_stage",
  ]
  primary <- c("tier1_total", "tier2_content")
  tibble::tibble(
    model_name = built$model_name,
    main_model = lapply(built$variant, function(variant) {
      if (variant %in% "other_partial_excluded") {
        "tier2_content_adjusted"
      } else {
        primary
      }
    })
  )
}
