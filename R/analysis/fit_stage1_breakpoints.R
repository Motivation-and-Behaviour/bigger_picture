#' Stage 1 for breakpoints: two joined lines in each unit, at each hour
#'
#' The preregistered piecewise model (H3, DR-0016). Within each unit that
#' can carry a curve, the outcome is regressed on two joined straight
#' lines of screen use, one below a breakpoint and one above it, once for
#' each breakpoint of a grid fixed in hours. Each fit keeps the slope
#' below the breakpoint and the change in slope at it, with their
#' covariance, and how well it fits (`criterion`), so that stage 2 can
#' find the breakpoint that fits best across units and pool the slopes
#' there (`pool_breakpoints()`).
#'
#' Rows, covariates, weights, clusters and the rules on which units are
#' fitted are those of the curves (`fit_curve_unit()`): a unit needs the
#' minimum rows in every stretch between the curve's knots, so no line
#' rests on a handful of children. It also needs that many rows above the
#' last breakpoint of the grid, so that the line above every breakpoint
#' has rows of its own: an item that stops at the last breakpoint cannot
#' say what happens beyond it. A straight line, a quadratic and the curve
#' itself are fitted beside them, for the comparison of their fit: the
#' quadratic has as many terms as two joined lines, and is the smooth
#' bend a kink is told apart from.
#'
#' The criterion is the unit's rows times the log of its mean weighted
#' squared residual, which is minus twice the Gaussian log-likelihood up
#' to a constant: summed over units it is smallest at the breakpoint a
#' model with one common breakpoint, and slopes and error variance of
#' each unit's own, fits best.
#'
#' @param prepared Output of `prepare_analysis_data()` for one dataset.
#' @param cells A tibble of `exposure` and `outcome` rows to fit.
#' @param outcome_registry The outcome registry.
#' @param dataschema The dataschema, for the level order of ordinal rows.
#' @param settings From `analysis_settings()`: the curve settings.
#' @param grid The breakpoints tried, in hours a day.
#' @return A tibble with one row per unit and cell that has data. A
#'   fitted row has list columns along `grid`: `below` and `change` (SD
#'   per hour), their variances `v_below` and `v_change` and covariance
#'   `v_both`, and `criterion`; and `criterion_linear`,
#'   `criterion_quadratic` and `criterion_smooth`. NULL when the dataset
#'   is not included or holds no cell.
fit_stage1_breakpoints <- function(
  prepared,
  cells,
  outcome_registry,
  dataschema,
  settings = default_analysis_settings(),
  grid
) {
  if (is.null(prepared) || nrow(prepared$base) == 0) {
    return(NULL)
  }
  base <- prepared$base
  cells <- cells[
    cells$exposure %in%
      names(prepared$exposures) &
      cells$outcome %in% names(prepared$outcomes),
  ]
  if (nrow(cells) == 0) {
    return(NULL)
  }
  registry <- outcome_registry$rows
  frame <- stage1_frame(base)
  unit_rows <- split(seq_len(nrow(frame)), frame$unit)
  results <- list()
  for (i in seq_len(nrow(cells))) {
    exposure <- cells$exposure[i]
    outcome <- cells$outcome[i]
    score_type <- registry$score_type[match(outcome, registry$variable_name)]
    model <- stage1_model_type(
      score_type,
      schema_level_count(outcome, dataschema)
    )
    if (model != "linear") {
      next
    }
    x <- prepared$exposures[[exposure]]
    y <- if (outcome %in% names(prepared$outcomes_z)) {
      prepared$outcomes_z[[outcome]]
    } else {
      standardise_within(
        prepared$outcomes[[outcome]],
        base$unit,
        settings$min_unit_rows
      )
    }
    for (unit in names(unit_rows)) {
      index <- unit_rows[[unit]]
      index <- index[!is.na(x[index]) & !is.na(y[index])]
      if (length(index) == 0) {
        next
      }
      data <- frame[index, ]
      data$x <- x[index]
      data$y <- y[index]
      fit <- fit_breakpoint_unit(data, grid, settings)
      fit$unit <- unit
      fit$exposure <- exposure
      fit$outcome <- outcome
      results[[length(results) + 1]] <- fit
    }
  }
  out <- dplyr::bind_rows(results)
  if (nrow(out) == 0) {
    return(NULL)
  }
  units <- dplyr::distinct(base[c("unit", "dataset_id", "wave", "country")])
  out <- dplyr::left_join(out, units, by = "unit")
  dplyr::relocate(
    out,
    "dataset_id",
    "unit",
    "wave",
    "country",
    "exposure",
    "outcome"
  )
}

# Fit one unit's joined lines at every breakpoint and return a one-row
# tibble. The checks before fitting are the curve's.
fit_breakpoint_unit <- function(
  data,
  grid,
  settings = default_analysis_settings()
) {
  available <- nrow(data)
  design <- stage1_design(data, settings, tier = 1L)
  data <- design$data
  n <- nrow(data)
  breaks <- c(-Inf, settings$curve_knots, settings$curve_boundary[2])
  stretch <- if (n == 0) {
    0L
  } else {
    min(table(cut(data$x, breaks, right = TRUE)))
  }
  result <- function(status, ...) {
    values <- list(
      n = n,
      n_available = available,
      weighted = design$weighted,
      covariates = paste(design$covariates, collapse = " + "),
      n_clusters = NA_integer_,
      se_type = NA_character_,
      criterion_linear = NA_real_,
      criterion_quadratic = NA_real_,
      criterion_smooth = NA_real_,
      status = status
    )
    out <- tibble::as_tibble(values)
    extra <- list(...)
    for (name in c(
      "below",
      "change",
      "v_below",
      "v_change",
      "v_both",
      "criterion"
    )) {
      out[[name]] <- list(extra[[name]])
    }
    for (name in setdiff(names(extra), names(out))) {
      out[[name]] <- extra[[name]]
    }
    for (name in intersect(names(extra), names(values))) {
      out[[name]] <- extra[[name]]
    }
    out
  }
  if (n < settings$min_unit_rows) {
    return(result("fewer rows than the minimum unit size"))
  }
  basis <- curve_basis(data$x, settings)
  smooth <- colnames(basis)
  if (dplyr::n_distinct(data$x) <= length(smooth)) {
    return(result("too few distinct values of screen use for a curve"))
  }
  if (stretch < settings$curve_interval_rows) {
    return(result("too few rows in a stretch between knots for a curve"))
  }
  if (sum(data$x > max(grid)) < settings$curve_interval_rows) {
    return(result("too few rows above the last breakpoint"))
  }
  if (stats::sd(data$y) == 0) {
    return(result("no variation in the outcome"))
  }
  data[smooth] <- basis
  data$x_squared <- data$x^2
  clustering <- stage1_cluster(data)
  clustered <- !is.null(clustering$cluster)
  n_clusters <- dplyr::n_distinct(clustering$cluster_id)
  if (clustered && n_clusters < settings$min_clusters) {
    return(result("too few clusters for a curve", n_clusters = n_clusters))
  }
  data$cluster_id <- clustering$cluster_id
  data$w <- if (design$weighted) data$weight else rep(1, n)
  others <- setdiff(design$terms, "x")
  vcov <- if (clustered) stats::as.formula("~cluster_id") else "hetero"
  run <- function(terms) {
    tryCatch(
      fixest::feols(
        stats::as.formula(paste(
          "y ~",
          paste(c(terms, others), collapse = " + ")
        )),
        data = data,
        weights = ~w,
        vcov = vcov,
        notes = FALSE,
        warn = FALSE
      ),
      error = function(e) conditionMessage(e)
    )
  }
  # Rows times the log of the mean weighted squared residual.
  criterion <- function(fit) {
    n * log(sum(data$w * stats::residuals(fit)^2) / sum(data$w))
  }
  linear <- run("x")
  quadratic <- run(c("x", "x_squared"))
  curve <- run(smooth)
  if (is.character(linear) || is.character(quadratic) || is.character(curve)) {
    return(result("model failed"))
  }
  lines <- lapply(grid, function(at) {
    data$x_above <<- pmax(data$x - at, 0)
    fit <- run(c("x", "x_above"))
    if (is.character(fit)) {
      return(NULL)
    }
    estimated <- stats::coef(fit)
    if (!all(c("x", "x_above") %in% names(estimated))) {
      return(NULL)
    }
    covariance <- stats::vcov(fit)[c("x", "x_above"), c("x", "x_above")]
    if (anyNA(covariance) || any(diag(covariance) <= 0)) {
      return(NULL)
    }
    list(
      below = unname(estimated["x"]),
      change = unname(estimated["x_above"]),
      v_below = covariance[1, 1],
      v_change = covariance[2, 2],
      v_both = covariance[1, 2],
      criterion = criterion(fit)
    )
  })
  if (any(vapply(lines, is.null, logical(1)))) {
    return(result("a breakpoint is not estimable in the unit"))
  }
  along <- function(name) {
    vapply(lines, function(line) line[[name]], numeric(1))
  }
  result(
    "fitted",
    below = along("below"),
    change = along("change"),
    v_below = along("v_below"),
    v_change = along("v_change"),
    v_both = along("v_both"),
    criterion = along("criterion"),
    criterion_linear = criterion(linear),
    criterion_quadratic = criterion(quadratic),
    criterion_smooth = criterion(curve),
    n_clusters = if (clustered) n_clusters else NA_integer_,
    se_type = clustering$se_type
  )
}
