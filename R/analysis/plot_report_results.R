#' Figure: estimates with their intervals, one row each, in panels
#'
#' A forest of effects on the contrast of 1 against 4 hours of screen use a
#' day, in SD of the outcome, positive where more screen use goes with a
#' better outcome. The smallest effect of interest is marked on both sides
#' of zero. Rows that were not estimated are left out; a row with too few
#' studies to say is drawn hollow.
#'
#' @param table Rows with the columns named below and `status`.
#' @param row Name of the column that labels the rows.
#' @param panel Name of the column that defines the panels, or NULL.
#' @param group Name of a column whose values are drawn side by side in a
#'   row and told apart by colour, or NULL.
#' @param estimate,low,high Names of the estimate and its interval.
#' @param settings Settings with `smallest_effect`, or NULL for no marks.
#' @param x_label Label of the horizontal axis.
#' @return A ggplot, or NULL where no row has an estimate.
plot_report_forest <- function(
  table,
  row,
  panel = NULL,
  group = NULL,
  estimate = "contrast_estimate",
  low = "contrast_low",
  high = "contrast_high",
  settings = NULL,
  x_label = "Difference in the outcome, 4 against 1 hours a day (SD)"
) {
  if (is.null(table) || nrow(table) == 0) {
    return(NULL)
  }
  data <- tibble::tibble(
    row = table[[row]],
    estimate = table[[estimate]],
    low = table[[low]],
    high = table[[high]],
    sure = table$status %in% "pooled"
  )
  if (!is.null(panel)) {
    data$panel <- table[[panel]]
  }
  if (!is.null(group)) {
    data$group <- table[[group]]
  }
  data <- data[!is.na(data$estimate) & !is.na(data$row), ]
  if (nrow(data) == 0) {
    return(NULL)
  }
  # The first row at the top, in the order the table gives.
  rows <- if (is.factor(data$row)) {
    levels(droplevels(data$row))
  } else {
    unique(as.character(data$row))
  }
  data$row <- factor(as.character(data$row), levels = rev(rows))
  dodge <- ggplot2::position_dodge(width = 0.6)
  mapping <- if (is.null(group)) {
    ggplot2::aes(.data$estimate, .data$row)
  } else {
    ggplot2::aes(.data$estimate, .data$row, colour = .data$group)
  }
  plot <- ggplot2::ggplot(data, mapping) +
    ggplot2::geom_vline(xintercept = 0, colour = "grey40")
  if (!is.null(settings$smallest_effect)) {
    plot <- plot +
      ggplot2::geom_vline(
        xintercept = c(-1, 1) * settings$smallest_effect,
        colour = "grey70",
        linetype = "dashed"
      )
  }
  plot <- plot +
    ggplot2::geom_linerange(
      ggplot2::aes(xmin = .data$low, xmax = .data$high),
      position = dodge
    ) +
    ggplot2::geom_point(
      ggplot2::aes(shape = .data$sure),
      position = dodge,
      size = 2,
      fill = "white"
    ) +
    ggplot2::scale_shape_manual(
      values = c(`TRUE` = 16, `FALSE` = 21),
      labels = c(`TRUE` = "Estimated", `FALSE` = "Too few studies to say"),
      name = NULL,
      drop = FALSE
    ) +
    ggplot2::labs(x = x_label, y = NULL, colour = NULL) +
    theme_report()
  if (!is.null(panel)) {
    plot <- plot +
      ggplot2::facet_wrap(
        ggplot2::vars(.data$panel),
        scales = "free_y",
        ncol = 2,
        labeller = ggplot2::label_wrap_gen(32)
      )
  }
  plot
}

#' Figures: one forest for each value of a column
#'
#' @param table Rows for `plot_report_forest()`.
#' @param by Name of the column that splits the table into figures.
#' @param ... Passed to `plot_report_forest()`.
#' @return A named list of ggplots, one per value of `by` that has an
#'   estimate, in the order of the column's levels.
plot_report_forests <- function(table, by, ...) {
  if (is.null(table) || nrow(table) == 0) {
    return(list())
  }
  values <- table[[by]]
  parts <- split(
    table,
    if (is.factor(values)) {
      droplevels(values)
    } else {
      factor(values, unique(values))
    }
  )
  Filter(
    Negate(is.null),
    lapply(parts, function(part) plot_report_forest(part, ...))
  )
}

#' Figures: the pooled curves of one screen measure in one family
#'
#' Each curve is the difference in the outcome from one hour a day, in SD,
#' at the hours it can be read, with its 95% interval and the smallest
#' effect of interest marked on both sides of zero. A curve is in its
#' outcome row's own direction, so each panel says whether a higher score
#' is better or worse. A panel is one outcome
#' row, named by its specific outcome and who reported it; where a
#' specific outcome has several rows from one informant they are numbered,
#' and the table of thresholds says which row each is.
#'
#' @param curves The `curves` table of `summarise_report_curves()`.
#' @param settings Settings with `smallest_effect`.
#' @return A named list of ggplots, one per screen measure and family with
#'   a curve, named `<measure>: <family>`.
plot_report_curves <- function(curves, settings) {
  if (is.null(curves) || nrow(curves) == 0) {
    return(list())
  }
  curves$figure <- paste0(curves$measure, ": ", curves$family_label)
  curves$figure <- factor(curves$figure, levels = unique(curves$figure))
  # At the reference hour the difference is nil by construction.
  at_reference <- is.na(curves$ci_low) & curves$estimate %in% 0
  curves$ci_low[at_reference] <- 0
  curves$ci_high[at_reference] <- 0
  lapply(split(curves, curves$figure), function(part) {
    panel <- paste0(
      part$outcome_label,
      " (",
      part$informant,
      ifelse(is.na(part$higher_is), "", paste0("; higher is ", part$higher_is)),
      ")"
    )
    row <- match(part$outcome, unique(part$outcome))
    several <- tapply(row, panel, dplyr::n_distinct)[panel] > 1
    number <- stats::ave(row, panel, FUN = function(x) match(x, unique(x)))
    part$panel <- ifelse(several, paste0(panel, ", ", number), panel)
    part$panel <- factor(part$panel, levels = unique(part$panel))
    ggplot2::ggplot(part, ggplot2::aes(.data$hours, .data$estimate)) +
      ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
      ggplot2::geom_hline(
        yintercept = c(-1, 1) * settings$smallest_effect,
        colour = "grey70",
        linetype = "dashed"
      ) +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = .data$ci_low, ymax = .data$ci_high),
        fill = "grey80",
        alpha = 0.6
      ) +
      ggplot2::geom_line() +
      ggplot2::facet_wrap(
        ggplot2::vars(.data$panel),
        ncol = 3,
        labeller = ggplot2::label_wrap_gen(30)
      ) +
      ggplot2::labs(
        x = "Hours a day",
        y = "Difference in the score from one hour a day (SD)"
      ) +
      theme_report()
  })
}
