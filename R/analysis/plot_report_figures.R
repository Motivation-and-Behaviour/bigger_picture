#' The shared look of the report's descriptive figures
#'
#' @return A ggplot theme.
theme_report <- function() {
  ggplot2::theme_minimal(base_size = 10) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      legend.position = "bottom"
    )
}

#' Figure: datasets by collection period and school stage
#'
#' @param grids The list from `summarise_sample_grids()`.
#' @return A ggplot: a grid of cells, each labelled with its number of
#'   datasets and shaded by its observations.
plot_report_sample_grid <- function(grids) {
  cells <- grids$year_stage
  cells$label <- paste0(cells$period, "–", cells$period + 4)
  cells$label <- factor(cells$label, levels = unique(cells$label))
  ggplot2::ggplot(
    cells,
    ggplot2::aes(.data$label, .data$stage, fill = .data$observations)
  ) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::geom_text(
      ggplot2::aes(label = .data$datasets),
      colour = "white",
      size = 3
    ) +
    ggplot2::scale_fill_viridis_c(
      trans = "log10",
      labels = scales::label_comma(),
      name = "Observations",
      end = 0.85
    ) +
    ggplot2::labs(x = "Collection years", y = NULL) +
    theme_report() +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
      legend.key.width = grid::unit(1.5, "cm")
    )
}

#' Figure: a pooled statistic across an ordered axis, one panel per row
#'
#' The median dataset as a point, the middle half of datasets as a line, and
#' the number of datasets above it.
#'
#' @param table A pooled table with `datasets` and the three columns named
#'   below.
#' @param x Name of the column on the horizontal axis.
#' @param stem Stem of the statistic: `<stem>_mid`, `_low` and `_high`; an
#'   empty string for columns named `mid`, `low` and `high`.
#' @param panel Name of the column that defines the panels.
#' @param y_label Label of the vertical axis.
#' @param x_label Label of the horizontal axis, or NULL.
#' @param percent Whether the statistic is a share, shown in percent.
#' @param connect Whether to join the points, for an axis of time.
#' @return A ggplot.
plot_report_pooled <- function(
  table,
  x,
  stem,
  panel,
  y_label,
  x_label = NULL,
  percent = FALSE,
  connect = FALSE
) {
  column <- function(part) {
    if (nzchar(stem)) paste0(stem, "_", part) else part
  }
  data <- tibble::tibble(
    x = table[[x]],
    panel = table[[panel]],
    mid = table[[column("mid")]],
    low = table[[column("low")]],
    high = table[[column("high")]],
    datasets = table$datasets
  )
  plot <- ggplot2::ggplot(data, ggplot2::aes(.data$x, .data$mid))
  if (connect) {
    plot <- plot + ggplot2::geom_line(colour = "grey70")
  }
  plot <- plot +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = .data$low, ymax = .data$high),
      colour = "grey45"
    ) +
    ggplot2::geom_point(size = 1.8) +
    ggplot2::geom_text(
      ggplot2::aes(y = .data$high, label = .data$datasets),
      vjust = -0.6,
      size = 2.5,
      colour = "grey30"
    ) +
    ggplot2::facet_wrap(
      ggplot2::vars(.data$panel),
      scales = "free_y",
      axes = "all_x",
      ncol = 3,
      labeller = ggplot2::label_wrap_gen(28)
    ) +
    ggplot2::scale_y_continuous(
      labels = if (percent) scales::label_percent() else ggplot2::waiver(),
      limits = c(0, NA),
      expand = ggplot2::expansion(mult = c(0, 0.25))
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = x_label, y = y_label) +
    theme_report() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 40, hjust = 1),
      panel.spacing = grid::unit(1, "lines"),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 28)),
      plot.margin = ggplot2::margin(5, 10, 5, 10)
    )
  plot
}
