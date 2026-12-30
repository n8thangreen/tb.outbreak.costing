#' Arrange multiple ggplot objects with a single shared legend
#'
#' Adapted from the `egg` package vignette.
#'
#' @param ... `ggplot` objects to arrange.
#' @param ncol Number of columns in the plot grid.
#' @param nrow Number of rows in the plot grid.
#' @param position Legend placement: `"bottom"`, `"right"`, or `"top"`.
#'
#' @return Invisibly returns the combined `gtable` grob.
#' @importFrom ggplot2 ggplotGrob theme
#' @importFrom grid unit unit.c grid.newpage grid.draw
#' @importFrom gridExtra arrangeGrob
#' @export
grid_arrange_shared_legend <- function(
  ...,
  ncol = length(list(...)),
  nrow = 1,
  position = c("bottom", "right", "top")
) {
  plots <- list(...)
  position <- match.arg(position)

  g <- ggplot2::ggplotGrob(
    plots[[1]] + ggplot2::theme(legend.position = position)
  )$grobs

  legend <- g[[which(vapply(g, function(x) x$name, character(1)) == "guide-box")]]

  lheight <- sum(legend$height)
  lwidth <- sum(legend$width)

  gl <- lapply(plots, function(x) x + ggplot2::theme(legend.position = "none"))
  gl <- c(gl, ncol = ncol, nrow = nrow)

  combined <- switch(
    position,
    "bottom" = gridExtra::arrangeGrob(
      do.call(gridExtra::arrangeGrob, gl),
      legend,
      ncol = 1,
      heights = grid::unit.c(grid::unit(1, "npc") - lheight, lheight)
    ),
    "top" = gridExtra::arrangeGrob(
      legend,
      do.call(gridExtra::arrangeGrob, gl),
      ncol = 1,
      heights = grid::unit.c(lheight, grid::unit(1, "npc") - lheight)
    ),
    "right" = gridExtra::arrangeGrob(
      do.call(gridExtra::arrangeGrob, gl),
      legend,
      ncol = 2,
      widths = grid::unit.c(grid::unit(1, "npc") - lwidth, lwidth)
    )
  )

  grid::grid.newpage()
  grid::grid.draw(combined)

  invisible(combined)
}
