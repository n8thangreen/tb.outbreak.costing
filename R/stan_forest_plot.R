#' Forest plot of posterior parameter draws across years and settings
#'
#' Creates a point-and-interval forest plot from a 3D posterior array
#' (`iterations x years x settings`) stored in a legacy BUGS/JAGS object
#' (`res$BUGSoutput$sims.list[[param]]`) or passed directly as a 3D array.
#'
#' @param res A BUGS/JAGS result object containing `BUGSoutput$sims.list`, or a
#'   3D numeric array of posterior draws (`iterations x years x settings`).
#' @param param Character name of the parameter in `sims.list` (ignored when
#'   `res` is already a 3D array).
#' @param years Optional vector of year labels (defaults to `2013:(2012 + n_yr)`).
#' @param settings Optional character vector of setting labels.
#'
#' @return A `ggplot` object.
#' @importFrom dplyr rename mutate group_by summarise ungroup
#' @importFrom ggplot2 ggplot aes position_dodge xlab theme_bw theme
#'   element_blank element_text margin
#' @importFrom rlang .data
#' @importFrom stats quantile
#' @importFrom tidybayes geom_pointinterval
#' @export
stan_forest_plot <- function(
  res,
  param = NULL,
  years = NULL,
  settings = c(
    "Commercial",
    "Education",
    "Factory/workplace",
    "Hospital/clinic/care centre",
    "Other"
  )
) {
  sims <- if (is.list(res) && !is.null(res$BUGSoutput)) {
    res$BUGSoutput$sims.list[[param]]
  } else {
    res
  }

  if (is.null(years)) {
    years <- seq.int(2013L, length.out = dim(sims)[2])
  }

  plot_dat <- as.data.frame.table(sims, responseName = "prob") |>
    dplyr::rename(sim = "Var1", Year = "Var2", Setting = "Var3") |>
    dplyr::mutate(
      Year = factor(.data$Year, labels = years),
      Setting = factor(.data$Setting, labels = settings)
    ) |>
    dplyr::group_by(.data$Year, .data$Setting) |>
    dplyr::summarise(
      mean = mean(.data$prob),
      lower = stats::quantile(.data$prob, 0.025),
      upper = stats::quantile(.data$prob, 0.975),
      .groups = "drop"
    )

  ggplot2::ggplot(
    plot_dat,
    ggplot2::aes(
      x = .data$mean,
      xmin = .data$lower,
      xmax = .data$upper,
      colour = .data$Year,
      shape = .data$Setting
    )
  ) +
    tidybayes::geom_pointinterval(
      position = ggplot2::position_dodge(width = 0.8),
      size = 2
    ) +
    ggplot2::xlab("Posterior probability") +
    ggplot2::theme_bw() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = 20),
      strip.text.x = ggplot2::element_text(size = 20),
      legend.text = ggplot2::element_text(size = 20),
      legend.title = ggplot2::element_text(size = 20),
      axis.title.x = ggplot2::element_text(size = 20),
      axis.text.x = ggplot2::element_text(size = 20),
      panel.spacing = grid::unit(2, "lines"),
      plot.margin = ggplot2::margin(1, 1, 1.5, 1.2, "cm")
    )
}

stan_forest_plot_setting <- function(
  res,
  param = NULL,
  title = "",
  settings = c(
    "Commercial",
    "Education",
    "Factory/workplace",
    "Hospital/clinic/care centre",
    "Other"
  )
) {
  sims <- if (is.list(res) && !is.null(res$BUGSoutput)) {
    res$BUGSoutput$sims.list[[param]]
  } else {
    res
  }

  plot_dat <- as.data.frame.table(sims, responseName = "prob") |>
    dplyr::rename(sim = "Var1", Setting = "Var2") |>
    dplyr::mutate(Setting = factor(.data$Setting, labels = settings)) |>
    dplyr::group_by(.data$Setting) |>
    dplyr::summarise(
      mean = mean(.data$prob),
      lower = stats::quantile(.data$prob, 0.025),
      upper = stats::quantile(.data$prob, 0.975),
      .groups = "drop"
    )

  ggplot2::ggplot(
    plot_dat,
    ggplot2::aes(
      x = .data$mean,
      xmin = .data$lower,
      xmax = .data$upper,
      colour = .data$Setting
    )
  ) +
    tidybayes::geom_pointinterval(
      position = ggplot2::position_dodge(width = 0.8),
      size = 2
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = 20),
      strip.text.x = ggplot2::element_text(size = 20),
      legend.text = ggplot2::element_text(size = 20),
      legend.title = ggplot2::element_text(size = 20),
      plot.title = ggplot2::element_text(size = 35),
      axis.title.x = ggplot2::element_text(size = 20),
      axis.text.x = ggplot2::element_text(size = 20),
      panel.spacing = grid::unit(2, "lines"),
      plot.margin = ggplot2::margin(1, 1, 1.5, 1.2, "cm")
    ) +
    ggplot2::xlab(" ") +
    ggplot2::ggtitle(title)
}
