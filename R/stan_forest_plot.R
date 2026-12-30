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

# Internal helper: summarize a draws x settings matrix for forest comparison
summarize_forest_draws <- function(mat, type_label, point_stat) {
  mat <- as.matrix(mat)
  if (is.null(colnames(mat))) {
    stop("`mat` must have column names identifying settings.", call. = FALSE)
  }

  rows <- lapply(seq_len(ncol(mat)), function(j) {
    x <- mat[, j]
    med_val <- stats::median(x, na.rm = TRUE)
    mean_val <- mean(x, na.rm = TRUE)
    pt <- if (point_stat == "mean") mean_val else med_val
    qs <- stats::quantile(
      x,
      probs = c(0.025, 0.25, 0.75, 0.975),
      na.rm = TRUE,
      names = FALSE
    )
    data.frame(
      Setting = colnames(mat)[j],
      Type = type_label,
      point = pt,
      median = med_val,
      mean = mean_val,
      l95 = qs[1],
      l50 = qs[2],
      u50 = qs[3],
      u95 = qs[4],
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, rows)
}

# Internal helper: optionally append a rowSums() Total column excluding any
# pre-existing pooled/hierarchical summary columns
append_total_column <- function(mat) {
  mat <- as.matrix(mat)
  if ("Total" %in% colnames(mat)) {
    return(mat)
  }
  summary_cols <- c(
    "Total",
    "Overall (any incident)",
    "New setting (hierarchical)"
  )
  keep <- setdiff(colnames(mat), summary_cols)
  if (length(keep) == 0L) {
    stop("No setting columns available to sum into 'Total'.", call. = FALSE)
  }
  cbind(mat, Total = rowSums(mat[, keep, drop = FALSE]))
}

#' Forest plot comparing Posterior Expected vs. Posterior Predictive intervals
#'
#' Creates a side-by-side dodged forest plot comparing narrow posterior
#' expected (marginal) intervals against wider posterior predictive intervals
#' across individual settings, service-wide pooled totals, and hierarchical
#' new-setting predictions (addressing GitHub Issue #2).
#'
#' Each interval displays a point estimate (median or mean), a thick 50%
#' inner interval (IQR), and a thin 95% outer interval (CrI / PI).
#'
#' @param expected_mat Numeric matrix or data frame (`draws x settings`) of
#'   posterior expected values, with setting names as column names.
#' @param predictive_mat Numeric matrix or data frame (`draws x settings`) of
#'   posterior predictive values, with setting names as column names.
#' @param title Optional plot title.
#' @param x_label X-axis label (default `"Count"`).
#' @param setting_order Optional character vector controlling top-to-bottom
#'   Y-axis order. By default, pooled/hierarchical rows (`"Total"`,
#'   `"Overall (any incident)"`, `"New setting (hierarchical)"`) are placed at
#'   the top, followed by individual settings.
#' @param add_total Logical; if `TRUE` and `"Total"` is not already a column,
#'   appends a `"Total"` column equal to `rowSums()` of the non-summary columns
#'   of each matrix before summarizing.
#' @param point_stat Point statistic displayed inside each interval: `"median"`
#'   (default), `"mean"`, or `"both"` (plots median as a filled circle and mean
#'   as a white-filled diamond).
#' @param x_trans Optional x-axis transformation passed to
#'   [ggplot2::scale_x_continuous()] (default `"identity"`; e.g., `"log10"` or
#'   `"pseudo_log"`).
#' @param x_limits Optional numeric length-2 vector of x-axis limits passed to
#'   [ggplot2::coord_cartesian()].
#'
#' @return A `ggplot` object.
#' @export
stan_forest_plot_comparison <- function(
  expected_mat,
  predictive_mat,
  title = "",
  x_label = "Count",
  setting_order = NULL,
  add_total = FALSE,
  point_stat = c("median", "mean", "both"),
  x_trans = "identity",
  x_limits = NULL
) {
  point_stat <- match.arg(point_stat)

  exp_m <- as.matrix(expected_mat)
  pred_m <- as.matrix(predictive_mat)

  if (is.null(colnames(exp_m)) || is.null(colnames(pred_m))) {
    stop(
      "`expected_mat` and `predictive_mat` must have column names.",
      call. = FALSE
    )
  }

  if (isTRUE(add_total)) {
    exp_m <- append_total_column(exp_m)
    pred_m <- append_total_column(pred_m)
  }

  df_exp <- summarize_forest_draws(exp_m, "Posterior Expected", point_stat)
  df_pred <- summarize_forest_draws(pred_m, "Posterior Predictive", point_stat)
  plot_dat <- rbind(df_exp, df_pred)

  all_settings <- unique(c(colnames(pred_m), colnames(exp_m)))
  if (is.null(setting_order)) {
    priority <- c(
      "Total",
      "Overall (any incident)",
      "New setting (hierarchical)"
    )
    top_rows <- intersect(priority, all_settings)
    other_rows <- setdiff(all_settings, top_rows)
    setting_order <- c(top_rows, other_rows)
  }

  plot_dat <- plot_dat[plot_dat$Setting %in% setting_order, , drop = FALSE]
  plot_dat$Setting <- factor(plot_dat$Setting, levels = rev(setting_order))
  plot_dat$Type <- factor(
    plot_dat$Type,
    levels = c("Posterior Expected", "Posterior Predictive")
  )

  dodge <- ggplot2::position_dodge(width = 0.55)

  p <- ggplot2::ggplot(
    plot_dat,
    ggplot2::aes(y = .data$Setting, colour = .data$Type)
  ) +
    ggplot2::geom_linerange(
      ggplot2::aes(xmin = .data$l95, xmax = .data$u95),
      linewidth = 0.7,
      position = dodge
    ) +
    ggplot2::geom_linerange(
      ggplot2::aes(xmin = .data$l50, xmax = .data$u50),
      linewidth = 2.0,
      position = dodge
    )

  if (point_stat == "both") {
    p <- p +
      ggplot2::geom_point(
        ggplot2::aes(x = .data$median, shape = "Median"),
        size = 2.7,
        position = dodge
      ) +
      ggplot2::geom_point(
        ggplot2::aes(x = .data$mean, shape = "Mean"),
        size = 2.7,
        fill = "white",
        stroke = 1.0,
        position = dodge
      ) +
      ggplot2::scale_shape_manual(
        name = NULL,
        values = c("Median" = 16, "Mean" = 23)
      ) +
      ggplot2::guides(
        shape = ggplot2::guide_legend(
          override.aes = list(fill = "white", colour = "grey20")
        )
      )
  } else {
    p <- p +
      ggplot2::geom_point(
        ggplot2::aes(x = .data$point),
        size = 2.8,
        position = dodge
      )
  }

  p <- p +
    ggplot2::scale_color_manual(
      name = NULL,
      values = c(
        "Posterior Expected" = "#1C366B",
        "Posterior Predictive" = "#D95F02"
      )
    ) +
    ggplot2::labs(title = title, x = x_label, y = NULL) +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 13, face = "bold"),
      axis.text = ggplot2::element_text(size = 10),
      axis.title.x = ggplot2::element_text(size = 11),
      panel.grid.major.y = ggplot2::element_line(
        colour = "grey90",
        linetype = "dashed"
      ),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      legend.text = ggplot2::element_text(size = 11)
    )

  if (!identical(x_trans, "identity")) {
    p <- p + ggplot2::scale_x_continuous(transform = x_trans)
  }

  if (!is.null(x_limits)) {
    p <- p + ggplot2::coord_cartesian(xlim = x_limits)
  }

  p
}
