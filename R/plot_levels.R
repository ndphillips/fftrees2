# plot_levels.R
# Plot accuracy level bars for an FFT.
# -------------------------------------

#' Plot accuracy level bars
#'
#' Draws vertical bars showing key performance metrics: sensitivity,
#' specificity, accuracy, and balanced/weighted accuracy. A dashed
#' baseline reference line is shown on the accuracy bar.
#'
#' @param s One-row data frame of tree statistics.
#' @param sens_w Numeric. Sensitivity weight.
#' @param criterion_v Logical vector of criterion values (for baseline).
#'
#' @keywords internal
plot_levels <- function(s, sens_w = 0.50, criterion_v = NULL) {

  graphics::par(mar = c(1, 0.5, 1.5, 0.5))
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))
  graphics::title(main = "Accuracy", cex.main = 0.9)

  # Metrics to display
  metric_names <- c("sens", "spec", "acc")
  metric_labels <- c("Sens", "Spec", "Acc")

  # Add bacc or wacc depending on sens_w
  if (abs(sens_w - 0.50) < 1e-6) {
    metric_names <- c(metric_names, "bacc")
    metric_labels <- c(metric_labels, "BAcc")
  } else {
    metric_names <- c(metric_names, "wacc")
    metric_labels <- c(metric_labels, paste0("WAcc\n(w=", sens_w, ")"))
  }

  n_bars <- length(metric_names)
  bar_width <- 0.12
  spacing <- 0.8 / n_bars
  bar_bottom <- 0.15
  bar_top <- 0.85
  bar_range <- bar_top - bar_bottom

  # Colors
  bar_cols <- c("#3498db", "#9b59b6", "#2ecc71", "#e67e22")

  for (i in seq_len(n_bars)) {
    x_center <- 0.1 + (i - 0.5) * spacing
    val <- s[[metric_names[i]]]
    if (is.na(val)) val <- 0

    # Bar background (light gray)
    graphics::rect(
      x_center - bar_width / 2, bar_bottom,
      x_center + bar_width / 2, bar_top,
      col = "gray95", border = "gray80"
    )

    # Filled bar
    fill_top <- bar_bottom + val * bar_range
    graphics::rect(
      x_center - bar_width / 2, bar_bottom,
      x_center + bar_width / 2, fill_top,
      col = bar_cols[i], border = NA
    )

    # Value label above bar
    graphics::text(x_center, fill_top + 0.04,
                   sprintf("%.2f", val), cex = 0.7, font = 2)

    # Metric name below
    graphics::text(x_center, bar_bottom - 0.06,
                   metric_labels[i], cex = 0.65)

    # Baseline reference on accuracy bar
    if (metric_names[i] == "acc" && !is.null(criterion_v)) {
      base_rate <- mean(criterion_v, na.rm = TRUE)
      baseline <- max(base_rate, 1 - base_rate)
      bl_y <- bar_bottom + baseline * bar_range
      graphics::segments(
        x_center - bar_width / 2 - 0.01, bl_y,
        x_center + bar_width / 2 + 0.01, bl_y,
        lty = 2, col = "gray30", lwd = 1.5
      )
      graphics::text(x_center + bar_width / 2 + 0.03, bl_y,
                     "BL", cex = 0.5, col = "gray40")
    }
  }

  # Y-axis reference lines
  for (tick in c(0, 0.5, 1.0)) {
    y_pos <- bar_bottom + tick * bar_range
    graphics::segments(0.05, y_pos, 0.08, y_pos, col = "gray60")
    graphics::text(0.04, y_pos, sprintf("%.1f", tick),
                   cex = 0.5, col = "gray50", adj = 1)
  }
}
