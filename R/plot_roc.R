# plot_roc.R
# Plot ROC space for FFT performance.
# ------------------------------------

#' Plot tree performance in ROC space
#'
#' @param stats Data frame of tree statistics.
#' @param tree Integer. Which tree to highlight.
#' @param main Character. Plot title.
#' @param ... Additional parameters passed to plot.
#'
#' @keywords internal
plot_roc <- function(stats, tree = 1L, main = "ROC", ...) {

  graphics::par(mar = c(4, 4, 3, 1))

  # Base plot
  graphics::plot(NULL, xlim = c(0, 1), ylim = c(0, 1),
                 xlab = "1 - Specificity (FAR)", ylab = "Sensitivity (HR)",
                 main = main, asp = 1)

  # Diagonal (chance level)
  graphics::abline(0, 1, lty = 2, col = "gray60")

  if (is.null(stats) || nrow(stats) == 0L) return(invisible(NULL))

  far <- stats$far
  sens <- stats$sens

  # All trees as open circles
  graphics::points(far, sens, pch = 21, bg = "white", col = "gray40", cex = 1.5)

  # Highlight selected tree
  if (tree <= nrow(stats)) {
    graphics::points(far[tree], sens[tree], pch = 21,
                     bg = "steelblue", col = "black", cex = 2)
    graphics::text(far[tree], sens[tree] - 0.05,
                   labels = tree, cex = 0.8, col = "steelblue", font = 2)
  }
}
