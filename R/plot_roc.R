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

  graphics::par(mar = c(2.5, 2.5, 1.5, 0.5))

  # Base plot with fixed 0-1 axes
  graphics::plot(
    NULL,
    xlim = c(0, 1), ylim = c(0, 1),
    xlab = "", ylab = "",
    main = if (nchar(main) > 0) main else "ROC",
    cex.main = 0.9,
    xaxt = "n", yaxt = "n",
    asp = 1
  )

  # Axes with explicit 0-1 range and ticks
  graphics::axis(1, at = seq(0, 1, 0.25), cex.axis = 0.7, mgp = c(2, 0.5, 0))
  graphics::axis(2, at = seq(0, 1, 0.25), cex.axis = 0.7, mgp = c(2, 0.5, 0))
  graphics::mtext("1 - Specificity", side = 1, line = 2, cex = 0.65)
  graphics::mtext("Sensitivity", side = 2, line = 2, cex = 0.65)

  # Diagonal (chance level)
  graphics::abline(0, 1, lty = 2, col = "gray70")

  # Grid
  graphics::abline(h = seq(0, 1, 0.25), col = "gray90", lty = 1)
  graphics::abline(v = seq(0, 1, 0.25), col = "gray90", lty = 1)

  # Box
  graphics::box()

  if (is.null(stats) || nrow(stats) == 0L) return(invisible(NULL))

  far <- stats$far
  sens <- stats$sens

  # Clamp to [0, 1]
  far <- pmin(pmax(far, 0), 1)
  sens <- pmin(pmax(sens, 0), 1)

  # All trees as open circles
  graphics::points(far, sens, pch = 21, bg = "white", col = "gray40", cex = 1.5)

  # Tree number labels
  for (i in seq_len(nrow(stats))) {
    graphics::text(far[i], sens[i], labels = i, cex = 0.55, col = "gray40")
  }

  # Highlight selected tree
  if (tree <= nrow(stats)) {
    graphics::points(far[tree], sens[tree], pch = 21,
                     bg = "#5dade2", col = "black", cex = 2.2, lwd = 1.5)
    graphics::text(far[tree], sens[tree],
                   labels = tree, cex = 0.6, col = "white", font = 2)
  }
}
