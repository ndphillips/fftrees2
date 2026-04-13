# plot_confusion.R
# Plot a 2x2 confusion matrix.
# ------------------------------

#' Plot a confusion matrix
#'
#' @param hi Integer. Hits (true positives).
#' @param fa Integer. False alarms (false positives).
#' @param mi Integer. Misses (false negatives).
#' @param cr Integer. Correct rejections (true negatives).
#' @param main Character. Plot title.
#' @param ... Additional parameters.
#'
#' @keywords internal
plot_confusion <- function(hi, fa, mi, cr, main = "Confusion Matrix", ...) {

  graphics::par(mar = c(1, 1, 3, 1))
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))
  graphics::title(main = main, cex.main = 1)

  n <- hi + fa + mi + cr

  # 2x2 grid
  cx <- c(0.35, 0.65)
  cy <- c(0.65, 0.35)
  w <- 0.25
  h <- 0.2

  # Colors
  cols <- c(
    hi = "#a8d5a2",  # green
    fa = "#f5b7b1",  # red
    mi = "#f5b7b1",  # red
    cr = "#a8d5a2"   # green
  )

  # Draw cells
  vals <- c(hi = hi, fa = fa, mi = mi, cr = cr)
  positions <- list(hi = c(2, 1), fa = c(2, 2), mi = c(1, 1), cr = c(1, 2))
  labels <- c(hi = "Hit", fa = "FA", mi = "Miss", cr = "CR")

  for (cell in names(vals)) {
    pos <- positions[[cell]]
    x <- cx[pos[1]]
    y <- cy[pos[2]]
    graphics::rect(x - w/2, y - h/2, x + w/2, y + h/2,
                   col = cols[cell], border = "gray40")
    graphics::text(x, y + 0.03, labels[cell], cex = 0.7, col = "gray30")
    graphics::text(x, y - 0.04, vals[cell], cex = 1.1, font = 2)
  }

  # Axis labels
  graphics::text(0.5, 0.92, "Decision", cex = 0.8, font = 2)
  graphics::text(cx[1], 0.85, "FALSE", cex = 0.7)
  graphics::text(cx[2], 0.85, "TRUE", cex = 0.7)

  graphics::text(0.08, 0.5, "Truth", cex = 0.8, font = 2, srt = 90)
  graphics::text(0.15, cy[1], "TRUE", cex = 0.7, srt = 90)
  graphics::text(0.15, cy[2], "FALSE", cex = 0.7, srt = 90)

  # Accuracy annotation
  acc <- (hi + cr) / n
  graphics::text(0.5, 0.08, sprintf("Accuracy: %.1f%% (%d/%d)",
                                    acc * 100, hi + cr, n),
                 cex = 0.8, col = "gray30")
}
