# plot_confusion.R
# Plot a 2x2 confusion matrix with icons instead of fill colours.
# -----------------------------------------------------------------

#' Plot a confusion matrix
#'
#' Each cell shows the outcome icon at the top (shape = truth class,
#' colour = correct/error) and the count below. No background fill.
#'
#' @param hi,fa,mi,cr Integer counts.
#' @param decision_labels Character vector of length 2.
#' @param ... Additional parameters.
#'
#' @keywords internal
plot_confusion <- function(hi, fa, mi, cr,
                           decision_labels = c("False", "True"), ...) {

  graphics::par(mar = c(1, 2, 1.5, 0.5))
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))
  graphics::title(main = "Confusion Matrix", cex.main = 0.9)

  n <- hi + fa + mi + cr

  # Cell centres
  cx <- c(0.35, 0.65)   # Decision FALSE, Decision TRUE
  cy <- c(0.62, 0.32)   # Truth TRUE (top), Truth FALSE (bottom)
  w <- 0.26
  h <- 0.22

  col_correct <- grDevices::adjustcolor("#27ae60", 0.5)
  col_error   <- grDevices::adjustcolor("#c0392b", 0.5)

  # Cell definitions: (decision_col, truth_row) -> outcome
  # pch: 24 = triangle (Truth TRUE), 21 = circle (Truth FALSE)
  cells <- list(
    # Hit: decision=TRUE, truth=TRUE -> correct triangle (green)
    list(name = "Hit",  val = hi, x = 2, y = 1, pch = 24, bg = col_correct),
    # FA:  decision=TRUE, truth=FALSE -> error circle (red)
    list(name = "FA",   val = fa, x = 2, y = 2, pch = 21, bg = col_error),
    # Miss: decision=FALSE, truth=TRUE -> error triangle (red)
    list(name = "Miss", val = mi, x = 1, y = 1, pch = 24, bg = col_error),
    # CR:  decision=FALSE, truth=FALSE -> correct circle (green)
    list(name = "CR",   val = cr, x = 1, y = 2, pch = 21, bg = col_correct)
  )

  for (cell in cells) {
    x <- cx[cell$x]
    y <- cy[cell$y]

    # White cell with border (no fill colour)
    graphics::rect(x - w/2, y - h/2, x + w/2, y + h/2,
                   col = "white", border = "gray50")

    # Icon at top-centre of the cell
    graphics::points(x, y + h * 0.22, pch = cell$pch, bg = cell$bg,
                     col = "black", cex = 1.5, lwd = 1)

    # Count in the centre
    graphics::text(x, y - h * 0.10, cell$val, cex = 1.2, font = 2)

    # Label at bottom of cell
    graphics::text(x, y - h * 0.32, cell$name, cex = 0.60, col = "gray40")
  }

  # Column headers (Decision)
  graphics::text(0.50, 0.88, "Decision", cex = 0.75, font = 2)
  graphics::text(cx[1], 0.82, decision_labels[1], cex = 0.7)
  graphics::text(cx[2], 0.82, decision_labels[2], cex = 0.7)

  # Row headers (Truth)
  graphics::text(0.07, 0.47, "Truth", cex = 0.75, font = 2, srt = 90)
  graphics::text(0.13, cy[1], decision_labels[2], cex = 0.7, srt = 90)
  graphics::text(0.13, cy[2], decision_labels[1], cex = 0.7, srt = 90)

  # Overall accuracy at bottom
  acc <- (hi + cr) / n
  graphics::text(0.50, 0.06,
                 sprintf("acc = %.1f%%  (%d/%d)", acc * 100, hi + cr, n),
                 cex = 0.7, col = "gray30")
}
