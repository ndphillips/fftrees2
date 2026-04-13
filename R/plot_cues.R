# plot_cues.R
# Plot cue accuracies in ROC space.
# -----------------------------------

#' Plot cue accuracies in ROC space
#'
#' Shows the marginal accuracy of each individual cue in the
#' sensitivity vs. (1 - specificity) ROC space.
#'
#' @param cue_stats Data frame of cue statistics from [rank_cues()].
#' @param main Character. Plot title.
#' @param top_n Integer. Number of top cues to label. Default: 5.
#' @param ... Additional parameters passed to plot.
#'
#' @keywords internal
plot_cues <- function(cue_stats, main = "Cue Accuracies", top_n = 5L, ...) {

  graphics::par(mar = c(4, 4, 3, 1))

  far <- cue_stats$far
  sens <- cue_stats$sens

  graphics::plot(far, sens,
                 xlim = c(0, 1), ylim = c(0, 1),
                 xlab = "1 - Specificity (FAR)",
                 ylab = "Sensitivity (HR)",
                 main = main,
                 pch = 21, bg = "steelblue", col = "black",
                 cex = 1.5, asp = 1)

  graphics::abline(0, 1, lty = 2, col = "gray60")

  # Label top cues
  n_label <- min(top_n, nrow(cue_stats))
  if (n_label > 0L) {
    graphics::text(far[1:n_label], sens[1:n_label] + 0.03,
                   labels = cue_stats$cue[1:n_label],
                   cex = 0.7, col = "gray20", pos = 3)
  }
}
