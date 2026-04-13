# plot_tree.R
# Plot a tree diagram for an FFT.
# ---------------------------------

#' Plot an FFT tree diagram
#'
#' Draws a visual representation of a fast-and-frugal tree, showing
#' each node's cue, threshold, direction, and exit.
#'
#' @param x An fft object.
#' @param tree Integer. Which tree to plot.
#' @param data_type Character. "train" or "test".
#' @param main Character. Plot title.
#' @param ... Additional parameters.
#'
#' @keywords internal
plot_tree <- function(x, tree = 1L, data_type = "train", main = "FFT", ...) {

  defs <- x$trees$definitions[tree, ]
  cues <- defs$cue[[1]]
  directions <- defs$direction[[1]]
  thresholds <- defs$threshold[[1]]
  exits <- defs$exit[[1]]
  n_nodes <- length(cues)

  # Get stats for labels
  stats <- x$stats[[data_type]]
  s <- if (!is.null(stats) && tree <= nrow(stats)) stats[tree, ] else NULL

  # Setup plot area
  graphics::par(mar = c(1, 1, 3, 1))
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))
  graphics::title(main = main, cex.main = 1.2)

  # Layout: nodes stacked vertically

  node_height <- 0.8 / n_nodes
  node_width <- 0.4
  x_center <- 0.35

  for (i in seq_len(n_nodes)) {
    y_top <- 0.9 - (i - 1) * node_height
    y_mid <- y_top - node_height / 2
    y_bot <- y_top - node_height

    # Draw node box
    graphics::rect(x_center - node_width / 2, y_bot + node_height * 0.1,
                   x_center + node_width / 2, y_top - node_height * 0.1,
                   col = "gray95", border = "gray40", lwd = 1.5)

    # Node label
    label <- paste0(cues[i], " ", directions[i], " ", thresholds[i])
    graphics::text(x_center, y_mid, label, cex = 0.9, font = 2)

    # Exit arrows and labels
    exit_i <- exits[i]
    exit_x <- x_center + node_width / 2 + 0.05

    if (exit_i == 1) {
      # Right exit = TRUE
      graphics::text(exit_x + 0.1, y_mid, "TRUE", col = "forestgreen",
                     cex = 0.8, font = 2)
      graphics::arrows(x_center + node_width / 2, y_mid,
                       exit_x, y_mid, length = 0.08, col = "forestgreen")
    } else if (exit_i == 0) {
      # Right exit = FALSE
      graphics::text(exit_x + 0.1, y_mid, "FALSE", col = "firebrick",
                     cex = 0.8, font = 2)
      graphics::arrows(x_center + node_width / 2, y_mid,
                       exit_x, y_mid, length = 0.08, col = "firebrick")
    } else {
      # Bidirectional (final node)
      graphics::text(exit_x + 0.12, y_mid + 0.02, "TRUE",
                     col = "forestgreen", cex = 0.7, font = 2)
      graphics::text(exit_x + 0.12, y_mid - 0.02, "FALSE",
                     col = "firebrick", cex = 0.7, font = 2)
      graphics::arrows(x_center + node_width / 2, y_mid,
                       exit_x, y_mid, length = 0.08, col = "gray40")
    }

    # Connect to next node
    if (i < n_nodes) {
      graphics::arrows(x_center, y_bot + node_height * 0.1,
                       x_center, y_bot - node_height * 0.1 + node_height * 0.1,
                       length = 0.08, col = "gray40")
    }
  }

  # Performance annotation
  if (!is.null(s)) {
    perf_text <- sprintf("acc=%.2f  bacc=%.2f  sens=%.2f  spec=%.2f",
                         s$acc, s$bacc, s$sens, s$spec)
    graphics::text(0.5, 0.02, perf_text, cex = 0.75, col = "gray30")
  }
}
