# plot_header.R
# Plot the top header panel showing data summary with icons.
# Uses the same grid_step, icon_cex, and max_rows as the tree panel.
# -------------------------------------------------------------------

#' Plot header panel with data summary and icon arrays
#'
#' @param criterion_v Logical vector of criterion values.
#' @param data_type Character. "train" or "test".
#' @param main Character. Plot title.
#' @param decision_labels Character vector of length 2.
#' @param n_per_icon Cases per icon.
#' @param grid_step Square grid spacing (same as tree panel).
#' @param icon_cex Icon size (same as tree panel).
#' @param max_rows Maximum rows of icons (same as tree panel).
#'
#' @keywords internal
plot_header <- function(criterion_v, data_type, main,
                        decision_labels = c("False", "True"),
                        n_per_icon = 1,
                        grid_step = 0.03,
                        icon_cex = 1.0,
                        max_rows = 5L) {

  graphics::par(mar = c(0, 0.5, 0, 0.5))
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))

  # Title + N on one line at the very top
  label <- if (data_type == "train") "Training" else "Testing"
  graphics::text(0.50, 0.93, paste0(main, "   |   ", label, ": N = ",
                                    length(criterion_v)),
                 cex = 1.0, font = 2)

  n_total <- length(criterion_v)
  n_true  <- sum(criterion_v, na.rm = TRUE)
  n_false <- n_total - n_true
  p_true  <- n_true / n_total

  # --- Icon arrays ---
  # Use the SAME max_rows as the tree panel so row count matches
  n_false_icons <- ceiling(n_false / n_per_icon)
  n_true_icons  <- ceiling(n_true / n_per_icon)

  n_false_cols <- if (n_false_icons > 0) ceiling(n_false_icons / max_rows) else 0L
  n_true_cols  <- if (n_true_icons > 0)  ceiling(n_true_icons / max_rows)  else 0L
  gap_cols <- if (n_false_cols > 0 && n_true_cols > 0) 1L else 0L
  total_cols <- n_false_cols + gap_cols + n_true_cols

  # Centre the grid horizontally
  actual_width <- total_cols * grid_step
  x_start <- 0.50 - actual_width / 2 + grid_step / 2

  # Fill the panel: icons from near the bottom up to just below the title.
  # The grid_step from the tree panel may be too small for this shorter panel,
  # so scale it up to fill the available vertical space.
  avail_height <- 0.80  # from y=0.05 to y=0.85
  header_grid_step <- avail_height / max_rows
  # Keep square: also cap by horizontal fit
  header_grid_step <- min(header_grid_step, 0.70 / max(total_cols, 1))
  # Use the tree's icon_cex scaled proportionally
  header_icon_cex <- icon_cex * (header_grid_step / grid_step)

  # Override for header drawing
  grid_step <- header_grid_step
  icon_cex <- header_icon_cex

  # Recompute horizontal centering with new grid_step
  actual_width <- total_cols * grid_step
  x_start <- 0.50 - actual_width / 2 + grid_step / 2

  y_bottom <- 0.05

  neutral_bg <- grDevices::adjustcolor("gray50", 0.35)

  # False icons (circles)
  if (n_false_icons > 0) {
    draw_square_grid(
      n = n_false_icons, max_rows = max_rows,
      x_start = x_start, y_bottom = y_bottom,
      grid_step = grid_step, icon_cex = icon_cex,
      pch = 21, bg = neutral_bg, col = "black"
    )
  }

  # True icons (triangles)
  if (n_true_icons > 0) {
    right_x_start <- x_start + (n_false_cols + gap_cols) * grid_step
    draw_square_grid(
      n = n_true_icons, max_rows = max_rows,
      x_start = right_x_start, y_bottom = y_bottom,
      grid_step = grid_step, icon_cex = icon_cex,
      pch = 24, bg = neutral_bg, col = "black"
    )
  }

  # Separator
  if (n_false_cols > 0 && n_true_cols > 0) {
    sep_x <- x_start + n_false_cols * grid_step + (gap_cols * grid_step) / 2 - grid_step / 2
    sep_top <- y_bottom + (max_rows - 1) * grid_step
    graphics::segments(sep_x, y_bottom - grid_step * 0.4,
                       sep_x, sep_top + grid_step * 0.4,
                       col = "gray70", lty = 3, lwd = 0.5)
  }

  # Labels on the outside, vertically centred
  mid_y <- y_bottom + (max_rows - 1) * grid_step / 2

  false_x <- x_start - grid_step * 0.6
  graphics::text(false_x, mid_y,
                 paste0(n_false, " (", round((1 - p_true) * 100), "%)"),
                 cex = 0.75, col = "gray30", adj = 1)

  true_x <- x_start + (n_false_cols + gap_cols + n_true_cols - 1) * grid_step + grid_step * 0.6
  graphics::text(true_x, mid_y,
                 paste0(n_true, " (", round(p_true * 100), "%)"),
                 cex = 0.75, col = "gray30", adj = 0)
}
