# plot_tree.R
# Plot a tree diagram with three-column layout:
#   Decide False | Nodes | Decide True
# -----------------------------------------------------------

#' Plot an FFT tree diagram with icon arrays
#'
#' @param x An fft object.
#' @param tree Integer. Which tree to plot.
#' @param data_type Character. "train" or "test".
#' @param main Character. Plot title.
#' @param decisions List of per-tree decision data frames (optional).
#' @param n_per_icon Cases per icon. NULL = auto-scale.
#' @param decision_labels Character vector of length 2.
#' @param ... Additional parameters.
#'
#' @keywords internal
plot_tree <- function(x, tree = 1L, data_type = "train", main = "FFT",
                      decisions = NULL, n_per_icon = NULL,
                      decision_labels = c("False", "True"),
                      .grid_step = NULL, .icon_cex = NULL, ...) {

  defs <- x$trees$definitions[tree, ]
  cues <- defs$cue[[1]]
  directions <- defs$direction[[1]]
  thresholds <- defs$threshold[[1]]
  exits <- defs$exit[[1]]
  n_nodes <- length(cues)

  dec_df <- NULL
  if (!is.null(decisions) && tree <= length(decisions)) {
    dec_df <- decisions[[tree]]
  }

  level_counts <- compute_level_counts(dec_df, n_nodes)

  # --- Auto-scale n_per_icon ---
  if (is.null(n_per_icon) && !is.null(dec_df)) {
    max_side <- max(
      sum(dec_df$criterion, na.rm = TRUE),
      sum(!dec_df$criterion, na.rm = TRUE)
    )
    candidates <- c(1, 2, 5, 10, 20, 50, 100, 500, 1000, 10000)
    n_per_icon <- candidates[1]
    for (cand in candidates) {
      if (ceiling(max_side / cand) <= 50) {
        n_per_icon <- cand
        break
      }
    }
  }
  if (is.null(n_per_icon)) n_per_icon <- 1

  # --- Setup plot ---
  graphics::par(mar = c(0, 0.5, 0, 0.5))
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))

  # --- Column geometry ---
  col_false_left  <- 0.02
  col_false_right <- 0.30
  col_node_left   <- 0.32
  col_node_right  <- 0.68
  col_true_left   <- 0.70
  col_true_right  <- 0.98
  col_node_center <- (col_node_left + col_node_right) / 2

  # Vertical: fill the full 0-1 range, with a small count zone below last node
  top_y    <- 0.97
  bottom_y <- 0.01
  usable_y <- top_y - bottom_y
  n_rows_total <- n_nodes + 0.4  # small extra for count labels below final node
  row_height <- usable_y / max(n_rows_total, 1)

  # Column headers
  graphics::text((col_false_left + col_false_right) / 2, top_y + 0.03,
                 paste("Decide", decision_labels[1]),
                 cex = 0.75, font = 3, col = "#c0392b")
  graphics::text(col_node_center, top_y + 0.03,
                 "Nodes", cex = 0.75, font = 3, col = "gray30")
  graphics::text((col_true_left + col_true_right) / 2, top_y + 0.03,
                 paste("Decide", decision_labels[2]),
                 cex = 0.75, font = 3, col = "#27ae60")

  # --- Compute uniform square grid step ---
  node_hh <- row_height * 0.35

  max_group_icons <- 1
  if (!is.null(level_counts)) {
    for (i in seq_len(n_nodes)) {
      lc <- level_counts[[i]]
      for (val in c(lc$hi, lc$fa, lc$mi, lc$cr)) {
        max_group_icons <- max(max_group_icons, ceiling(val / n_per_icon))
      }
    }
  }

  max_rows <- min(ceiling(sqrt(max_group_icons)), 5L)
  if (is.null(.grid_step)) {
    grid_step <- (2 * node_hh) / max(max_rows + 0.5, 1)
  } else {
    grid_step <- .grid_step
  }
  if (is.null(.icon_cex)) {
    icon_cex <- min(1.8, grid_step * 38)
  } else {
    icon_cex <- .icon_cex
  }

  # --- Draw each level ---
  for (i in seq_len(n_nodes)) {
    y_center <- top_y - (i - 0.5) * row_height
    # Count labels sit just below the icon area bottom edge
    count_label_y <- y_center - node_hh - grid_step * 0.6

    node_hw <- (col_node_right - col_node_left) / 2 * 0.85
    graphics::rect(
      col_node_center - node_hw, y_center - node_hh,
      col_node_center + node_hw, y_center + node_hh,
      col = "gray96", border = "gray50", lwd = 1.5
    )

    thresh_label <- thresholds[i]
    if (nchar(thresh_label) > 14) thresh_label <- paste0(substr(thresh_label, 1, 12), "..")
    label <- paste0(cues[i], " ", directions[i], " ", thresh_label)
    graphics::text(col_node_center, y_center, label, cex = 0.80, font = 2)

    exit_i <- exits[i]
    lc <- if (!is.null(level_counts)) level_counts[[i]] else NULL
    has_false_exit <- (exit_i == 0 || exit_i == 0.5)
    has_true_exit  <- (exit_i == 1 || exit_i == 0.5)

    # --- Decide FALSE (left column) ---
    if (has_false_exit && !is.null(lc)) {
      graphics::arrows(
        col_node_center - node_hw, y_center,
        col_false_right + 0.01, y_center,
        length = 0.05, col = "#c0392b", lwd = 1.2
      )

      n_cr_icons <- ceiling(lc$cr / n_per_icon)
      n_mi_icons <- ceiling(lc$mi / n_per_icon)

      pos <- draw_exit_icons_grouped(
        n_left = n_cr_icons, left_is_error = FALSE,
        n_right = n_mi_icons, right_is_error = TRUE,
        x_left = col_false_left, x_right = col_false_right,
        y_center = y_center, half_h = node_hh,
        grid_step = grid_step, icon_cex = icon_cex
      )

      # Counts on the count row, at inner edges, black, 2x size
      if (!is.na(pos$left_count_x)) {
        graphics::text(pos$left_count_x, count_label_y,
                       lc$cr, cex = 1.1, col = "black", font = 2)
      }
      if (!is.na(pos$right_count_x)) {
        graphics::text(pos$right_count_x, count_label_y,
                       lc$mi, cex = 1.1, col = "black", font = 2)
      }
    }

    # --- Decide TRUE (right column) ---
    if (has_true_exit && !is.null(lc)) {
      graphics::arrows(
        col_node_center + node_hw, y_center,
        col_true_left - 0.01, y_center,
        length = 0.05, col = "#27ae60", lwd = 1.2
      )

      n_fa_icons <- ceiling(lc$fa / n_per_icon)
      n_hi_icons <- ceiling(lc$hi / n_per_icon)

      pos <- draw_exit_icons_grouped(
        n_left = n_fa_icons, left_is_error = TRUE,
        n_right = n_hi_icons, right_is_error = FALSE,
        x_left = col_true_left, x_right = col_true_right,
        y_center = y_center, half_h = node_hh,
        grid_step = grid_step, icon_cex = icon_cex
      )

      # Counts on the count row, at inner edges, black, 2x size
      if (!is.na(pos$left_count_x)) {
        graphics::text(pos$left_count_x, count_label_y,
                       lc$fa, cex = 1.1, col = "black", font = 2)
      }
      if (!is.na(pos$right_count_x)) {
        graphics::text(pos$right_count_x, count_label_y,
                       lc$hi, cex = 1.1, col = "black", font = 2)
      }
    }

    # --- Connector to next node ---
    if (i < n_nodes) {
      next_y <- top_y - (i + 0.5) * row_height
      graphics::segments(
        col_node_center, y_center - node_hh,
        col_node_center, next_y + node_hh,
        col = "gray50", lwd = 1.2
      )
    }
  }

  # Return grid params so header can reuse them
  invisible(list(grid_step = grid_step, icon_cex = icon_cex,
                 n_per_icon = n_per_icon))
}


#' Compute marginal classification counts per tree level
#' @keywords internal
compute_level_counts <- function(dec_df, n_nodes) {
  if (is.null(dec_df)) return(NULL)
  result <- vector("list", n_nodes)
  for (i in seq_len(n_nodes)) {
    at_level <- dec_df$levelout == i & !is.na(dec_df$levelout)
    crit <- dec_df$criterion[at_level]
    decs <- dec_df$decision[at_level]
    result[[i]] <- list(
      hi = sum(decs & crit, na.rm = TRUE),
      fa = sum(decs & !crit, na.rm = TRUE),
      mi = sum(!decs & crit, na.rm = TRUE),
      cr = sum(!decs & !crit, na.rm = TRUE)
    )
  }
  result
}


#' Pre-compute tree grid parameters without drawing
#'
#' Mirrors the grid_step / icon_cex computation inside plot_tree()
#' so that plot_all() can pass the same values to plot_header().
#'
#' @param x An fft object.
#' @param tree Tree index.
#' @param decisions Decisions list.
#' @param n_per_icon Cases per icon.
#' @return List with grid_step, icon_cex.
#' @keywords internal
compute_tree_grid_params <- function(x, tree, decisions, n_per_icon) {
  defs <- x$trees$definitions[tree, ]
  n_nodes <- length(defs$cue[[1]])

  dec_df <- NULL
  if (!is.null(decisions) && tree <= length(decisions)) {
    dec_df <- decisions[[tree]]
  }
  level_counts <- compute_level_counts(dec_df, n_nodes)

  # Must match the geometry in plot_tree()
  top_y <- 0.97
  bottom_y <- 0.01
  usable_y <- top_y - bottom_y
  n_rows_total <- n_nodes + 0.4
  row_height <- usable_y / max(n_rows_total, 1)
  node_hh <- row_height * 0.35

  max_group_icons <- 1
  if (!is.null(level_counts)) {
    for (i in seq_len(n_nodes)) {
      lc <- level_counts[[i]]
      for (val in c(lc$hi, lc$fa, lc$mi, lc$cr)) {
        max_group_icons <- max(max_group_icons, ceiling(val / n_per_icon))
      }
    }
  }

  max_rows <- min(ceiling(sqrt(max_group_icons)), 5L)
  grid_step <- (2 * node_hh) / max(max_rows + 0.5, 1)
  icon_cex <- min(1.8, grid_step * 38)

  list(grid_step = grid_step, icon_cex = icon_cex, max_rows = max_rows)
}


#' Draw exit icons in two horizontally-separated truth groups on a square grid
#'
#' Left sub-group = Truth FALSE (circles, pch=21).
#' Right sub-group = Truth TRUE (triangles, pch=24).
#' Bottom-justified. Returns positions for count labels.
#'
#' @param n_left,n_right Icon counts for each group.
#' @param left_is_error,right_is_error Whether each group is an error.
#' @param x_left,x_right Horizontal bounds.
#' @param y_center,half_h Vertical centre and half-height.
#' @param grid_step Square grid spacing.
#' @param icon_cex Icon size.
#'
#' @return List with left_count_x, right_count_x, count_y for label placement.
#' @keywords internal
draw_exit_icons_grouped <- function(n_left, left_is_error,
                                    n_right, right_is_error,
                                    x_left, x_right,
                                    y_center, half_h,
                                    grid_step, icon_cex) {

  col_correct <- grDevices::adjustcolor("#27ae60", 0.5)
  col_error   <- grDevices::adjustcolor("#c0392b", 0.5)

  max_rows <- max(floor(2 * half_h / grid_step), 1L)

  n_left_cols  <- if (n_left > 0)  ceiling(n_left / max_rows) else 0L
  n_right_cols <- if (n_right > 0) ceiling(n_right / max_rows) else 0L

  total_cols <- n_left_cols + n_right_cols
  if (total_cols == 0L) {
    return(list(left_count_x = NA, right_count_x = NA, count_y = y_center))
  }

  gap_cols <- if (n_left_cols > 0 && n_right_cols > 0) 1L else 0L

  total_width <- (total_cols + gap_cols) * grid_step
  avail_width <- x_right - x_left
  x_start <- x_left + (avail_width - total_width) / 2 + grid_step / 2

  y_bottom <- y_center - half_h + grid_step / 2

  # Draw left group (Truth=False -> circles)
  if (n_left > 0) {
    bg_col <- if (left_is_error) col_error else col_correct
    draw_square_grid(
      n = n_left, max_rows = max_rows,
      x_start = x_start, y_bottom = y_bottom,
      grid_step = grid_step, icon_cex = icon_cex,
      pch = 21, bg = bg_col, col = "black"
    )
  }

  # Draw right group (Truth=True -> triangles)
  if (n_right > 0) {
    bg_col <- if (right_is_error) col_error else col_correct
    right_x_start <- x_start + (n_left_cols + gap_cols) * grid_step
    draw_square_grid(
      n = n_right, max_rows = max_rows,
      x_start = right_x_start, y_bottom = y_bottom,
      grid_step = grid_step, icon_cex = icon_cex,
      pch = 24, bg = bg_col, col = "black"
    )
  }

  # Separator
  if (n_left_cols > 0 && n_right_cols > 0) {
    sep_x <- x_start + n_left_cols * grid_step + (gap_cols * grid_step) / 2 - grid_step / 2
    graphics::segments(sep_x, y_center - half_h * 0.8,
                       sep_x, y_center + half_h * 0.8,
                       col = "gray75", lty = 3, lwd = 0.5)
  }

  # Return positions for count labels:
  # left_count_x = rightmost column of left group (inner edge)
  # right_count_x = leftmost column of right group (inner edge)
  list(
    left_count_x  = if (n_left > 0)  x_start + (n_left_cols - 1) * grid_step else NA,
    right_count_x = if (n_right > 0) x_start + (n_left_cols + gap_cols) * grid_step else NA,
    count_y = NA  # caller uses count_label_y instead
  )
}


#' Draw icons on a square grid, bottom-justified, filling column-by-column
#'
#' @param n Number of icons.
#' @param max_rows Max rows available.
#' @param x_start X of first column centre.
#' @param y_bottom Y of bottom row centre.
#' @param grid_step Square spacing.
#' @param icon_cex,pch,bg,col Icon visuals.
#'
#' @keywords internal
draw_square_grid <- function(n, max_rows, x_start, y_bottom,
                             grid_step, icon_cex, pch, bg, col) {
  if (n == 0L) return(invisible(NULL))

  for (k in seq_len(n)) {
    col_idx <- ((k - 1) %/% max_rows)
    row_idx <- ((k - 1) %% max_rows)

    ix <- x_start  + col_idx * grid_step
    iy <- y_bottom + row_idx * grid_step

    graphics::points(ix, iy, pch = pch, bg = bg, col = col,
                     cex = icon_cex, lwd = 1)
  }
}
