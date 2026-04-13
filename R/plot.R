# plot.R
# Main plot dispatcher for fft objects.
# -----------------------------------------------------------------

#' Plot an fft object
#'
#' Visualizes a fast-and-frugal tree and its classification performance.
#'
#' @param x An object of class `"fft"`.
#' @param data Character (`"train"` or `"test"`) or a data frame.
#'   Default: `"train"`.
#' @param what Character. What to plot:
#'   - `"all"`: header + tree + icons + confusion + accuracy levels + ROC (default).
#'   - `"tree"`: tree diagram only.
#'   - `"roc"`: ROC space only.
#'   - `"cues"`: cue accuracies in ROC space.
#' @param tree Integer. Which tree to plot. Default: best training tree.
#' @param main Character. Main plot title. Default: auto-generated.
#' @param decision_labels Character vector of length 2.
#'   Labels for negative/positive decisions. Default: c("False", "True").
#' @param n_per_icon Integer. Number of cases per icon in the icon array.
#'   If NULL (default), automatically determined so that at most ~50 icons
#'   appear per side.
#' @param ... Additional graphical parameters.
#'
#' @return Invisible `x`.
#'
#' @examples
#' result <- fft(diagnosis ~ ., data = heart_train, data_test = heart_test)
#' plot(result)
#' plot(result, what = "roc")
#' plot(result, data = "test")
#'
#' @export
plot.fft <- function(x, data = "train", what = "all", tree = NULL,
                     main = NULL, decision_labels = c("False", "True"),
                     n_per_icon = NULL, ...) {

  stopifnot(inherits(x, "fft"))
  what <- match.arg(what, c("all", "tree", "roc", "cues"))

  # Handle data argument
  if (is.character(data)) {
    data_type <- match.arg(data, c("train", "test"))
    plot_data <- x$data[[data_type]]
    stats <- x$stats[[data_type]]
    decisions <- x$decisions[[data_type]]
  } else if (is.data.frame(data)) {
    data_type <- "test"
    result <- apply_trees(x$trees$definitions, data, x$criterion, x$params)
    stats <- result$stats
    decisions <- result$decisions
    plot_data <- data
  } else {
    stop("'data' must be 'train', 'test', or a data frame.", call. = FALSE)
  }

  if (is.null(tree)) {
    tree <- if (data_type == "test" && !is.null(x$trees$best_test)) {
      x$trees$best_test
    } else {
      x$trees$best_train
    }
  }

  if (is.null(main)) {
    main <- paste0("FFT ", tree)
  }

  # Dispatch
  if (what == "cues") {
    plot_cues(x$cue_stats, main = main, ...)
  } else if (what == "roc") {
    plot_roc(stats, tree = tree, main = main, ...)
  } else if (what == "tree") {
    plot_tree(x, tree = tree, data_type = data_type, main = main, ...)
  } else {
    # "all" — full multi-panel layout
    plot_all(x, tree = tree, data_type = data_type, stats = stats,
             decisions = decisions, plot_data = plot_data,
             main = main, decision_labels = decision_labels,
             n_per_icon = n_per_icon, ...)
  }

  invisible(x)
}


#' Plot all panels: header + tree + bottom row
#' @keywords internal
plot_all <- function(x, tree, data_type, stats, decisions, plot_data,
                     main, decision_labels, n_per_icon, ...) {

  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par))

  # Layout: 3 rows — header (small), tree+icons (large), bottom stats (medium)
  # Bottom row has 3 sub-panels: confusion, accuracy levels, ROC
  graphics::layout(
    matrix(c(1, 1, 1,
             2, 2, 2,
             3, 4, 5), nrow = 3, byrow = TRUE),
    heights = c(0.3, 3, 1.8)
  )

  # Get stats for this tree
  s <- if (!is.null(stats) && tree <= nrow(stats)) stats[tree, ] else NULL
  criterion_v <- plot_data[[x$criterion]]

  # Compute n_per_icon
  if (is.null(n_per_icon)) {
    max_side <- max(sum(criterion_v, na.rm = TRUE), sum(!criterion_v, na.rm = TRUE))
    candidates <- c(1, 2, 5, 10, 20, 50, 100, 500, 1000, 10000)
    n_per_icon <- candidates[1]
    for (cand in candidates) {
      if (ceiling(max_side / cand) <= 50) {
        n_per_icon <- cand
        break
      }
    }
  }

  # Pre-compute grid params from the tree panel's logic so the header
  # can use the exact same icon size and spacing.
  tree_grid <- compute_tree_grid_params(x, tree, decisions, n_per_icon)

  # Panel 1: Header — uses tree's grid_step, icon_cex, and max_rows
  plot_header(criterion_v = criterion_v, data_type = data_type,
              main = main, decision_labels = decision_labels,
              n_per_icon = n_per_icon,
              grid_step = tree_grid$grid_step,
              icon_cex = tree_grid$icon_cex,
              max_rows = tree_grid$max_rows)

  # Panel 2: Tree diagram — uses same pre-computed params
  plot_tree(x, tree = tree, data_type = data_type, main = "",
            decisions = decisions, n_per_icon = n_per_icon,
            decision_labels = decision_labels,
            .grid_step = tree_grid$grid_step,
            .icon_cex = tree_grid$icon_cex)

  # Panel 3: Confusion matrix
  if (!is.null(s)) {
    plot_confusion(hi = s$hi, fa = s$fa, mi = s$mi, cr = s$cr,
                   decision_labels = decision_labels)
  } else {
    graphics::plot.new()
  }

  # Panel 4: Accuracy levels
  if (!is.null(s)) {
    plot_levels(s, sens_w = x$params$sens_w, criterion_v = criterion_v)
  } else {
    graphics::plot.new()
  }

  # Panel 5: ROC
  plot_roc(stats, tree = tree, main = "")
}
