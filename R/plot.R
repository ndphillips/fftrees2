# plot.R
# Main plot dispatcher for fft objects.
# Replaces plotFFTrees_function.R (2,174 lines → modular system).
# -----------------------------------------------------------------

#' Plot an fft object
#'
#' Visualizes a fast-and-frugal tree and its classification performance.
#'
#' @param x An object of class `"fft"`.
#' @param data Character (`"train"` or `"test"`) or a data frame.
#'   Default: `"train"`.
#' @param what Character. What to plot:
#'   - `"all"`: tree diagram + confusion matrix + ROC (default).
#'   - `"tree"`: tree diagram only.
#'   - `"roc"`: ROC space only.
#'   - `"cues"`: cue accuracies in ROC space.
#' @param tree Integer. Which tree to plot. Default: best training tree.
#' @param main Character. Main plot title. Default: auto-generated.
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
                     main = NULL, ...) {

  stopifnot(inherits(x, "fft"))
  what <- match.arg(what, c("all", "tree", "roc", "cues"))

  # Handle data argument
  if (is.character(data)) {
    data_type <- match.arg(data, c("train", "test"))
    plot_data <- x$data[[data_type]]
    stats <- x$stats[[data_type]]
  } else if (is.data.frame(data)) {
    data_type <- "test"
    # Apply tree to new data
    result <- apply_trees(x$trees$definitions, data, x$criterion, x$params)
    stats <- result$stats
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
    main <- paste0("FFT (", data_type, ", tree ", tree, ")")
  }

  # Dispatch
  if (what == "cues") {
    plot_cues(x$cue_stats, main = main, ...)
  } else if (what == "roc") {
    plot_roc(stats, tree = tree, main = main, ...)
  } else if (what == "tree") {
    plot_tree(x, tree = tree, data_type = data_type, main = main, ...)
  } else {
    # "all" — multi-panel layout
    plot_all(x, tree = tree, data_type = data_type, stats = stats,
             main = main, ...)
  }

  invisible(x)
}


#' Plot all panels (tree + confusion + ROC)
#' @keywords internal
plot_all <- function(x, tree, data_type, stats, main, ...) {

  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par))

  graphics::layout(matrix(c(1, 1, 2, 3), nrow = 2, byrow = TRUE),
                   heights = c(2, 1))

  # Panel 1: Tree diagram
  plot_tree(x, tree = tree, data_type = data_type, main = main, ...)

  # Panel 2: Confusion matrix
  if (!is.null(stats) && tree <= nrow(stats)) {
    s <- stats[tree, ]
    plot_confusion(hi = s$hi, fa = s$fa, mi = s$mi, cr = s$cr,
                   main = paste0("Confusion (", data_type, ")"), ...)
  }

  # Panel 3: ROC
  plot_roc(stats, tree = tree, main = "ROC", ...)
}
