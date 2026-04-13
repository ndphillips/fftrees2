# print.R
# Print and summary methods for fft objects.
# Replaces printFFTrees_function.R and summaryFFTrees_function.R.
# ----------------------------------------------------------------

#' Print an fft object
#'
#' @param x An object of class `"fft"`.
#' @param tree Integer. Which tree to display. Default: best training tree.
#' @param data Character. `"train"` or `"test"`. Default: `"train"`.
#' @param ... Ignored.
#'
#' @return Invisible `x`.
#'
#' @export
print.fft <- function(x, tree = NULL, data = "train", ...) {

  stopifnot(inherits(x, "fft"))
  data <- match.arg(data, c("train", "test"))

  if (is.null(tree)) {
    tree <- if (data == "test" && !is.null(x$trees$best_test)) {
      x$trees$best_test
    } else {
      x$trees$best_train
    }
  }

  cat("\n")
  cli::cli_rule("fft object")
  cat("\n")

  # Formula
  cli::cli_text("Formula: {deparse(x$formula)}")
  cli::cli_text("Algorithm: {x$params$algorithm}")

  # Data info
  n_train <- nrow(x$data$train)
  n_test <- if (!is.null(x$data$test)) nrow(x$data$test) else 0
  n_cues <- length(x$cues)
  cli::cli_text("Training: {n_train} cases, {n_cues} cues")
  if (n_test > 0) {
    cli::cli_text("Testing:  {n_test} cases")
  }

  cat("\n")
  cli::cli_text("Trees: {x$trees$n} (showing tree {tree} on {data} data)")
  cat("\n")

  # Verbal description
  if (tree <= length(x$words)) {
    cli::cli_text("{.emph {x$words[tree]}}")
    cat("\n")
  }

  # Stats
  stats <- if (data == "train") x$stats$train else x$stats$test
  if (!is.null(stats) && tree <= nrow(stats)) {
    s <- stats[tree, ]
    cli::cli_text("Performance ({data}):")

    # Confusion matrix
    cat(sprintf("  n = %d: hi = %d, fa = %d, mi = %d, cr = %d\n",
                s$n, s$hi, s$fa, s$mi, s$cr))
    cat(sprintf("  acc  = %.3f  bacc = %.3f  wacc = %.3f\n",
                s$acc, s$bacc, s$wacc))
    cat(sprintf("  sens = %.3f  spec = %.3f  dprime = %.2f\n",
                s$sens, s$spec, s$dprime))
    if (!is.na(s$mcu)) {
      cat(sprintf("  mcu  = %.2f  pci  = %.3f\n", s$mcu, s$pci))
    }
  }

  cat("\n")
  invisible(x)
}


#' Summarize an fft object
#'
#' @param object An object of class `"fft"`.
#' @param ... Ignored.
#'
#' @return A list with summary information (invisibly).
#'
#' @export
summary.fft <- function(object, ...) {

  cat("\n")
  cli::cli_rule("fft summary")
  cat("\n")

  cli::cli_text("Formula:   {deparse(object$formula)}")
  cli::cli_text("Algorithm: {object$params$algorithm}")
  cli::cli_text("Goal:      {object$params$goal}")
  cli::cli_text("Trees:     {object$trees$n}")
  cat("\n")

  # Training stats for all trees
  if (!is.null(object$stats$train)) {
    cli::cli_text("Training performance (all trees):")
    cols <- c("tree", "n", "acc", "bacc", "sens", "spec", "mcu")
    cols <- intersect(cols, names(object$stats$train))
    print(object$stats$train[, cols], row.names = FALSE)
  }

  cat("\n")

  # Test stats
  if (!is.null(object$stats$test)) {
    cli::cli_text("Test performance (all trees):")
    cols <- c("tree", "n", "acc", "bacc", "sens", "spec", "mcu")
    cols <- intersect(cols, names(object$stats$test))
    print(object$stats$test[, cols], row.names = FALSE)
    cat("\n")
  }

  invisible(object)
}
