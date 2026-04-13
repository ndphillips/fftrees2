# threshold_numeric.R
# Vectorized grid search for optimal numeric cue thresholds.
# Replaces fftrees_threshold_numeric_grid() from the original FFTrees.
# The original used an R-level for loop over thresholds.
# This version uses outer() / matrix operations — no loops.
# -------------------------------------------------------------------

#' Find the optimal threshold for a numeric cue (vectorized)
#'
#' Performs a grid search over candidate thresholds for a numeric cue,
#' computing classification statistics for each threshold and direction
#' using fully vectorized matrix operations.
#'
#' @param cue_v Numeric vector of cue values.
#' @param criterion_v Logical vector of criterion values.
#' @param thresholds Numeric vector of candidate thresholds to test.
#'   If NULL, automatically determined from unique values.
#' @param directions Character vector of directions to consider.
#'   Default: c(">", "<=").
#' @param goal Character. The statistic to maximize.
#'   Default: "bacc".
#' @param sens_w Numeric. Sensitivity weight for wacc. Default: 0.50.
#' @param cost_outcomes Named list of outcome costs, or NULL.
#' @param cost_each Numeric. Per-cue cost. Default: 0.
#' @param my_goal Character name of user-defined goal, or NULL.
#' @param my_goal_fun Function for user-defined goal, or NULL.
#' @param n_thresholds Integer. Max number of thresholds to test.
#'   Default: 10.
#'
#' @return A data frame with one row per threshold-direction combination,
#'   sorted by the goal statistic (descending). Contains columns:
#'   threshold, direction, n, hi, fa, mi, cr, sens, spec, far, ppv, npv,
#'   dprime, acc, bacc, wacc, [my_goal], cost_dec, cost.
#'
#' @keywords internal
find_threshold_numeric <- function(cue_v,
                                   criterion_v,
                                   thresholds = NULL,
                                   directions = c(">", "<="),
                                   goal = "bacc",
                                   sens_w = 0.50,
                                   cost_outcomes = NULL,
                                   cost_each = 0,
                                   my_goal = NULL,
                                   my_goal_fun = NULL,
                                   n_thresholds = 10L) {

  # Remove NAs (pairwise)
  valid <- !is.na(cue_v) & !is.na(criterion_v)
  cue_v <- cue_v[valid]
  criterion_v <- criterion_v[valid]

  n_cases <- length(cue_v)
  if (n_cases == 0L) {
    return(empty_threshold_result(my_goal))
  }

  # Determine thresholds if not provided
  if (is.null(thresholds)) {
    thresholds <- sort(unique(cue_v))
    if (length(thresholds) > n_thresholds) {
      idx <- round(seq(1, length(thresholds), length.out = n_thresholds))
      thresholds <- thresholds[idx]
    }
  } else {
    thresholds <- sort(unique(thresholds[!is.na(thresholds)]))
  }

  n_thresh <- length(thresholds)
  if (n_thresh == 0L) {
    return(empty_threshold_result(my_goal))
  }

  # --- Vectorized confusion matrix computation ---
  # For direction ">":
  #   decision_matrix[i, j] = cue_v[i] > thresholds[j]
  #   hi = colSums(decision_matrix & criterion_v)
  #   etc.

  # Use outer() to build N x T logical matrix
  dec_gt <- outer(cue_v, thresholds, ">")  # N x T matrix

  # Criterion as column vector for broadcasting
  crit <- as.integer(criterion_v)      # 1 = TRUE, 0 = FALSE
  crit_not <- 1L - crit

  # For ">" direction
  dec_gt_int <- dec_gt + 0L  # convert logical to integer for colSums
  hi_gt <- colSums(dec_gt_int * crit)
  fa_gt <- colSums(dec_gt_int * crit_not)
  mi_gt <- colSums((1L - dec_gt_int) * crit)
  cr_gt <- colSums((1L - dec_gt_int) * crit_not)

  # For "<=" direction: just swap hi<->mi and fa<->cr
  hi_le <- mi_gt
  fa_le <- cr_gt
  mi_le <- hi_gt
  cr_le <- fa_gt

  # Build results for requested directions
  results_list <- list()

  if (">" %in% directions) {
    stats_gt <- compute_stats(
      hi = hi_gt, fa = fa_gt, mi = mi_gt, cr = cr_gt,
      sens_w = sens_w, cost_outcomes = cost_outcomes, cost_each = cost_each,
      my_goal = my_goal, my_goal_fun = my_goal_fun
    )
    stats_gt$threshold <- thresholds
    stats_gt$direction <- ">"
    results_list[["gt"]] <- stats_gt
  }

  if ("<=" %in% directions) {
    stats_le <- compute_stats(
      hi = hi_le, fa = fa_le, mi = mi_le, cr = cr_le,
      sens_w = sens_w, cost_outcomes = cost_outcomes, cost_each = cost_each,
      my_goal = my_goal, my_goal_fun = my_goal_fun
    )
    stats_le$threshold <- thresholds
    stats_le$direction <- "<="
    results_list[["le"]] <- stats_le
  }

  results <- do.call(rbind, results_list)
  rownames(results) <- NULL

  # Sort by goal (descending)
  results <- results[order(results[[goal]], decreasing = TRUE), ]

  # Reorder columns: threshold and direction first
  col_order <- c("threshold", "direction",
                 setdiff(names(results), c("threshold", "direction")))
  results[, col_order]
}


#' Create an empty threshold result data frame
#' @keywords internal
empty_threshold_result <- function(my_goal = NULL) {
  result <- data.frame(
    threshold = NA_real_, direction = NA_character_,
    n = NA_integer_, hi = NA_integer_, fa = NA_integer_,
    mi = NA_integer_, cr = NA_integer_,
    sens = NA_real_, spec = NA_real_, far = NA_real_,
    ppv = NA_real_, npv = NA_real_,
    dprime = NA_real_, acc = NA_real_, bacc = NA_real_, wacc = NA_real_,
    cost_dec = NA_real_, cost = NA_real_,
    stringsAsFactors = FALSE
  )
  if (!is.null(my_goal)) result[[my_goal]] <- NA_real_
  result
}
