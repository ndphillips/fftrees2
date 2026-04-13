# stats.R
# Unified statistics computation for 2x2 classification outcomes.
# Replaces both add_stats() and classtable() from the original FFTrees.
# -----------------------------------------------------------------------

#' Compute classification statistics from frequency counts
#'
#' Computes sensitivity, specificity, accuracy, balanced accuracy,
#' weighted accuracy, d-prime, PPV, NPV, and optional cost and
#' user-defined goal metrics from the four cells of a 2x2 confusion matrix.
#'
#' Fully vectorized: all arguments can be vectors of equal length,
#' returning a data frame with one row per element.
#'
#' @param hi Integer vector. Number of hits (true positives).
#' @param fa Integer vector. Number of false alarms (false positives).
#' @param mi Integer vector. Number of misses (false negatives).
#' @param cr Integer vector. Number of correct rejections (true negatives).
#' @param sens_w Numeric (0-1). Weight for sensitivity in wacc.
#'   Default: 0.50 (i.e., wacc == bacc).
#' @param cost_outcomes Named list with elements `hi`, `fa`, `mi`, `cr`
#'   giving the cost of each outcome type, or NULL for no cost computation.
#' @param cost_each Numeric vector. Additional per-decision cost
#'   (e.g., cumulative cue cost). Default: 0.
#' @param my_goal Character string naming a user-defined goal, or NULL.
#' @param my_goal_fun Function of (hi, fa, mi, cr) for the user-defined goal,
#'   or NULL.
#' @param correction Numeric. Correction added to counts for d-prime.
#'   Default: 0.25.
#'
#' @return A data frame with columns: n, hi, fa, mi, cr, sens, spec, far,
#'   ppv, npv, dprime, acc, bacc, wacc, [my_goal], cost_dec, cost.
#'
#' @keywords internal
compute_stats <- function(hi, fa, mi, cr,
                          sens_w = 0.50,
                          cost_outcomes = NULL,
                          cost_each = 0,
                          my_goal = NULL,
                          my_goal_fun = NULL,
                          correction = 0.25) {

  n <- hi + fa + mi + cr


  sens <- hi / (hi + mi)
  spec <- cr / (cr + fa)
  far  <- 1 - spec
  ppv  <- hi / (hi + fa)
  npv  <- cr / (cr + mi)

  acc  <- (hi + cr) / n
  bacc <- (sens + spec) / 2
  wacc <- sens * sens_w + spec * (1 - sens_w)


  # d-prime (with correction to avoid Inf)
  hi_c <- hi + correction
  fa_c <- fa + correction
  mi_c <- mi + correction
  cr_c <- cr + correction
  dprime <- stats::qnorm(hi_c / (hi_c + mi_c)) - stats::qnorm(fa_c / (fa_c + cr_c))

  # Build result

  result <- data.frame(
    n = n, hi = hi, fa = fa, mi = mi, cr = cr,
    sens = sens, spec = spec, far = far,
    ppv = ppv, npv = npv,
    dprime = dprime,
    acc = acc, bacc = bacc, wacc = wacc,
    stringsAsFactors = FALSE
  )

  # User-defined goal
  if (!is.null(my_goal) && !is.null(my_goal_fun)) {
    result[[my_goal]] <- mapply(my_goal_fun, hi = hi, fa = fa, mi = mi, cr = cr)
  }

  # Cost
  if (!is.null(cost_outcomes)) {
    cost_dec <- -1 * (hi * cost_outcomes$hi + fa * cost_outcomes$fa +
                      mi * cost_outcomes$mi + cr * cost_outcomes$cr) / n
    result$cost_dec <- cost_dec
    result$cost <- cost_dec - cost_each
  } else {
    result$cost_dec <- NA_real_
    result$cost <- NA_real_
  }

  result
}


#' Compute classification statistics from prediction and criterion vectors
#'
#' A convenience wrapper around [compute_stats()] that first computes
#' the 2x2 confusion matrix counts from two logical vectors.
#'
#' @param prediction Logical vector of predicted values.
#' @param criterion Logical vector of true criterion values.
#' @param sens_w Numeric (0-1). Sensitivity weight for wacc.
#' @param cost_outcomes Named list of outcome costs, or NULL.
#' @param cost_v Numeric vector of per-case cue costs, or NULL.
#' @param my_goal Character name of user-defined goal, or NULL.
#' @param my_goal_fun Function for user-defined goal, or NULL.
#'
#' @return A one-row data frame of classification statistics.
#' @keywords internal
compute_stats_from_predictions <- function(prediction, criterion,
                                           sens_w = 0.50,
                                           cost_outcomes = NULL,
                                           cost_v = NULL,
                                           my_goal = NULL,
                                           my_goal_fun = NULL) {
  # Remove mutual NAs
  valid <- !is.na(prediction) & !is.na(criterion)
  prediction <- prediction[valid]
  criterion <- criterion[valid]
  if (!is.null(cost_v)) cost_v <- cost_v[valid]

  hi <- sum(prediction & criterion)
  fa <- sum(prediction & !criterion)
  mi <- sum(!prediction & criterion)
  cr <- sum(!prediction & !criterion)

  cost_each <- if (!is.null(cost_v)) mean(cost_v) else 0

  compute_stats(
    hi = hi, fa = fa, mi = mi, cr = cr,
    sens_w = sens_w,
    cost_outcomes = cost_outcomes,
    cost_each = cost_each,
    my_goal = my_goal,
    my_goal_fun = my_goal_fun
  )
}
