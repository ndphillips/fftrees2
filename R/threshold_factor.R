# threshold_factor.R
# Vectorized grid search for optimal factor/character cue thresholds.
# Replaces fftrees_threshold_factor_grid() from the original FFTrees.
# -------------------------------------------------------------------

#' Find the optimal threshold for a factor/character cue
#'
#' Tests individual factor levels, ranks them by the goal statistic,
#' then builds cumulative threshold sets (adding levels one at a time
#' in ranked order). Returns the threshold set that maximizes the goal.
#'
#' @param cue_v Character vector of cue values.
#' @param criterion_v Logical vector of criterion values.
#' @param levels Character vector of unique cue levels to consider.
#'   If NULL, determined from unique values.
#' @param direction Character. Direction to use: "=" or "!=".
#'   Default: "=".
#' @param goal Character. The statistic to maximize. Default: "bacc".
#' @param sens_w Numeric. Sensitivity weight for wacc. Default: 0.50.
#' @param cost_outcomes Named list of outcome costs, or NULL.
#' @param cost_each Numeric. Per-cue cost. Default: 0.
#' @param my_goal Character name of user-defined goal, or NULL.
#' @param my_goal_fun Function for user-defined goal, or NULL.
#'
#' @return A data frame with one row per cumulative threshold set,
#'   sorted by goal statistic (descending).
#'
#' @keywords internal
find_threshold_factor <- function(cue_v,
                                  criterion_v,
                                  levels = NULL,
                                  direction = "=",
                                  goal = "bacc",
                                  sens_w = 0.50,
                                  cost_outcomes = NULL,
                                  cost_each = 0,
                                  my_goal = NULL,
                                  my_goal_fun = NULL) {

  # Remove NAs (pairwise)
  valid <- !is.na(cue_v) & !is.na(criterion_v)
  cue_v <- cue_v[valid]
  criterion_v <- criterion_v[valid]

  n_cases <- length(cue_v)
  if (n_cases == 0L) {
    return(empty_threshold_result(my_goal))
  }

  if (is.null(levels)) {
    levels <- sort(unique(cue_v))
  }

  n_levels <- length(levels)
  if (n_levels == 0L) {
    return(empty_threshold_result(my_goal))
  }

  # Step 1: Compute stats for each individual level
  # Vectorized: build a cases x levels logical matrix
  crit <- as.integer(criterion_v)
  crit_not <- 1L - crit

  hi_v <- integer(n_levels)
  fa_v <- integer(n_levels)
  mi_v <- integer(n_levels)
  cr_v <- integer(n_levels)

  for (i in seq_len(n_levels)) {
    dec <- cue_v == levels[i]
    hi_v[i] <- sum(dec & criterion_v)
    fa_v[i] <- sum(dec & !criterion_v)
    mi_v[i] <- sum(!dec & criterion_v)
    cr_v[i] <- sum(!dec & !criterion_v)
  }

  single_stats <- compute_stats(
    hi = hi_v, fa = fa_v, mi = mi_v, cr = cr_v,
    sens_w = sens_w, cost_outcomes = cost_outcomes, cost_each = cost_each,
    my_goal = my_goal, my_goal_fun = my_goal_fun
  )
  single_stats$threshold <- levels

  # Step 2: Rank levels by goal and build cumulative threshold sets
  rank_order <- order(single_stats[[goal]], decreasing = TRUE)
  ranked_levels <- levels[rank_order]

  # Cumulative stats
  hi_cum <- integer(n_levels)
  fa_cum <- integer(n_levels)
  mi_cum <- integer(n_levels)
  cr_cum <- integer(n_levels)
  threshold_cum <- character(n_levels)

  for (i in seq_len(n_levels)) {
    included <- ranked_levels[1:i]
    dec <- cue_v %in% included

    hi_cum[i] <- sum(dec & criterion_v)
    fa_cum[i] <- sum(dec & !criterion_v)
    mi_cum[i] <- sum(!dec & criterion_v)
    cr_cum[i] <- sum(!dec & !criterion_v)
    threshold_cum[i] <- paste(included, collapse = ",")
  }

  cum_stats <- compute_stats(
    hi = hi_cum, fa = fa_cum, mi = mi_cum, cr = cr_cum,
    sens_w = sens_w, cost_outcomes = cost_outcomes, cost_each = cost_each,
    my_goal = my_goal, my_goal_fun = my_goal_fun
  )
  cum_stats$threshold <- threshold_cum
  cum_stats$direction <- direction

  # Sort by goal
  cum_stats <- cum_stats[order(cum_stats[[goal]], decreasing = TRUE), ]
  rownames(cum_stats) <- NULL

  # Reorder columns
  col_order <- c("threshold", "direction",
                 setdiff(names(cum_stats), c("threshold", "direction")))
  cum_stats[, col_order]
}
