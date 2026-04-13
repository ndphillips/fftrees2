# cue_rank.R
# Rank cues by their individual predictive accuracy.
# Replaces fftrees_cuerank() from the original FFTrees.
# -----------------------------------------------------

#' Rank cues by their predictive accuracy
#'
#' For each cue (predictor) in the data, finds the optimal threshold
#' and direction, then ranks cues by the specified goal statistic.
#'
#' @param data A data frame containing predictors and criterion.
#' @param criterion Character. Name of the criterion variable.
#' @param goal Character. Statistic to maximize for threshold selection.
#' @param sens_w Numeric. Sensitivity weight for wacc.
#' @param cost_outcomes Named list of outcome costs, or NULL.
#' @param cost_cues Named list of per-cue costs, or NULL.
#' @param n_thresholds Integer. Max candidate thresholds for numeric cues.
#' @param my_goal Character name of user-defined goal, or NULL.
#' @param my_goal_fun Function for user-defined goal, or NULL.
#' @param quiet Logical. Suppress progress messages?
#'
#' @return A data frame with one row per cue, columns: cue, class,
#'   threshold, direction, + all stat columns, sorted by goal (desc).
#'
#' @keywords internal
rank_cues <- function(data,
                      criterion,
                      goal = "bacc",
                      sens_w = 0.50,
                      cost_outcomes = NULL,
                      cost_cues = NULL,
                      n_thresholds = 10L,
                      my_goal = NULL,
                      my_goal_fun = NULL,
                      quiet = TRUE) {

  criterion_v <- data[[criterion]]
  cue_names <- setdiff(names(data), criterion)
  n_cues <- length(cue_names)

  if (n_cues == 0L) {
    stop("No predictor cues found in data.", call. = FALSE)
  }

  if (!quiet) {
    cli::cli_alert("Ranking {n_cues} cue{?s} (optimizing '{goal}')...")
  }

  results_list <- vector("list", n_cues)

  for (i in seq_len(n_cues)) {
    cue_name <- cue_names[i]
    cue_v <- data[[cue_name]]
    cue_class <- if (is.numeric(cue_v)) "n" else "c"
    cue_cost <- if (!is.null(cost_cues) && cue_name %in% names(cost_cues)) {
      cost_cues[[cue_name]]
    } else {
      0
    }

    # Skip all-NA cues
    if (all(is.na(cue_v))) {
      results_list[[i]] <- data.frame(
        cue = cue_name, class = cue_class,
        threshold = NA_character_, direction = NA_character_,
        stringsAsFactors = FALSE
      )
      next
    }

    # Find best threshold
    if (cue_class == "n") {
      cue_stats <- find_threshold_numeric(
        cue_v = cue_v, criterion_v = criterion_v,
        goal = goal, sens_w = sens_w,
        cost_outcomes = cost_outcomes, cost_each = cue_cost,
        my_goal = my_goal, my_goal_fun = my_goal_fun,
        n_thresholds = n_thresholds
      )
    } else {
      cue_levels <- sort(unique(cue_v[!is.na(cue_v)]))
      cue_stats <- find_threshold_factor(
        cue_v = cue_v, criterion_v = criterion_v,
        levels = cue_levels, direction = "=",
        goal = goal, sens_w = sens_w,
        cost_outcomes = cost_outcomes, cost_each = cue_cost,
        my_goal = my_goal, my_goal_fun = my_goal_fun
      )
    }

    # Take best row
    best <- cue_stats[1, , drop = FALSE]
    best$cue <- cue_name
    best$class <- cue_class
    best$cost_cue <- cue_cost

    # Ensure threshold is character for consistency
    best$threshold <- as.character(best$threshold)

    results_list[[i]] <- best
  }

  result <- do.call(rbind, results_list)
  rownames(result) <- NULL

  # Sort by goal (descending)
  result <- result[order(result[[goal]], decreasing = TRUE, na.last = TRUE), ]

  # Reorder columns: cue info first
  info_cols <- c("cue", "class", "threshold", "direction")
  other_cols <- setdiff(names(result), info_cols)
  result[, c(info_cols, other_cols)]
}
