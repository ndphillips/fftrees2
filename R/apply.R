# apply.R
# Apply FFT definitions to data, computing decisions and accuracy stats.
# Replaces fftrees_apply() from the original FFTrees (709 lines → ~150).
# -----------------------------------------------------------------------

#' Apply FFTs to data and compute accuracy statistics
#'
#' For each tree in `definitions`, walks through the tree levels,
#' classifying cases at each node, and computes aggregate statistics.
#'
#' @param definitions Data frame of tree definitions (from [grow_fan()]).
#' @param data Data frame to apply trees to.
#' @param criterion Character. Name of the criterion variable.
#' @param params List of algorithm parameters.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{stats}{Data frame with one row per tree, containing accuracy stats.}
#'     \item{decisions}{List of per-tree decision data frames.}
#'     \item{level_stats}{List of per-tree level statistics data frames.}
#'   }
#'
#' @keywords internal
apply_trees <- function(definitions, data, criterion, params) {

  criterion_v <- data[[criterion]]
  n_cases <- length(criterion_v)
  n_trees <- nrow(definitions)

  tree_stats_list <- vector("list", n_trees)
  decisions_list <- vector("list", n_trees)
  level_stats_list <- vector("list", n_trees)

  for (tree_i in seq_len(n_trees)) {
    # Extract tree definition (already in list-column form)
    cues <- definitions$cue[[tree_i]]
    classes <- definitions$class[[tree_i]]
    directions <- definitions$direction[[tree_i]]
    thresholds <- definitions$threshold[[tree_i]]
    exits <- definitions$exit[[tree_i]]
    n_nodes <- length(cues)

    # Per-case tracking
    decision <- rep(NA, n_cases)
    levelout <- rep(NA_integer_, n_cases)
    cost_cue <- rep(0, n_cases)

    # Per-level stats
    level_stats_i <- vector("list", n_nodes)

    # Walk the tree
    for (level in seq_len(n_nodes)) {
      cue_values <- data[[cues[level]]]
      cue_decisions <- apply_rule(cue_values, directions[level], thresholds[level])
      exit_i <- exits[level]

      remaining <- is.na(decision)

      # Accumulate cue cost
      cue_cost_i <- if (!is.null(params$cost_cues) &&
                        cues[level] %in% names(params$cost_cues)) {
        params$cost_cues[[cues[level]]]
      } else {
        0
      }
      cost_cue[remaining] <- cost_cue[remaining] + cue_cost_i

      # Classify based on exit type
      if (exit_i == 1 || exit_i == 0.5) {
        classify <- remaining & !is.na(cue_decisions) & cue_decisions
        decision[classify] <- TRUE
        levelout[classify] <- level
      }
      if (exit_i == 0 || exit_i == 0.5) {
        classify <- remaining & !is.na(cue_decisions) & !cue_decisions
        decision[classify] <- FALSE
        levelout[classify] <- level
      }

      # Handle NAs at final node: use majority prediction
      if (exit_i == 0.5) {
        still_na <- is.na(decision)
        if (any(still_na)) {
          base_rate <- mean(criterion_v, na.rm = TRUE)
          decision[still_na] <- base_rate > 0.5
          levelout[still_na] <- level
        }
      }

      # Compute cumulative level stats (all classified cases so far)
      classified <- !is.na(decision)
      level_stats_i[[level]] <- data.frame(
        tree = tree_i, level = level,
        cue = cues[level], class = classes[level],
        threshold = thresholds[level], direction = directions[level],
        exit = exit_i,
        stringsAsFactors = FALSE
      )

      if (sum(classified) > 0L) {
        lstats <- compute_stats_from_predictions(
          prediction = decision[classified],
          criterion = criterion_v[classified],
          sens_w = params$sens_w,
          cost_outcomes = params$cost_outcomes,
          cost_v = cost_cue[classified],
          my_goal = params$my_goal,
          my_goal_fun = params$my_goal_fun
        )
        level_stats_i[[level]] <- cbind(level_stats_i[[level]], lstats)
      }
    }

    # Compute per-case outcome costs
    cost_dec <- rep(NA_real_, n_cases)
    cost_dec[decision == TRUE & criterion_v == TRUE]   <- params$cost_outcomes$hi
    cost_dec[decision == TRUE & criterion_v == FALSE]  <- params$cost_outcomes$fa
    cost_dec[decision == FALSE & criterion_v == TRUE]  <- params$cost_outcomes$mi
    cost_dec[decision == FALSE & criterion_v == FALSE] <- params$cost_outcomes$cr

    decisions_list[[tree_i]] <- data.frame(
      criterion = criterion_v,
      decision = decision,
      levelout = levelout,
      cost_cue = cost_cue,
      cost_dec = cost_dec,
      cost = cost_cue + cost_dec,
      stringsAsFactors = FALSE
    )

    # Tree-level stats = last level's cumulative stats
    level_stats_df <- do.call(rbind, level_stats_i)
    level_stats_list[[tree_i]] <- level_stats_df
    tree_stats_list[[tree_i]] <- level_stats_df[nrow(level_stats_df), ]

    # Add frugality metrics
    max_lookups <- n_cases * length(setdiff(names(data), criterion))
    n_lookups <- sum(levelout, na.rm = TRUE)
    tree_stats_list[[tree_i]]$pci <- 1 - (n_lookups / max_lookups)
    tree_stats_list[[tree_i]]$mcu <- mean(levelout, na.rm = TRUE)
  }

  tree_stats <- do.call(rbind, tree_stats_list)
  rownames(tree_stats) <- NULL

  list(
    stats = tree_stats,
    decisions = decisions_list,
    level_stats = level_stats_list
  )
}
