# rank.R
# Rank trees by a goal statistic.
# Replaces fftrees_ranktrees() from the original FFTrees.
# --------------------------------------------------------

#' Rank trees by a goal statistic
#'
#' Reorders tree definitions, statistics, decisions, and level stats
#' so that tree 1 is the best according to the specified goal.
#' For accuracy goals, higher is better.
#' For cost, lower (more negative) is better.
#'
#' @param definitions Data frame of tree definitions.
#' @param stats Data frame of tree statistics (one row per tree).
#' @param goal Character. The goal statistic to rank by.
#' @param decisions List of per-tree decision data frames (optional).
#' @param level_stats List of per-tree level stats data frames (optional).
#'
#' @return A list with reordered `definitions`, `stats`, `decisions`,
#'   `level_stats`, plus `best_tree` (integer index of the best tree)
#'   and `rank_order` (original indices in new order).
#'
#' @keywords internal
rank_trees <- function(definitions, stats, goal,
                       decisions = NULL, level_stats = NULL) {

  if (nrow(stats) == 0L) {
    return(list(definitions = definitions, stats = stats,
                decisions = decisions, level_stats = level_stats,
                best_tree = NA_integer_, rank_order = integer(0)))
  }

  # Rank: higher is better for all goals (cost is already negated)
  rank_order <- order(stats[[goal]], decreasing = TRUE, na.last = TRUE)

  definitions <- definitions[rank_order, ]
  definitions$tree <- seq_len(nrow(definitions))
  rownames(definitions) <- NULL

  stats <- stats[rank_order, ]
  stats$tree <- seq_len(nrow(stats))
  rownames(stats) <- NULL

  # Reorder decisions and level_stats to match new tree order
  if (!is.null(decisions)) {
    decisions <- decisions[rank_order]
  }
  if (!is.null(level_stats)) {
    level_stats <- level_stats[rank_order]
  }

  list(
    definitions = definitions,
    stats = stats,
    decisions = decisions,
    level_stats = level_stats,
    best_tree = 1L,
    rank_order = rank_order
  )
}
