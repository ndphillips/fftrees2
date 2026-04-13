# rank.R
# Rank trees by a goal statistic.
# Replaces fftrees_ranktrees() from the original FFTrees.
# --------------------------------------------------------

#' Rank trees by a goal statistic
#'
#' Reorders tree definitions and statistics so that tree 1 is the best
#' according to the specified goal. For accuracy goals, higher is better.
#' For cost, lower (more negative) is better.
#'
#' @param definitions Data frame of tree definitions.
#' @param stats Data frame of tree statistics (one row per tree).
#' @param goal Character. The goal statistic to rank by.
#'
#' @return A list with reordered `definitions` and `stats`, plus
#'   `best_tree` (integer index of the best tree).
#'
#' @keywords internal
rank_trees <- function(definitions, stats, goal) {

  if (nrow(stats) == 0L) {
    return(list(definitions = definitions, stats = stats, best_tree = NA_integer_))
  }

  # Rank: higher is better for all goals (cost is already negated)
  rank_order <- order(stats[[goal]], decreasing = TRUE, na.last = TRUE)

  definitions <- definitions[rank_order, ]
  definitions$tree <- seq_len(nrow(definitions))
  rownames(definitions) <- NULL

  stats <- stats[rank_order, ]
  stats$tree <- seq_len(nrow(stats))
  rownames(stats) <- NULL

  list(
    definitions = definitions,
    stats = stats,
    best_tree = 1L
  )
}
