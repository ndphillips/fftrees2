# grow.R
# Grow fast-and-frugal trees using the IFAN / DFAN algorithms.
# Replaces fftrees_grow_fan() from the original FFTrees (939 lines → ~250).
# --------------------------------------------------------------------------

#' Grow FFTs using the fan algorithm
#'
#' Enumerates all possible exit structures up to `max_levels`, then
#' for each structure, grows a tree level-by-level using ranked cues.
#' Duplicate trees are removed.
#'
#' @param data Training data frame.
#' @param criterion Character. Name of the criterion variable.
#' @param cue_stats Data frame of cue rankings from [rank_cues()].
#' @param params List of algorithm parameters.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{definitions}{Data frame of tree definitions (1 row per tree,
#'       with list columns for cue, class, direction, threshold, exit).}
#'     \item{n}{Number of unique trees created.}
#'   }
#'
#' @keywords internal
grow_fan <- function(data, criterion, cue_stats, params) {

  criterion_v <- data[[criterion]]
  n_cases <- length(criterion_v)

  # --- Enumerate all exit structures ---
  exit_structures <- enumerate_exits(params$max_levels)
  n_structures <- nrow(exit_structures)

  if (!params$quiet) {
    cli::cli_alert("Growing trees with '{params$algorithm}' algorithm (chasing '{params$goal_chase}')...")
  }

  tree_defs <- vector("list", n_structures)

  for (tree_i in seq_len(n_structures)) {
    exits <- as.numeric(exit_structures[tree_i, ])
    n_levels <- length(exits)

    tree_def <- grow_single_tree(
      data = data,
      criterion = criterion,
      criterion_v = criterion_v,
      cue_stats = cue_stats,
      exits = exits,
      params = params
    )

    if (!is.null(tree_def)) {
      tree_defs[[tree_i]] <- tree_def
    }
  }

  # Remove NULLs and duplicates
  tree_defs <- tree_defs[!vapply(tree_defs, is.null, logical(1))]

  if (length(tree_defs) == 0L) {
    stop("No trees could be grown from the data.", call. = FALSE)
  }

  # Build definitions data frame
  definitions <- data.frame(
    tree = seq_along(tree_defs),
    n_nodes = vapply(tree_defs, function(td) length(td$cue), integer(1)),
    stringsAsFactors = FALSE
  )
  definitions$cue <- lapply(tree_defs, `[[`, "cue")
  definitions$class <- lapply(tree_defs, `[[`, "class")
  definitions$direction <- lapply(tree_defs, `[[`, "direction")
  definitions$threshold <- lapply(tree_defs, `[[`, "threshold")
  definitions$exit <- lapply(tree_defs, `[[`, "exit")

  # Remove duplicates (same cues + thresholds + directions + exits)
  dup_key <- vapply(seq_len(nrow(definitions)), function(i) {
    paste(
      paste(definitions$cue[[i]], collapse = ";"),
      paste(definitions$threshold[[i]], collapse = ";"),
      paste(definitions$direction[[i]], collapse = ";"),
      paste(definitions$exit[[i]], collapse = ";"),
      sep = "|"
    )
  }, character(1))

  keep <- !duplicated(dup_key)
  definitions <- definitions[keep, ]
  definitions$tree <- seq_len(nrow(definitions))
  rownames(definitions) <- NULL

  if (!params$quiet) {
    cli::cli_alert_success("Grew {nrow(definitions)} unique FFT{?s}.")
  }

  list(
    definitions = definitions,
    n = nrow(definitions)
  )
}


#' Enumerate all possible exit structures
#'
#' For max_levels nodes, the first (max_levels - 1) nodes can exit
#' left (0) or right (1). The final node always exits both (0.5).
#'
#' @param max_levels Integer. Maximum tree depth.
#' @return A data frame where each row is an exit structure.
#' @keywords internal
enumerate_exits <- function(max_levels) {
  if (max_levels == 1L) {
    return(data.frame(exit.1 = 0.5))
  }

  # All combos of 0/1 for intermediate nodes
  combos <- expand.grid(
    rep(list(c(0, 1)), max_levels - 1L),
    stringsAsFactors = FALSE
  )
  # Final node always 0.5

  combos[[paste0("exit.", max_levels)]] <- 0.5
  names(combos)[seq_len(max_levels - 1L)] <- paste0("exit.", seq_len(max_levels - 1L))
  combos
}


#' Grow a single tree given an exit structure
#'
#' @param data Training data.
#' @param criterion Criterion name.
#' @param criterion_v Criterion vector.
#' @param cue_stats Cue ranking data frame.
#' @param exits Numeric vector of exit types per level.
#' @param params Algorithm parameters.
#' @return A list with vectors: cue, class, direction, threshold, exit.
#'   Or NULL if the tree cannot be grown.
#' @keywords internal
grow_single_tree <- function(data, criterion, criterion_v, cue_stats,
                             exits, params) {

  n_levels <- length(exits)
  n_cases <- length(criterion_v)

  # Output vectors
  out_cue <- character(n_levels)
  out_class <- character(n_levels)
  out_direction <- character(n_levels)
  out_threshold <- character(n_levels)
  out_exit <- exits

  decision_v <- rep(NA, n_cases)
  used_cues <- character(0)

  # Available cue stats (may be updated for dfan)
  available_cues <- cue_stats

  for (level in seq_len(n_levels)) {
    remaining <- is.na(decision_v)

    # --- Select best cue ---
    if (params$algorithm == "ifan") {
      # Remove already-used cues
      available_cues <- cue_stats[!cue_stats$cue %in% used_cues, ]
    } else if (params$algorithm == "dfan") {
      # Re-rank on remaining cases
      if (sum(remaining) < 2L || length(unique(criterion_v[remaining])) < 2L) {
        break
      }
      remaining_data <- data[remaining, ]

      if (!params$repeat_cues) {
        keep_cols <- c(criterion, setdiff(names(remaining_data), c(criterion, used_cues)))
        remaining_data <- remaining_data[, keep_cols, drop = FALSE]
      }

      available_cues <- rank_cues(
        data = remaining_data,
        criterion = criterion,
        goal = params$goal_chase,
        sens_w = params$sens_w,
        cost_outcomes = params$cost_outcomes,
        cost_cues = params$cost_cues,
        n_thresholds = params$n_thresholds,
        my_goal = params$my_goal,
        my_goal_fun = params$my_goal_fun,
        quiet = TRUE
      )
    }

    if (nrow(available_cues) == 0L) break

    # Pick top cue
    best <- available_cues[1, ]
    cue_name <- best$cue
    cue_class <- best$class
    cue_direction <- best$direction
    cue_threshold <- best$threshold

    out_cue[level] <- cue_name
    out_class[level] <- cue_class
    out_direction[level] <- cue_direction
    out_threshold[level] <- as.character(cue_threshold)
    used_cues <- c(used_cues, cue_name)

    # --- Apply cue rule to classify ---
    cue_decisions <- apply_rule(data[[cue_name]], cue_direction, cue_threshold)
    exit_i <- exits[level]

    if (exit_i == 1 || exit_i == 0.5) {
      classify <- remaining & (cue_decisions == TRUE) & !is.na(cue_decisions)
      decision_v[classify] <- TRUE
    }
    if (exit_i == 0 || exit_i == 0.5) {
      classify <- remaining & (cue_decisions == FALSE) & !is.na(cue_decisions)
      decision_v[classify] <- FALSE
    }

    # --- Check stopping conditions ---
    n_remaining <- sum(is.na(decision_v))

    # Perfect classification?
    if (n_remaining == 0L) break

    # Stopping rules
    if (params$stopping_rule == "exemplars" &&
        n_remaining < params$stopping_par * n_cases) break
    if (params$stopping_rule == "levels" &&
        level >= params$stopping_par) break

    # No more cues available?
    if (params$algorithm == "ifan" &&
        nrow(cue_stats[!cue_stats$cue %in% used_cues, ]) == 0L) break

    # Don't exceed max_levels
    if (level >= n_levels) break
  }

  # Trim to actual levels used
  actual_levels <- sum(out_cue != "")
  if (actual_levels == 0L) return(NULL)

  # Ensure last level is bidirectional (exit = 0.5)
  out_exit[actual_levels] <- 0.5

  list(
    cue = out_cue[seq_len(actual_levels)],
    class = out_class[seq_len(actual_levels)],
    direction = out_direction[seq_len(actual_levels)],
    threshold = out_threshold[seq_len(actual_levels)],
    exit = out_exit[seq_len(actual_levels)]
  )
}
