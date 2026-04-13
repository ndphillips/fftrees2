# fit.R
# Orchestrate the FFT fitting pipeline.
# Replaces the internal orchestration in fftrees_create() + fftrees_define().
# ---------------------------------------------------------------------------

#' Fit fast-and-frugal trees to training data
#'
#' Internal workhorse: ranks cues, grows trees, applies them to data,
#' ranks by goal, and returns the fitted result.
#'
#' @param formula A formula.
#' @param data Training data frame.
#' @param params List of all algorithm parameters.
#'
#' @return A list with fitted tree information.
#' @keywords internal
fit_trees <- function(formula, data, params) {

  criterion <- get_lhs(formula)

  # Step 1: Clean data
  data <- clean_data(data, formula, criterion, quiet = params$quiet)

  # Step 2: Rank cues on training data
  cue_stats <- rank_cues(
    data = data,
    criterion = criterion,
    goal = params$goal_threshold,
    sens_w = params$sens_w,
    cost_outcomes = params$cost_outcomes,
    cost_cues = params$cost_cues,
    n_thresholds = params$n_thresholds,
    my_goal = params$my_goal,
    my_goal_fun = params$my_goal_fun,
    quiet = params$quiet
  )

  # Step 3: Grow trees
  grown <- grow_fan(
    data = data,
    criterion = criterion,
    cue_stats = cue_stats,
    params = params
  )

  # Step 4: Apply trees to training data
  applied <- apply_trees(
    definitions = grown$definitions,
    data = data,
    criterion = criterion,
    params = params
  )

  # Step 5: Rank trees by goal (reorders definitions, stats, decisions, level_stats)
  ranked <- rank_trees(
    definitions = grown$definitions,
    stats = applied$stats,
    goal = params$goal,
    decisions = applied$decisions,
    level_stats = applied$level_stats
  )

  list(
    data = data,
    criterion = criterion,
    cue_names = setdiff(names(data), criterion),
    definitions = ranked$definitions,
    n_trees = nrow(ranked$definitions),
    stats_train = ranked$stats,
    decisions_train = ranked$decisions,
    level_stats_train = ranked$level_stats,
    cue_stats = cue_stats,
    best_train = ranked$best_tree
  )
}
