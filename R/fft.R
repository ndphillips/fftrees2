# fft.R
# Main user-facing function to create fast-and-frugal trees.
# Replaces FFTrees() from the original FFTrees package.
# ----------------------------------------------------------

#' Create fast-and-frugal trees (FFTs)
#'
#' The main function of the **fftrees2** package. Creates one or more
#' fast-and-frugal trees for a binary classification problem, evaluates
#' them on training data, and optionally on test data.
#'
#' @param formula A [formula] specifying a binary criterion variable
#'   (logical, or factor/character with exactly 2 levels) as a function
#'   of predictor variables (cues).
#' @param data A data frame of training data.
#' @param data_test An optional data frame of test data with the same
#'   structure as `data`.
#' @param algorithm Character. Algorithm for tree construction:
#'   `"ifan"` (default) uses initial cue rankings for all trees;
#'   `"dfan"` dynamically re-ranks cues at each level using remaining cases.
#' @param goal Character. Statistic to maximize when **selecting** the
#'   best tree. One of: `"acc"`, `"bacc"` (default), `"wacc"`,
#'   `"dprime"`, `"cost"`.
#' @param goal_chase Character. Statistic to maximize when **constructing**
#'   trees. Same options as `goal`. Default: same as `goal`.
#' @param goal_threshold Character. Statistic to maximize when optimizing
#'   cue thresholds. Same options as `goal`. Default: same as `goal`.
#' @param max_levels Integer. Maximum number of tree nodes. Default: 4.
#' @param n_thresholds Integer. Number of candidate thresholds to test
#'   for numeric cues. Default: 10.
#' @param repeat_cues Logical. Can cues appear more than once in a tree?
#'   Only relevant for `algorithm = "dfan"`. Default: TRUE.
#' @param stopping_rule Character. When to stop growing trees:
#'   `"exemplars"` (stop when few cases remain),
#'   `"levels"` (stop at a fixed depth), or
#'   `"statdelta"` (stop when improvement is small). Default: "exemplars".
#' @param stopping_par Numeric. Parameter for `stopping_rule`.
#'   For "exemplars": minimum proportion remaining (default: 0.10).
#'   For "levels": maximum depth (integer).
#'   For "statdelta": minimum improvement threshold.
#' @param sens_w Numeric (0-1). Weight given to sensitivity vs. specificity
#'   in weighted accuracy (wacc). Default: 0.50 (= balanced accuracy).
#' @param cost_outcomes Named list with elements `hi`, `fa`, `mi`, `cr`
#'   giving the cost of each outcome type. Default: `list(hi=0, fa=1, mi=1, cr=0)`.
#' @param cost_cues Named list of per-cue costs. Cues not listed are
#'   assumed to cost 0. Default: NULL.
#' @param my_goal Character. Name of a user-defined goal statistic.
#'   Must be used together with `my_goal_fun`. Default: NULL.
#' @param my_goal_fun A function of `(hi, fa, mi, cr)` computing the
#'   user-defined goal. Default: NULL.
#' @param my_tree Character. A verbal description of an FFT to use
#'   instead of algorithm-generated trees. Default: NULL.
#' @param quiet Logical. Suppress progress messages? Default: TRUE.
#'
#' @return An object of class `"fft"`, a list containing:
#' \describe{
#'   \item{formula}{The formula used.}
#'   \item{criterion}{Name of the criterion variable.}
#'   \item{cues}{Names of all predictor variables.}
#'   \item{trees}{List with `definitions`, `n`, `best_train`, `best_test`.}
#'   \item{stats}{List with `train` and `test` data frames.}
#'   \item{decisions}{List with `train` and `test` per-tree decision lists.}
#'   \item{cue_stats}{Data frame of cue rankings.}
#'   \item{params}{All parameters used.}
#'   \item{data}{List with `train` and `test` data frames.}
#'   \item{words}{Character vector of verbal tree descriptions.}
#' }
#'
#' @examples
#' # Create FFTs for heart disease prediction
#' result <- fft(diagnosis ~ ., data = heart_train, data_test = heart_test)
#' print(result)
#' plot(result)
#'
#' @export
fft <- function(formula,
                data,
                data_test = NULL,
                algorithm = "ifan",
                goal = "bacc",
                goal_chase = goal,
                goal_threshold = goal,
                max_levels = 4L,
                n_thresholds = 10L,
                repeat_cues = TRUE,
                stopping_rule = "exemplars",
                stopping_par = 0.10,
                sens_w = 0.50,
                cost_outcomes = list(hi = 0, fa = 1, mi = 1, cr = 0),
                cost_cues = NULL,
                my_goal = NULL,
                my_goal_fun = NULL,
                my_tree = NULL,
                quiet = TRUE) {

  # --- Validate inputs ---
  stopifnot(inherits(formula, "formula"))
  stopifnot(is.data.frame(data))
  stopifnot(algorithm %in% c("ifan", "dfan"))
  validate_goal(goal, my_goal)
  validate_goal(goal_chase, my_goal)
  validate_goal(goal_threshold, my_goal)
  stopifnot(is.numeric(max_levels), max_levels >= 1L)
  stopifnot(is.numeric(sens_w), sens_w >= 0, sens_w <= 1)

  criterion <- get_lhs(formula)
  if (!criterion %in% names(data)) {
    stop("Criterion '", criterion, "' not found in data.", call. = FALSE)
  }

  # --- Build params list ---
  params <- list(
    algorithm = algorithm,
    goal = goal,
    goal_chase = goal_chase,
    goal_threshold = goal_threshold,
    max_levels = as.integer(max_levels),
    n_thresholds = as.integer(n_thresholds),
    repeat_cues = repeat_cues,
    stopping_rule = stopping_rule,
    stopping_par = stopping_par,
    sens_w = sens_w,
    cost_outcomes = cost_outcomes,
    cost_cues = cost_cues,
    my_goal = my_goal,
    my_goal_fun = my_goal_fun,
    quiet = quiet
  )

  # --- Fit trees on training data ---
  if (!is.null(my_tree)) {
    # TODO: implement words_to_trees() path
    stop("my_tree is not yet implemented in fftrees2.", call. = FALSE)
  }

  fitted <- fit_trees(formula = formula, data = data, params = params)

  # --- Apply to test data (if available) ---
  stats_test <- NULL
  decisions_test <- NULL
  level_stats_test <- NULL
  best_test <- NA_integer_
  data_test_clean <- NULL

  if (!is.null(data_test)) {
    data_test_clean <- clean_data(data_test, formula, criterion, quiet = quiet)

    test_result <- apply_trees(
      definitions = fitted$definitions,
      data = data_test_clean,
      criterion = criterion,
      params = params
    )
    stats_test <- test_result$stats
    decisions_test <- test_result$decisions
    level_stats_test <- test_result$level_stats

    # Find best test tree
    best_idx <- which.max(stats_test[[goal]])
    best_test <- if (length(best_idx) > 0L) best_idx[1] else NA_integer_
  }

  # --- Generate verbal descriptions ---
  words <- trees_to_words(fitted$definitions)

  # --- Build output object ---
  result <- list(
    formula = formula,
    criterion = fitted$criterion,
    cues = fitted$cue_names,

    trees = list(
      definitions = fitted$definitions,
      n = fitted$n_trees,
      best_train = fitted$best_train,
      best_test = best_test
    ),

    stats = list(
      train = fitted$stats_train,
      test = stats_test
    ),

    decisions = list(
      train = fitted$decisions_train,
      test = decisions_test
    ),

    level_stats = list(
      train = fitted$level_stats_train,
      test = level_stats_test
    ),

    cue_stats = fitted$cue_stats,
    params = params,

    data = list(
      train = fitted$data,
      test = data_test_clean
    ),

    words = words
  )

  class(result) <- "fft"
  result
}
