# utils.R
# Small shared helper functions for fftrees2
# -------------------------------------------

#' Get the left-hand side of a formula
#' @param formula A formula object.
#' @return The criterion variable name as a character string.
#' @keywords internal
get_lhs <- function(formula) {
  lhs <- formula[[2]]
  deparse(lhs)
}

#' Get stat names for a given my_goal
#'
#' Returns the standard vector of stat column names, optionally including
#' a user-defined goal. This replaces the 8+ duplicated if/else blocks
#' in the original package.
#'
#' @param my_goal Optional name of a user-defined goal (character or NULL).
#' @param include_freq Include frequency columns (n, hi, fa, mi, cr)?
#' @param include_cost Include cost columns?
#' @return A character vector of stat names.
#' @keywords internal
stat_names <- function(my_goal = NULL, include_freq = FALSE, include_cost = TRUE) {
  nms <- character(0)

  if (include_freq) {
    nms <- c(nms, "n", "hi", "fa", "mi", "cr")
  }

  nms <- c(nms, "sens", "spec", "far", "ppv", "npv",
           "dprime", "acc", "bacc", "wacc")


  if (!is.null(my_goal)) {
    nms <- c(nms, my_goal)
  }

  if (include_cost) {
    nms <- c(nms, "cost_dec", "cost")
  }

  nms
}

#' Validate that a goal string is recognized
#' @param goal A character string.
#' @param my_goal Optional user-defined goal name.
#' @return Invisible TRUE if valid; stops with error otherwise.
#' @keywords internal
validate_goal <- function(goal, my_goal = NULL) {
  valid <- c("acc", "bacc", "wacc", "dprime", "cost")
  if (!is.null(my_goal)) valid <- c(valid, my_goal)
  if (!goal %in% valid) {
    stop("goal must be one of: ", paste(valid, collapse = ", "),
         ". Got: '", goal, "'", call. = FALSE)
  }
  invisible(TRUE)
}

#' Clean and prepare data for FFT fitting
#'
#' Removes columns not in the formula, converts factors/characters in the
#' criterion to logical, and converts all factor columns to character.
#'
#' @param data A data frame.
#' @param formula A formula.
#' @param criterion The criterion variable name.
#' @param quiet Suppress messages?
#' @return A cleaned data frame.
#' @keywords internal
clean_data <- function(data, formula, criterion, quiet = TRUE) {
  # Keep only columns in the formula
  data <- stats::model.frame(formula = formula, data = data, na.action = NULL)

  # Convert factor criterion to logical
  if (is.factor(data[[criterion]]) || is.character(data[[criterion]])) {
    vals <- unique(data[[criterion]])
    vals <- vals[!is.na(vals)]
    if (length(vals) != 2L) {
      stop("Criterion '", criterion, "' must have exactly 2 unique values, got ",
           length(vals), call. = FALSE)
    }
    data[[criterion]] <- data[[criterion]] == vals[2]
    if (!quiet) {
      cli::cli_alert_info("Converted criterion to logical: '{criterion}' == '{vals[2]}'")
    }
  }

  # Convert factor/logical predictors to character
  pred_cols <- setdiff(names(data), criterion)
  for (col in pred_cols) {
    if (is.factor(data[[col]])) {
      data[[col]] <- as.character(data[[col]])
    }
  }

  data
}
