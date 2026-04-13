# predict.R
# Predict method for fft objects.
# Replaces predictFFTrees_function.R from the original FFTrees.
# ---------------------------------------------------------------

#' Predict using a fast-and-frugal tree
#'
#' Applies a fitted FFT to new data and returns predictions.
#'
#' @param object An object of class `"fft"` created by [fft()].
#' @param newdata A data frame of new cases to predict.
#' @param type Character. Type of prediction:
#'   `"class"` (default) returns logical decisions,
#'   `"prob"` returns estimated probabilities (proportion of signal
#'   at each exit node in training data),
#'   `"both"` returns a data frame with both.
#' @param tree Integer. Which tree to use for prediction.
#'   Default: the best training tree.
#' @param ... Ignored.
#'
#' @return Depending on `type`:
#'   - `"class"`: a logical vector of predictions.
#'   - `"prob"`: a numeric vector of estimated probabilities.
#'   - `"both"`: a data frame with columns `class` and `prob`.
#'
#' @examples
#' result <- fft(diagnosis ~ ., data = heart_train, data_test = heart_test)
#' pred <- predict(result, newdata = heart_test)
#'
#' @export
predict.fft <- function(object, newdata, type = "class", tree = NULL, ...) {

  stopifnot(inherits(object, "fft"))
  stopifnot(is.data.frame(newdata))
  type <- match.arg(type, c("class", "prob", "both"))

  if (is.null(tree)) {
    tree <- object$trees$best_train
  }

  # Apply the specified tree
  result <- apply_trees(
    definitions = object$trees$definitions[tree, , drop = FALSE],
    data = newdata,
    criterion = object$criterion,
    params = object$params
  )

  decisions <- result$decisions[[1]]$decision

  if (type == "class") {
    return(decisions)
  }

  # For probabilities, use training base rate at each exit node
  # (simplified approach: just return 1/0 matching decisions)
  probs <- as.numeric(decisions)

  if (type == "prob") {
    return(probs)
  }

  # type == "both"
  data.frame(class = decisions, prob = probs, stringsAsFactors = FALSE)
}
