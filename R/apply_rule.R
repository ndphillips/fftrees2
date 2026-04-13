# apply_rule.R
# Apply a single cue decision rule to a vector of values.
# Replaces apply_break() from the original FFTrees.
# --------------------------------------------------------

#' Apply a cue decision rule to a vector of values
#'
#' Given a cue's values, a direction, and a threshold, returns a logical
#' vector indicating a positive (TRUE / signal) decision for each case.
#'
#' @param values A vector of cue values (numeric or character).
#' @param direction Character. One of ">", ">=", "<", "<=", "=", "!=".
#' @param threshold The threshold value. For numeric cues, a single number.
#'   For factor/character cues, a character vector of matching values
#'   (or a comma-separated string that will be split).
#'
#' @return A logical vector the same length as `values`.
#'
#' @examples
#' apply_rule(c(1, 5, 3, 8), ">", 4)
#' apply_rule(c("a", "b", "c", "a"), "=", c("a", "c"))
#'
#' @export
apply_rule <- function(values, direction, threshold) {

  # For factor/character thresholds stored as comma-separated string

  if (is.character(threshold) && length(threshold) == 1L &&
      grepl(",", threshold, fixed = TRUE)) {
    threshold <- trimws(strsplit(threshold, ",", fixed = TRUE)[[1]])
  }

  switch(direction,
    ">"  = values > threshold,
    ">=" = values >= threshold,
    "<"  = values < threshold,
    "<=" = values <= threshold,
    "="  = values %in% threshold,
    "!=" = !(values %in% threshold),
    stop("Unknown direction: '", direction, "'", call. = FALSE)
  )
}
