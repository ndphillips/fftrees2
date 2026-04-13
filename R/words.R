# words.R
# Convert FFT definitions to/from verbal descriptions.
# Replaces fftrees_ffttowords() and fftrees_wordstofftrees().
# -------------------------------------------------------------

#' Convert tree definitions to verbal descriptions
#'
#' Generates a human-readable English description for each tree
#' in a definitions data frame.
#'
#' @param definitions Data frame of tree definitions (with list columns).
#' @return Character vector with one description per tree.
#' @keywords internal
trees_to_words <- function(definitions) {

  n_trees <- nrow(definitions)
  words <- character(n_trees)

  for (i in seq_len(n_trees)) {
    cues <- definitions$cue[[i]]
    directions <- definitions$direction[[i]]
    thresholds <- definitions$threshold[[i]]
    exits <- definitions$exit[[i]]
    n_nodes <- length(cues)

    sentences <- character(n_nodes)

    for (j in seq_len(n_nodes)) {
      # Build the condition text
      dir_text <- direction_to_text(directions[j])
      thresh_text <- thresholds[j]

      # Format threshold for factor cues
      if (directions[j] %in% c("=", "!=") && grepl(",", thresh_text, fixed = TRUE)) {
        vals <- strsplit(thresh_text, ",", fixed = TRUE)[[1]]
        thresh_text <- paste0("{", paste(trimws(vals), collapse = ", "), "}")
      }

      condition <- paste0(cues[j], " ", dir_text, " ", thresh_text)

      # Determine prediction at this node
      if (j == n_nodes) {
        # Final node: bidirectional
        sentences[j] <- paste0("If ", condition,
                               ", predict TRUE. Otherwise, predict FALSE.")
      } else if (exits[j] == 1) {
        sentences[j] <- paste0("If ", condition, ", predict TRUE.")
      } else if (exits[j] == 0) {
        # Exit FALSE means: if condition is FALSE, predict FALSE
        # Equivalently: if NOT condition, predict FALSE
        sentences[j] <- paste0("If ", negate_condition(cues[j], directions[j], thresh_text),
                               ", predict FALSE.")
      }
    }

    words[i] <- paste(sentences, collapse = " ")
  }

  words
}


#' Convert a direction symbol to readable text
#' @keywords internal
direction_to_text <- function(direction) {
  switch(direction,
    ">"  = ">",
    ">=" = ">=",
    "<"  = "<",
    "<=" = "<=",
    "="  = "=",
    "!=" = "!=",
    direction
  )
}

#' Negate a condition for verbal descriptions
#' @keywords internal
negate_condition <- function(cue, direction, threshold) {
  neg_dir <- switch(direction,
    ">"  = "<=",
    ">=" = "<",
    "<"  = ">=",
    "<=" = ">",
    "="  = "!=",
    "!=" = "=",
    direction
  )
  paste0(cue, " ", neg_dir, " ", threshold)
}


#' Parse a verbal tree description into a definition
#'
#' Parses a natural language FFT description into its component parts.
#'
#' @param description Character string describing an FFT.
#' @return A list with vectors: cue, class, direction, threshold, exit.
#'
#' @examples
#' words_to_tree("If age > 50, predict TRUE. If sex = {m}, predict FALSE. Otherwise, predict TRUE.")
#'
#' @export
words_to_tree <- function(description) {
  # Split into sentences
  sentences <- trimws(strsplit(description, "\\.")[[1]])
  sentences <- sentences[nchar(sentences) > 0L]

  n_nodes <- length(sentences)

  cues <- character(n_nodes)
  directions <- character(n_nodes)
  thresholds <- character(n_nodes)
  exits <- numeric(n_nodes)

  for (i in seq_len(n_nodes)) {
    sent <- sentences[i]

    # Check for "Otherwise" pattern (final node continuation)
    if (grepl("^otherwise", sent, ignore.case = TRUE)) {
      # This is the second half of the final node — handled by the previous node
      n_nodes <- i - 1L
      break
    }

    # Extract: "If CUE DIRECTION THRESHOLD, predict DECISION"
    pattern <- "^[Ii]f\\s+(.+?)\\s*(>|>=|<|<=|=|!=)\\s*(.+?)\\s*,\\s*predict\\s+(TRUE|FALSE|True|False)"
    match <- regmatches(sent, regexec(pattern, sent))[[1]]

    if (length(match) < 5L) {
      stop("Could not parse sentence: '", sent, "'", call. = FALSE)
    }

    cues[i] <- trimws(match[2])
    directions[i] <- match[3]

    # Clean threshold: remove braces for sets
    thresh <- trimws(match[4])
    thresh <- gsub("^\\{|\\}$", "", thresh)
    thresholds[i] <- thresh

    prediction <- toupper(trimws(match[5]))

    # Determine exit type
    if (i == n_nodes || (i < length(sentences) &&
        grepl("^otherwise", sentences[i + 1], ignore.case = TRUE))) {
      exits[i] <- 0.5  # final/bidirectional
    } else if (prediction == "TRUE") {
      exits[i] <- 1
    } else {
      exits[i] <- 0
    }
  }

  # Trim to actual nodes
  list(
    cue = cues[seq_len(n_nodes)],
    class = rep("n", n_nodes),  # will be determined from data
    direction = directions[seq_len(n_nodes)],
    threshold = thresholds[seq_len(n_nodes)],
    exit = exits[seq_len(n_nodes)]
  )
}
