test_that("find_threshold_numeric returns a data frame", {
  cue_v <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
  criterion_v <- c(rep(FALSE, 5), rep(TRUE, 5))
  result <- find_threshold_numeric(cue_v, criterion_v, goal = "bacc")

  expect_true(is.data.frame(result))
  expect_true(nrow(result) > 0)
  expect_true("threshold" %in% names(result))
  expect_true("direction" %in% names(result))
  expect_true("bacc" %in% names(result))
})

test_that("find_threshold_numeric finds optimal threshold for clean split", {
  cue_v <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
  criterion_v <- c(rep(FALSE, 5), rep(TRUE, 5))
  result <- find_threshold_numeric(cue_v, criterion_v, goal = "bacc")

  best <- result[1, ]
  expect_equal(best$bacc, 1.0)
  expect_equal(best$acc, 1.0)
})

test_that("find_threshold_numeric handles all-same criterion", {
  cue_v <- c(1, 2, 3, 4, 5)
  criterion_v <- c(TRUE, TRUE, TRUE, TRUE, TRUE)
  result <- find_threshold_numeric(cue_v, criterion_v, goal = "bacc")

  # With all TRUE criterion, spec is undefined (0/0)
  expect_true(is.data.frame(result))
})

test_that("find_threshold_numeric handles NAs", {
  cue_v <- c(1, NA, 3, 4, 5)
  criterion_v <- c(FALSE, FALSE, FALSE, TRUE, TRUE)
  result <- find_threshold_numeric(cue_v, criterion_v, goal = "bacc")
  expect_true(nrow(result) > 0)
})

test_that("find_threshold_factor returns a data frame", {
  cue_v <- c("a", "b", "c", "a", "b", "c")
  criterion_v <- c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE)
  result <- find_threshold_factor(cue_v, criterion_v, goal = "bacc")

  expect_true(is.data.frame(result))
  expect_true(nrow(result) > 0)
})

test_that("find_threshold_factor finds correct threshold", {
  cue_v <- c("a", "a", "b", "b", "b")
  criterion_v <- c(TRUE, TRUE, FALSE, FALSE, FALSE)
  result <- find_threshold_factor(cue_v, criterion_v, goal = "bacc")

  # "a" should be the best threshold (perfect split)
  best <- result[1, ]
  expect_equal(best$bacc, 1.0)
  expect_equal(best$threshold, "a")
})
