test_that("compute_stats returns correct values for known inputs", {
  # Perfect classification
  result <- compute_stats(hi = 50, fa = 0, mi = 0, cr = 50)
  expect_equal(result$n, 100)
  expect_equal(result$sens, 1.0)
  expect_equal(result$spec, 1.0)
  expect_equal(result$acc, 1.0)
  expect_equal(result$bacc, 1.0)
  expect_equal(result$far, 0.0)
  expect_equal(result$ppv, 1.0)
  expect_equal(result$npv, 1.0)
})

test_that("compute_stats handles all-wrong classification", {
  result <- compute_stats(hi = 0, fa = 50, mi = 50, cr = 0)
  expect_equal(result$acc, 0.0)
  expect_equal(result$sens, 0.0)
  expect_equal(result$spec, 0.0)
})

test_that("compute_stats is vectorized", {
  result <- compute_stats(hi = c(10, 20), fa = c(5, 5),
                          mi = c(5, 5), cr = c(30, 20))
  expect_equal(nrow(result), 2)
  expect_equal(result$n, c(50, 50))
})

test_that("compute_stats computes wacc with custom sens_w", {
  result <- compute_stats(hi = 40, fa = 10, mi = 10, cr = 40, sens_w = 0.75)
  expect_equal(result$wacc, 0.8 * 0.75 + 0.8 * 0.25)
})

test_that("compute_stats handles cost_outcomes", {
  result <- compute_stats(hi = 10, fa = 5, mi = 5, cr = 30,
                          cost_outcomes = list(hi = 0, fa = 2, mi = 3, cr = 0))
  expect_false(is.na(result$cost_dec))
  expect_false(is.na(result$cost))
})

test_that("compute_stats handles my_goal", {
  my_acc <- function(hi, fa, mi, cr) (hi + cr) / (hi + fa + mi + cr)
  result <- compute_stats(hi = 10, fa = 5, mi = 5, cr = 30,
                          my_goal = "my_acc", my_goal_fun = my_acc)
  expect_true("my_acc" %in% names(result))
  expect_equal(result$my_acc, 0.8)
})

test_that("compute_stats_from_predictions works", {
  pred <- c(TRUE, TRUE, FALSE, FALSE, TRUE)
  crit <- c(TRUE, FALSE, FALSE, TRUE, TRUE)
  result <- compute_stats_from_predictions(pred, crit)
  expect_equal(result$hi, 2)
  expect_equal(result$fa, 1)
  expect_equal(result$mi, 1)
  expect_equal(result$cr, 1)
})

test_that("compute_stats_from_predictions handles NAs", {
  pred <- c(TRUE, NA, FALSE, FALSE)
  crit <- c(TRUE, TRUE, FALSE, NA)
  result <- compute_stats_from_predictions(pred, crit)
  # Only 2 valid cases: (TRUE, TRUE) and (FALSE, FALSE)
  expect_equal(result$n, 2)
})
