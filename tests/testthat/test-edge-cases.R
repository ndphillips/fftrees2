test_that("fft works with titanic dataset (character predictors)", {
  result <- fft(survived ~ ., data = titanic, quiet = TRUE)
  expect_s3_class(result, "fft")
  expect_true(result$trees$n >= 1)
})

test_that("fft errors on missing criterion", {
  expect_error(fft(nonexistent ~ ., data = heart_train, quiet = TRUE))
})

test_that("fft errors on non-data-frame input", {
  expect_error(fft(diagnosis ~ ., data = "not a data frame", quiet = TRUE))
})

test_that("fft errors on invalid algorithm", {
  expect_error(fft(diagnosis ~ ., data = heart_train,
                   algorithm = "invalid", quiet = TRUE))
})

test_that("fft errors on invalid goal", {
  expect_error(fft(diagnosis ~ ., data = heart_train,
                   goal = "invalid", quiet = TRUE))
})

test_that("compute_stats handles zero denominator", {
  # All one class: sens = 50/50 = 1, spec = 0/0 = NaN
  result <- compute_stats(hi = 50, fa = 0, mi = 0, cr = 0)
  expect_equal(result$sens, 1.0)
  expect_true(is.nan(result$spec) || is.na(result$spec))
})
