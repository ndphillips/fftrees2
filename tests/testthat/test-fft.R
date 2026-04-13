test_that("fft creates an fft object from heart_train data", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)

  expect_s3_class(result, "fft")
  expect_true(result$trees$n >= 1)
  expect_equal(result$criterion, "diagnosis")
  expect_true(nrow(result$stats$train) > 0)
})

test_that("fft works with test data", {
  result <- fft(diagnosis ~ ., data = heart_train,
                data_test = heart_test, quiet = TRUE)

  expect_s3_class(result, "fft")
  expect_true(!is.null(result$stats$test))
  expect_true(nrow(result$stats$test) > 0)
})

test_that("fft works with a single cue", {
  result <- fft(diagnosis ~ age, data = heart_train, quiet = TRUE)

  expect_s3_class(result, "fft")
  expect_equal(result$cues, "age")
})

test_that("fft works with dfan algorithm", {
  result <- fft(diagnosis ~ ., data = heart_train,
                algorithm = "dfan", quiet = TRUE)

  expect_s3_class(result, "fft")
  expect_true(result$trees$n >= 1)
})

test_that("fft verbal descriptions are generated", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)

  expect_true(length(result$words) == result$trees$n)
  expect_true(all(nchar(result$words) > 0))
})

test_that("fft respects max_levels", {
  result <- fft(diagnosis ~ ., data = heart_train,
                max_levels = 2, quiet = TRUE)

  # All trees should have at most 2 nodes
  for (i in seq_len(result$trees$n)) {
    expect_true(result$trees$definitions$n_nodes[i] <= 2)
  }
})

test_that("fft accuracy is in valid range", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)

  s <- result$stats$train
  expect_true(all(s$acc >= 0 & s$acc <= 1))
  expect_true(all(s$bacc >= 0 & s$bacc <= 1))
  expect_true(all(s$sens >= 0 & s$sens <= 1))
  expect_true(all(s$spec >= 0 & s$spec <= 1))
})
