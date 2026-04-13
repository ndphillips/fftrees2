test_that("predict.fft returns logical vector", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)
  pred <- predict(result, newdata = heart_test)

  expect_true(is.logical(pred))
  expect_equal(length(pred), nrow(heart_test))
})

test_that("predict.fft returns probabilities", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)
  pred <- predict(result, newdata = heart_test, type = "prob")

  expect_true(is.numeric(pred))
  expect_equal(length(pred), nrow(heart_test))
})

test_that("predict.fft type 'both' returns data frame", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)
  pred <- predict(result, newdata = heart_test, type = "both")

  expect_true(is.data.frame(pred))
  expect_true("class" %in% names(pred))
  expect_true("prob" %in% names(pred))
})
