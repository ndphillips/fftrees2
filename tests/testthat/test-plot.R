test_that("plot.fft runs without error", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)
  expect_no_error(plot(result))
})

test_that("plot.fft what='tree' runs without error", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)
  expect_no_error(plot(result, what = "tree"))
})

test_that("plot.fft what='roc' runs without error", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)
  expect_no_error(plot(result, what = "roc"))
})

test_that("plot.fft what='cues' runs without error", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)
  expect_no_error(plot(result, what = "cues"))
})
