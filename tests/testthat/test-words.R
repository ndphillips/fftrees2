test_that("trees_to_words generates descriptions", {
  result <- fft(diagnosis ~ ., data = heart_train, quiet = TRUE)
  words <- result$words

  expect_true(is.character(words))
  expect_true(length(words) > 0)
  expect_true(all(grepl("predict", words)))
  expect_true(all(grepl("If ", words)))
})

test_that("words_to_tree parses a simple description", {
  desc <- "If age > 50, predict TRUE. If sex = 1, predict FALSE. Otherwise, predict TRUE."
  parsed <- words_to_tree(desc)

  expect_equal(parsed$cue, c("age", "sex"))
  expect_equal(parsed$direction, c(">", "="))
  expect_equal(parsed$threshold, c("50", "1"))
})
