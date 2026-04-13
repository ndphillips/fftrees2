test_that("apply_rule works for numeric >", {
  expect_equal(apply_rule(c(1, 5, 3, 8), ">", 4), c(FALSE, TRUE, FALSE, TRUE))
})

test_that("apply_rule works for numeric <=", {
  expect_equal(apply_rule(c(1, 5, 3, 8), "<=", 4), c(TRUE, FALSE, TRUE, FALSE))
})

test_that("apply_rule works for numeric >=", {
  expect_equal(apply_rule(c(1, 4, 5), ">=", 4), c(FALSE, TRUE, TRUE))
})

test_that("apply_rule works for numeric <", {
  expect_equal(apply_rule(c(1, 4, 5), "<", 4), c(TRUE, FALSE, FALSE))
})

test_that("apply_rule works for factor =", {
  expect_equal(apply_rule(c("a", "b", "c"), "=", c("a", "c")),
               c(TRUE, FALSE, TRUE))
})

test_that("apply_rule works for factor !=", {
  expect_equal(apply_rule(c("a", "b", "c"), "!=", "b"),
               c(TRUE, FALSE, TRUE))
})

test_that("apply_rule handles comma-separated threshold string", {
  expect_equal(apply_rule(c("a", "b", "c"), "=", "a,c"),
               c(TRUE, FALSE, TRUE))
})

test_that("apply_rule returns NA for NA values", {
  result <- apply_rule(c(1, NA, 3), ">", 2)
  expect_true(is.na(result[2]))
  expect_equal(result[c(1, 3)], c(FALSE, TRUE))
})
