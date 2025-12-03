test_that("mid_impute returns correct structure", {
  data <- data.frame(
    y = c(1, NA, 0, 1),
    x = c(2, 3, 4, 5)
  )

  obj <- mid_impute(data, "y", m = 2, seed = 123)

  expect_true("imp" %in% names(obj))
  expect_true("missing_index" %in% names(obj))
  expect_true("outcome" %in% names(obj))

  expect_equal(obj$outcome, "y")
  expect_equal(obj$missing_index, 2)

  expect_equal(obj$imp$m, 2)
})
