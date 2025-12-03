test_that("mid_pool returns a summary table", {
  data <- data.frame(
    y = c(1, NA, 0, 1),
    x = c(2, 3, 4, 5)
  )

  mid_obj <- mid_impute(data, "y", m = 2)
  deleted <- mid_delete(mid_obj)
  fits <- mid_fit(deleted, y ~ x)
  pooled <- mid_pool(mid_obj, fits)

  expect_true(is.data.frame(pooled))
  expect_true("estimate" %in% names(pooled))
})
