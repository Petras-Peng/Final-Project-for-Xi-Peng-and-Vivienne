test_that("mid_fit returns list of fitted models", {
  data <- data.frame(
    y = c(1, NA, 0, 1),
    x = c(2, 3, 4, 5)
  )

  mid_obj <- mid_impute(data, "y", m = 2)
  deleted <- mid_delete(mid_obj)
  fits <- mid_fit(deleted, y ~ x)

  expect_equal(length(fits), 2)
  expect_s3_class(fits[[1]], "lm")
})
