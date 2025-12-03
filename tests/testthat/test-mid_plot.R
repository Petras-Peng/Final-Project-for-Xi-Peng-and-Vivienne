test_that("mid_plot returns a ggplot object", {
  skip_if_not_installed("ggplot2")

  data <- data.frame(
    y = c(1, NA, 0, 1, 0),
    x = c(2, 3, 4, 5, 6)
  )

  # CC
  cc_fit <- lm(y ~ x, data = na.omit(data))

  # Standard MI
  imp <- mice::mice(data, m = 2, printFlag = FALSE)
  fits_mi <- with(imp, lm(y ~ x))
  mi_sum <- summary(mice::pool(fits_mi))

  # MID
  mid_obj <- mid_impute(data, "y", m = 2)
  deleted <- mid_delete(mid_obj)
  fits_mid <- mid_fit(deleted, y ~ x)
  mid_sum <- mid_pool(mid_obj, fits_mid)

  p <- mid_plot(cc_fit, mi_sum, mid_sum)

  expect_s3_class(p, "ggplot")
})
