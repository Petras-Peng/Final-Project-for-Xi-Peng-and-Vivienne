test_that("mid_delete removes the correct rows", {
  data <- data.frame(
    y = c(1, NA, 0, 1),
    x = c(2, 3, 4, 5)
  )

  mid_obj <- mid_impute(data, "y", m = 2)
  deleted <- mid_delete(mid_obj)

  # Each dataset should have removed row 2
  expect_equal(nrow(deleted[[1]]), 3)
  expect_equal(nrow(deleted[[2]]), 3)

  # Outcome should have no NA remaining
  expect_false(any(is.na(deleted[[1]]$y)))
})
