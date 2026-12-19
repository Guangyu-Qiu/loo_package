test_that("result methods describe the full model and LOO fits", {
  result <- run_loo(y ~ x, example_data)
  full_fit <- lm(y ~ x, data = example_data)

  expect_equal(coef(result), coef(full_fit))
  expect_equal(vcov(result), vcov(full_fit))
  expect_equal(dim(coef(result, type = "loo")), c(nrow(example_data), 2L))
  expect_output(print(result), "MAE:.*RMSE:")
  expect_output(summary(result), "Formula:.*Family:")
  expect_output(summary(result), "MAE:.*RMSE:")
})

test_that("plot returns a histogram of prediction errors", {
  result <- run_loo(y ~ x, example_data)
  path <- tempfile(fileext = ".pdf")
  grDevices::pdf(path)
  on.exit({
    grDevices::dev.off()
    unlink(path)
  })

  histogram <- plot(result)
  expect_s3_class(histogram, "histogram")
  expect_equal(sum(histogram$counts), nrow(example_data))
})
