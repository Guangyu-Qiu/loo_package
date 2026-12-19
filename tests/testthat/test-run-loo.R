test_that("LOO predictions and coefficients agree with individual lm fits", {
  result <- run_loo(y ~ x, example_data)
  fits <- lapply(seq_len(nrow(example_data)), function(i) {
    lm(y ~ x, data = example_data[-i, ])
  })
  expected_predictions <- vapply(seq_along(fits), function(i) {
    unname(predict(fits[[i]], newdata = example_data[i, , drop = FALSE]))
  }, numeric(1))
  expected_coefficients <- do.call(rbind, lapply(fits, coef))
  errors <- expected_predictions - example_data$y

  expect_s3_class(result, "loo_results")
  expect_equal(unname(result$observed), example_data$y)
  expect_equal(result$predicted, expected_predictions)
  expect_equal(coef(result, type = "loo"), expected_coefficients)
  expect_equal(result$mae, mean(abs(errors)))
  expect_equal(result$rmse, sqrt(mean(errors^2)))
})

test_that("run_loo reports invalid inputs", {
  expect_error(run_loo(~ x, example_data), "formula must be valid")
  expect_error(run_loo(y ~ x, example_data, family = "gamma"),
               "family must be")
  expect_error(run_loo(y ~ x, example_data, family = "poisson", link = "logit"),
               "For family 'poisson'")
  expect_error(run_loo(y ~ x, example_data, weights = c(1, 2)),
               "weights must contain")
  expect_error(run_loo(y ~ x, example_data, workers = 0),
               "workers must be a positive integer")
  expect_error(run_loo(y ~ x, data.frame(x = rep(1, 3), y = rep(1, 3))),
               "Full-data model")
})

test_that("serial and parallel LOO results agree", {
  serial <- run_loo(y ~ x, example_data, workers = 1)
  parallel <- run_loo(y ~ x, example_data, workers = 2)

  expect_equal(parallel$predicted, serial$predicted)
  expect_equal(coef(parallel, type = "loo"), coef(serial, type = "loo"))
  expect_equal(parallel$mae, serial$mae)
  expect_equal(parallel$rmse, serial$rmse)
})
