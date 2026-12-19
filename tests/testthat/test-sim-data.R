test_that("sim_data is reproducible and returns the requested columns", {
  specs <- list(list(name = "x", type = "norm",
                     params = list(mean = 0, sd = 1)))
  set.seed(648)
  first <- sim_data(10, specs, outcome = "cont", beta = 2)
  set.seed(648)
  second <- sim_data(10, specs, outcome = "cont", beta = 2)

  expect_equal(first, second)
  expect_equal(dim(first), c(10L, 2L))
  expect_named(first, c("x", "y"))
})

test_that("sim_data reports invalid inputs", {
  normal <- list(name = "x", type = "norm", params = list(mean = 0, sd = 1))
  bernoulli <- list(name = "b", type = "bernoulli", params = list(prob = 1.5))
  invalid_sd <- list(name = "x", type = "norm", params = list(mean = 0, sd = -1))
  invalid_type <- list(name = "x", type = "gamma", params = list(shape = 1))

  expect_error(sim_data(0, list(normal)), "n must be a positive integer")
  expect_error(sim_data(10, list(normal), outcome = "count", beta = c(1, 2)),
               "beta must have 1 finite numeric coefficients")
  expect_error(sim_data(10, list(bernoulli)), "prob must be between 0 and 1")
  expect_error(sim_data(10, list(invalid_sd)), "sd must be nonnegative")
  expect_error(sim_data(10, list(invalid_type)), "type must be one of")
  expect_error(sim_data(10, list(normal, normal)), "Column names must be unique")
  expect_error(sim_data(10, list(normal), beta = 1), "Specify outcome")
})
