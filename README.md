# looglm

[![R-CMD-check](https://github.com/Guangyu-Qiu/loo_package/actions/workflows/R-CMD-check.yaml/badge.svg?branch=master)](https://github.com/Guangyu-Qiu/loo_package/actions/workflows/R-CMD-check.yaml)

An R package for leave-one-out prediction with generalized linear models.

```r
library(looglm)
run_loo(low ~ age + lwt + smoke, looglm::birthwt, family = "binomial")
```

The bundled `birthwt` dataset contains birth weights and maternal characteristics. See
`?birthwt` for the column definitions and original source.

`sim_data()` can generate the predictors and outcome in one call.

```r
specs <- list(list(name = "x", type = "norm", params = list(mean = 0, sd = 1)))
dat <- sim_data(100, specs, outcome = "binary", beta = 0.5)
run_loo(y ~ x, dat, family = "binomial")
```

See [GitHub Actions](https://github.com/Guangyu-Qiu/loo_package/actions) for the latest package checks.
