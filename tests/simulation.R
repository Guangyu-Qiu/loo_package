# Defaults: 50 subjects, seed 648 and serial execution (one worker).
# Binary MAE/RMSE compare probabilities with observed 0/1 outcomes.
# The field `bias` stores prediction errors, not repeated-simulation bias.

# ---- simulate-data ----
# Input: n = 50, seed 648, predictor distributions and GLM coefficients.
# Output: cont, binary and known probabilities p; data remain in memory.
set.seed(648)

n <- 50L
X <- cbind(
  intercept = rep(1, n),
  x1 = rnorm(n, mean = 0, sd = 1),
  x2 = rnorm(n, mean = 5, sd = 5),
  x3 = rpois(n, lambda = 3),
  x4 = rbinom(n, size = 1, prob = 0.3),
  x5 = runif(n, min = 0, max = 10)
)

beta_cont <- c(1, 1, -0.5, 2, -2, 0.5)
cont <- data.frame(X, Y = drop(X %*% beta_cont) + rnorm(n, 0, 1))

# Retain the original coefficients and unstandardized predictors.
beta_binary <- c(-1, 0.3, -0.1, 0.3, -0.5, 0.1)
p <- plogis(drop(X %*% beta_binary))
binary <- data.frame(X, Y = rbinom(n, size = 1, prob = p))

# Keep truth outside binary so it cannot accidentally enter the fitted model.
# No existing CSV files are overwritten by this standalone example.
print(table(binary$Y))

