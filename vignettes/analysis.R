# ---- predictor-summary ----
# Input: the shared predictors in cont.
# Output: predictor_summary with mean, SD and range.
predictor_names <- paste0("x", 1:5)
predictor_summary <- data.frame(
  Predictor = predictor_names,
  Mean = vapply(cont[predictor_names], mean, numeric(1)),
  SD = vapply(cont[predictor_names], sd, numeric(1)),
  Minimum = vapply(cont[predictor_names], min, numeric(1)),
  Maximum = vapply(cont[predictor_names], max, numeric(1)),
  row.names = NULL
)
print(predictor_summary, digits = 3, row.names = FALSE)

# ---- predictor-distributions ----
# Input: the five shared predictors.
# Output: histograms and count plots of their distributions.
predictor_long <- stack(cont[predictor_names])
print(
ggplot2::ggplot(mapping = ggplot2::aes(x = values)) +
  ggplot2::geom_histogram(
    data = subset(predictor_long, ind %in% c("x1", "x2", "x5")),
    bins = 10, fill = "steelblue", color = "white"
  ) +
  ggplot2::geom_bar(
    data = subset(predictor_long, ind %in% c("x3", "x4")),
    width = 0.8, fill = "steelblue", color = "white"
  ) +
  ggplot2::facet_wrap(~ ind, scales = "free", ncol = 3) +
  ggplot2::labs(x = "Observed value", y = "Count") +
  ggplot2::theme_minimal(base_size = 12)
)

# ---- outcome-summary ----
# Input: cont and binary.
# Output: outcome_summary for both responses.
outcome_summary <- data.frame(
  Dataset = c("Continuous", "Binary"),
  N = c(nrow(cont), nrow(binary)),
  Mean = c(mean(cont$Y), mean(binary$Y)),
  SD = c(sd(cont$Y), sd(binary$Y)),
  Minimum = c(min(cont$Y), min(binary$Y)),
  Maximum = c(max(cont$Y), max(binary$Y))
)
print(outcome_summary, digits = 3, row.names = FALSE)

# ---- continuous-outcome ----
# Input: cont$Y.
# Output: a continuous-outcome histogram.
print(
ggplot2::ggplot(cont, ggplot2::aes(x = Y)) +
  ggplot2::geom_histogram(bins = 10, fill = "steelblue", color = "white") +
  ggplot2::labs(title = "Continuous outcome", x = "Y", y = "Count") +
  ggplot2::theme_minimal(base_size = 12)
)

# ---- binary-outcome ----
# Input: binary$Y.
# Output: counts of outcomes 0 and 1.
print(
ggplot2::ggplot(binary, ggplot2::aes(x = factor(Y, levels = c(0, 1)))) +
  ggplot2::geom_bar(fill = "steelblue", width = 0.6) +
  ggplot2::geom_text(ggplot2::aes(label = ggplot2::after_stat(count)),
                     stat = "count", vjust = -0.4) +
  ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
  ggplot2::labs(title = "Binary outcome", x = "Y", y = "Count") +
  ggplot2::theme_minimal(base_size = 12)
)

# ---- examples ----
# Input: the two simulated datasets and the five-predictor formula.
# Output: cont_result, binary_result, printed metrics and error plots.
model_formula <- Y ~ x1 + x2 + x3 + x4 + x5

cont_result <- run_loo(model_formula, cont, gaussian, "identity")
binary_result <- run_loo(model_formula, binary, binomial, "logit")

print(cont_result)
summary(binary_result)
print(plot(cont_result))
print(plot(binary_result))

# ---- binary-diagnostics ----
# Input: LOO probabilities, observed binary outcomes and known simulation truth.
# Output: observed-outcome scores, oracle expected risk and probability recovery.
# Observed-outcome MAE/RMSE stay on the original assignment's target.
# Brier score is mean squared probability error against observed 0/1 outcomes.
# The intercept-only benchmark also excludes each subject's own outcome.
null_probability <- (sum(binary$Y) - binary$Y) / (nrow(binary) - 1L)
score_predictions <- function(predicted, observed) {
  error <- predicted - observed
  c(MAE = mean(abs(error)), RMSE = sqrt(mean(error^2)),
    Brier = mean(error^2))
}
binary_scores <- data.frame(
  Predictor = c("LOO logistic", "LOO intercept-only", "Known probability (realized)"),
  rbind(score_predictions(binary_result$predicted, binary$Y),
        score_predictions(null_probability, binary$Y),
        score_predictions(p, binary$Y)),
  row.names = NULL
)
print(binary_scores, digits = 4, row.names = FALSE)

# For Y ~ Bernoulli(p), E[(p-Y)^2 | p] = p(1-p).
# sqrt(mean(p*(1-p))) is the square root of expected MSE, conditional on X;
# it is not a strict lower bound for RMSE in one realized random sample.
# The oracle MAE below evaluates prediction p; p need not minimize MAE.
oracle_risk <- data.frame(
  Scenario = "Original model",
  Oracle_expected_MAE = 2 * mean(p * (1 - p)),
  Oracle_root_expected_MSE = sqrt(mean(p * (1 - p)))
)
print(oracle_risk, digits = 4, row.names = FALSE)

# A separate simulation-only target: recovering p rather than predicting Y.
# These are not replacements for the observed-outcome scores above.
probability_error <- binary_result$predicted - p
probability_recovery <- data.frame(
  Target = "Known generating probability p",
  MAE = mean(abs(probability_error)),
  RMSE = sqrt(mean(probability_error^2))
)
print(probability_recovery, digits = 4, row.names = FALSE)

# ---- verification ----
# Input: this script's results and functions.
# Output: independent-refit checks and default/serial agreement checks.
# Independent glm()/predict() refits check the entire held-out-row workflow.
reference_predictions <- function(data, family, link) {
  vapply(seq_len(nrow(data)), function(i) {
    fit <- stats::glm(model_formula, data = data[-i, , drop = FALSE],
                      family = family(link = link))
    stopifnot(isTRUE(fit$converged), all(is.finite(stats::coef(fit))))
    as.numeric(stats::predict(fit, newdata = data[i, , drop = FALSE],
                              type = "response"))
  }, numeric(1))
}
cont_reference <- reference_predictions(cont, gaussian, "identity")
binary_reference <- reference_predictions(binary, binomial, "logit")
cont_serial <- run_loo(model_formula, cont, gaussian, "identity", workers = 1L)
binary_serial <- run_loo(model_formula, binary, binomial, "logit", workers = 1L)
stopifnot(
  isTRUE(all.equal(unname(cont_result$predicted), cont_reference)),
  isTRUE(all.equal(unname(binary_result$predicted), binary_reference)),
  isTRUE(all.equal(cont_result, cont_serial)),
  isTRUE(all.equal(binary_result, binary_serial)),
  isTRUE(all.equal(binary_result$mae, mean(abs(binary_reference - binary$Y)))),
  isTRUE(all.equal(binary_result$rmse,
                   sqrt(mean((binary_reference - binary$Y)^2)))),
  all(binary_result$predicted >= 0 & binary_result$predicted <= 1)
)
cat("Verification passed: independent refits, metrics and default/serial agreement.\n")
