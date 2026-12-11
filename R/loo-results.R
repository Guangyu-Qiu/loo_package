#' Methods for leave-one-out results
#'
#' `print()` and `summary()` display the sampled classification error rate
#' for binary outcomes, or MAE and RMSE for other outcomes. For binary
#' outcomes, `plot()` shows observed outcomes minus predicted probabilities.
#' For other outcomes, it shows predicted minus observed values.
#'
#' @param x,object A `loo_results` object from [run_loo()].
#' @param ... Extra arguments to [graphics::hist()] for `plot()`. Reserved
#'   for other methods.
#' @param bins Suggested number of histogram bins.
#' @param type Use `"full"` for the full-data model or `"loo"` for the
#'   matrix of leave-one-out coefficients, in input row order.
#' @param complete Whether to include aliased coefficients, as in
#'   [stats::vcov()]. Rank-deficient fits are rejected by [run_loo()].
#' @details `confint()` uses the default Wald method with the full-data
#'   coefficients and covariance. These intervals describe model parameters,
#'   not leave-one-out performance.
#' @return `print()` invisibly returns its input. `summary()` invisibly
#'   returns the model settings and the displayed metrics. `plot()` returns
#'   a histogram invisibly. `coef()` returns a coefficient vector or matrix.
#'   `vcov()` returns the full-data model's covariance matrix.
#' @name loo_results
#' @export
print.loo_results <- function(x, ...) {
  cat("Leave-one-out prediction metrics\n")
  if (!is.null(x$error_rate)) {
    cat(sprintf("Sampled classification error rate: %.2f%%\n", 100 * x$error_rate))
  } else {
    cat(sprintf("MAE: %.6f\nRMSE: %.6f\n", x$mae, x$rmse))
  }
  invisible(x)
}

#' @rdname loo_results
#' @export
summary.loo_results <- function(object, ...) {
  cat("Formula:", paste(deparse(object$formula), collapse = " "), "\n")
  cat("Data:", object$nrow, "rows and", object$ncol, "columns\n")
  cat("Family:", object$family$family, "| Link:", object$family$link, "\n")
  print(object)
  fields <- c("formula", "nrow", "ncol", "family")
  metrics <- if (is.null(object$error_rate)) c("mae", "rmse") else "error_rate"
  invisible(object[c(fields, metrics)])
}

#' @rdname loo_results
#' @export
plot.loo_results <- function(x, bins = 10L, ...) {
  errors <- if (is.null(x$sampled)) x$bias else x$observed - x$predicted
  label <- if (is.null(x$sampled)) "Predicted - observed" else "Observed outcome - predicted probability"
  invisible(graphics::hist(errors, breaks = bins, main = "LOO prediction errors",
                           xlab = label, ...))
}

#' @rdname loo_results
#' @importFrom stats coef
#' @export
coef.loo_results <- function(object, type = c("full", "loo"), ...) {
  if (match.arg(type) == "loo") object$coefficients else stats::coef(object$full_fit)
}

#' @rdname loo_results
#' @importFrom stats vcov
#' @export
vcov.loo_results <- function(object, complete = TRUE, ...) {
  stats::vcov(object$full_fit, complete = complete, ...)
}

new_loo_results <- function(formula, ncol, full_fit, observed, predicted,
                            coefficients, sampled, fold_warnings) {
  n <- length(observed)
  if (length(predicted) != n || !is.matrix(coefficients) ||
      nrow(coefficients) != n || length(fold_warnings) != n ||
      (!is.null(sampled) && length(sampled) != n)) {
    stop("LOO results must have one prediction, coefficient row, and warning entry per observation.",
         call. = FALSE)
  }
  errors <- if (is.null(sampled)) predicted - observed else sampled - observed
  metrics <- if (is.null(sampled)) {
    list(error_rate = NULL, mae = mean(abs(errors)), rmse = sqrt(mean(errors^2)))
  } else {
    list(error_rate = mean(sampled != observed))
  }
  structure(c(list(
    formula = formula, family = stats::family(full_fit), nrow = n, ncol = ncol,
    full_fit = full_fit, coefficients = coefficients,
    observed = observed, predicted = predicted, sampled = sampled, bias = errors,
    warnings = list(full = full_fit$loo_warnings, folds = fold_warnings)
  ), metrics), class = "loo_results")
}
