#' Run leave-one-out validation for a GLM
#'
#' Each input row is predicted by a model fitted on all other rows.
#' @param formula A two-sided formula, with one numeric outcome on the left
#'   of `~` and predictors on the right, for example `y ~ x1 + x2`.
#'   An intercept is included by default. Use `0 +` to omit it, `.` for
#'   remaining data columns, and `offset(log(exposure))` for an offset.
#' @param data A data frame with at least three rows. Variables used in the
#'   formula must not have missing values. Unused columns may contain missing
#'   values.
#' @param family One of `"gaussian"`, `"binomial"`, or `"poisson"`.
#'   Binomial outcomes must be numeric 0 or 1; Poisson outcomes must be
#'   nonnegative counts.
#' @param link A link name supported by the chosen family, or `NULL` to use
#'   its default. Gaussian: `"identity"` (default), `"log"`, `"inverse"`;
#'   binomial: `"logit"` (default), `"probit"`, `"cauchit"`, `"log"`,
#'   `"identity"`, `"cloglog"`; Poisson: `"log"` (default), `"identity"`,
#'   `"sqrt"`.
#' @param workers Number of R workers. One runs serially.
#' @param weights Optional finite nonnegative numeric fitting weights in data
#'   row order. Prediction metrics give each row equal weight.
#' @return A `loo_results` object. `observed` and `predicted` are in input row
#'   order, and `coefficients` contains one row per leave-one-out fit.
#'   For binomial models with numeric 0/1 outcomes, `predicted` contains
#'   probabilities and `sampled` contains one Bernoulli draw.
#'   For binary outcomes, `error_rate` is the proportion of sampled labels
#'   that differ from the observed outcomes. For other outcomes, `mae` and
#'   `rmse` measure the difference between predicted and observed values.
#' @details For binary outcomes, a 0 or 1 is randomly drawn from each LOO predicted probability.
#'   Use `set.seed()` before `run_loo()` to reproduce the draws. Each fold uses a
#'   separate fit and the model must be estimable in every training set.
#' @examples
#' result <- run_loo(carb ~ wt + hp + offset(log(disp)), datasets::mtcars,
#'                   family = "poisson", weights = 1 / cars$wt)
#' print(result)
#' @export
run_loo <- function(formula, data, family = "gaussian", link = NULL,
                    workers = 1L, weights = NULL) {
  if (!inherits(formula, "formula") || length(formula) != 3L) {
    stop("formula must be valid.", call. = FALSE)
  }
  if (!is.data.frame(data) || nrow(data) < 3L) {
    stop("data must be a data frame with at least three rows.", call. = FALSE)
  }
  if (!is.numeric(workers) || length(workers) != 1L ||
      !is.finite(workers) || workers < 1 || workers != floor(workers) ||
      workers > .Machine$integer.max) {
    stop("workers must be a positive integer.", call. = FALSE)
  }
  allowed_links <- list(
    gaussian = c("identity", "log", "inverse"),
    binomial = c("logit", "probit", "cauchit", "log", "identity", "cloglog"),
    poisson = c("log", "identity", "sqrt")
  )
  if (!is.character(family) || length(family) != 1L || is.na(family) ||
      !family %in% names(allowed_links)) {
    stop("family must be 'gaussian', 'binomial', or 'poisson'.", call. = FALSE)
  }
  if (!is.null(link) &&
      (!is.character(link) || length(link) != 1L || is.na(link) ||
       !link %in% allowed_links[[family]])) {
    stop(sprintf("For family '%s', link must be NULL or one of: %s.",
                 family, paste(allowed_links[[family]], collapse = ", ")),
         call. = FALSE)
  }
  family_fun <- switch(family, gaussian = stats::gaussian,
                       binomial = stats::binomial, poisson = stats::poisson)
  family <- if (is.null(link)) family_fun() else family_fun(link = link)

  n <- nrow(data)
  if (!is.null(weights) &&
      (!is.numeric(weights) || !is.null(dim(weights)) || length(weights) != n ||
       any(!is.finite(weights)) || any(weights < 0) || !any(weights > 0))) {
    stop("weights must contain one finite nonnegative value per row and at least one positive value.",
         call. = FALSE)
  }
  # we fit the full dataset once in case user want to see the coefficient estimates
  # or covariance structure
  full_fit <- fit_loo_row(NULL, formula, data, family, weights)
  observed <- stats::model.response(stats::model.frame(full_fit))
  if (!is.numeric(observed) || !is.null(dim(observed)) ||
      any(!is.finite(observed))) {
    stop("The response must be a single finite numeric vector.", call. = FALSE)
  }
  is_binary <- family$family == "binomial"
  if (is_binary && any(!observed %in% c(0, 1))) {
    stop("Binomial outcomes must be coded as numeric 0 or 1.", call. = FALSE)
  }

  rows <- seq_len(n)
  if (workers == 1L) {
    folds <- lapply(rows, fit_loo_row, formula = formula, data = data,
                    family = family, weights = weights)
  } else {
    cl <- parallel::makePSOCKcluster(as.integer(workers))
    on.exit(parallel::stopCluster(cl), add = TRUE)
    folds <- parallel::parLapplyLB(
      cl, rows, fit_loo_row, formula = formula, data = data,
      family = family, weights = weights
    )
  }

  coefficient_names <- names(stats::coef(full_fit))
  for (i in rows) {
    if (!identical(names(folds[[i]]$coefficients), coefficient_names)) {
      stop(sprintf("LOO row %d: model coefficient names changed.", i), call. = FALSE)
    }
  }
  predicted <- vapply(folds, function(fold) fold$predicted, numeric(1))
  coefficients <- do.call(rbind, lapply(folds, function(fold) fold$coefficients))
  # for binary outcome: Bernoulli sampling
  sampled <- if (is_binary) stats::rbinom(n, size = 1, prob = predicted)
  new_loo_results(formula, ncol(data), full_fit, observed,
                  predicted, coefficients, sampled,
                  lapply(folds, function(fold) fold$warnings))
}

# Use the same fit path for the full model and each holdout.
fit_loo_row <- function(i, formula, data, family, weights) {
  full <- is.null(i)
  label <- if (full) "Full-data model" else sprintf("LOO row %d", i)
  # leave this row out as training set
  training <- if (full) data else data[-i, , drop = FALSE]
  args <- list(formula = formula, data = training, family = family,
               na.action = stats::na.fail, singular.ok = FALSE)
  if (!is.null(weights)) {
    args$weights <- if (full) weights else weights[-i]
  }

  messages <- character()
  tryCatch(
    withCallingHandlers({
      fit <- do.call(stats::glm, args)
      coefficients <- stats::coef(fit)
      if (!isTRUE(fit$converged) || any(!is.finite(coefficients))) {
        stop("the model did not converge to finite coefficients.")
      }
      if (full) {
        fit$loo_warnings <- messages
        return(fit)
      }

      predicted <- as.numeric(stats::predict(
        fit, newdata = data[i, , drop = FALSE], type = "response"
      ))
      if (length(predicted) != 1L || !is.finite(predicted)) {
        stop("expected one finite prediction.")
      }
      list(predicted = predicted, coefficients = coefficients, warnings = messages)
    }, warning = function(w) {
      messages <<- c(messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    }),
    error = function(e) stop(paste0(label, ": ", conditionMessage(e)), call. = FALSE)
  )
}
