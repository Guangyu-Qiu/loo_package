#' Run leave-one-out validation for a GLM
#'
#' Each input row is predicted by a model fitted on all other rows.
#' @param formula A model formula with a single numeric response.
#' @param data A complete data frame with at least three rows.
#' @param family A GLM family function or family object.
#' @param link A link name when supplying a family function. The default
#'   `NULL` uses the family's default link.
#' @param workers Number of R workers. One runs serially.
#' @param weights Optional finite nonnegative numeric fitting weights in data
#'   row order. Prediction metrics give each row equal weight.
#' @param offset Optional finite numeric offset in data row order. This is
#'   added to any offset specified in the formula.
#' @return A `loo_results` object. `observed` and `predicted` are in input row
#'   order, and `coefficients` contains one row per leave-one-out fit.
#'   For binomial models with numeric 0/1 outcomes, `predicted` contains
#'   probabilities and `sampled` contains one Bernoulli draw per probability.
#'   `error_rate`, `mae`, and `rmse` then score the sampled labels. For other
#'   families, `mae` and `rmse` score the response-scale predictions.
#' @details Binomial fits consume random numbers after all folds finish.
#'   Use `set.seed()` to reproduce the sampled labels. Each fold uses a
#'   separate fit and the model must be estimable in every training set.
#' @examples
#' result <- run_loo(mpg ~ wt, datasets::mtcars)
#' print(result)
#' @export
run_loo <- function(formula, data, family = stats::gaussian, link = NULL,
                    workers = 1L, weights = NULL, offset = NULL) {
  if (!inherits(formula, "formula") || length(formula) != 3L) {
    stop("formula must be a two-sided model formula.", call. = FALSE)
  }
  if (!is.data.frame(data) || nrow(data) < 3L) {
    stop("data must be a data frame with at least three rows.", call. = FALSE)
  }
  if (!is.numeric(workers) || length(workers) != 1L ||
      !is.finite(workers) || workers < 1 || workers != floor(workers) ||
      workers > .Machine$integer.max) {
    stop("workers must be a positive integer.", call. = FALSE)
  }
  if (!is.null(link) &&
      (!is.character(link) || length(link) != 1L || is.na(link))) {
    stop("link must be NULL or one link name.", call. = FALSE)
  }
  if (is.function(family)) {
    family <- if (is.null(link)) family() else family(link = link)
  } else if (!is.null(link)) {
    stop("Specify the link inside the family object.", call. = FALSE)
  }
  if (!inherits(family, "family")) {
    stop("family must be a GLM family function or family object.", call. = FALSE)
  }

  n <- nrow(data)
  if (!is.null(weights) &&
      (!is.numeric(weights) || !is.null(dim(weights)) || length(weights) != n ||
       any(!is.finite(weights)) || any(weights < 0) || !any(weights > 0))) {
    stop("weights must contain one finite nonnegative value per row and at least one positive value.",
         call. = FALSE)
  }
  offset_name <- NULL
  if (!is.null(offset)) {
    if (!is.numeric(offset) || !is.null(dim(offset)) || length(offset) != n ||
        any(!is.finite(offset))) {
      stop("offset must contain one finite numeric value per row.", call. = FALSE)
    }
    # Expand formula dots before adding the offset column to the fit data.
    # Otherwise a formula such as y ~ . would use it as an ordinary predictor.
    fit_formula <- stats::formula(stats::terms(formula, data = data))
    offset_name <- utils::tail(make.unique(c(names(data), all.vars(formula),
                                             ".looglm_offset")), 1L)
    data[[offset_name]] <- offset
  } else {
    fit_formula <- formula
  }

  full_fit <- fit_loo_row(NULL, fit_formula, data, family, weights, offset_name)
  observed <- stats::model.response(stats::model.frame(full_fit))
  if (!is.numeric(observed) || !is.null(dim(observed)) ||
      any(!is.finite(observed))) {
    stop("The response must be a single finite numeric vector.", call. = FALSE)
  }
  is_binary <- family$family %in% c("binomial", "quasibinomial")
  if (is_binary && any(!observed %in% c(0, 1))) {
    stop("Binomial outcomes must be coded as numeric 0 or 1.", call. = FALSE)
  }

  rows <- seq_len(n)
  if (workers == 1L) {
    folds <- lapply(rows, fit_loo_row, formula = fit_formula, data = data,
                    family = family, weights = weights, offset_name = offset_name)
  } else {
    cl <- parallel::makePSOCKcluster(as.integer(workers))
    on.exit(parallel::stopCluster(cl), add = TRUE)
    folds <- parallel::parLapplyLB(
      cl, rows, fit_loo_row, formula = fit_formula, data = data,
      family = family, weights = weights, offset_name = offset_name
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
  sampled <- if (is_binary) stats::rbinom(n, size = 1, prob = predicted)
  new_loo_results(formula, ncol(data) - length(offset_name), full_fit, observed,
                  predicted, coefficients, sampled,
                  lapply(folds, function(fold) fold$warnings))
}

# Use the same fit path for the full model and each holdout. Keep the offset
# argument as a column name in the fit call so predict() finds it in newdata.
fit_loo_row <- function(i, formula, data, family, weights, offset_name) {
  full <- is.null(i)
  label <- if (full) "Full-data model" else sprintf("LOO row %d", i)
  training <- if (full) data else data[-i, , drop = FALSE]
  args <- list(formula = formula, data = training, family = family,
               na.action = stats::na.fail, singular.ok = FALSE)
  if (!is.null(weights)) {
    args$weights <- if (full) weights else weights[-i]
  }
  if (!is.null(offset_name)) {
    args$offset <- as.name(offset_name)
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
