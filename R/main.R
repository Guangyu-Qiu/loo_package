# ---- fit-function ----
# Input: formula, training data, family function and link.
# Output: fit_fun(), returning a named coefficient vector.
#' Fit a GLM and retain only its named coefficient vector.
#' @param formula A model formula with a single numeric response.
#' @param data A data frame containing the formula variables.
#' @param family A GLM family function, for example gaussian or binomial.
#' @param link A character string naming the link.
#' @return A named numeric coefficient vector.
fit_fun <- function(formula, data, family = gaussian, link = "identity") {
  if (!is.function(family)) {
    stop("family must be a function, such as gaussian or binomial.")
  }
  if (!is.character(link) || length(link) != 1L || is.na(link)) {
    stop("link must be one string, such as 'identity' or 'logit'.")
  }

  mf <- stats::model.frame(formula, data = data, na.action = stats::na.fail)
  X <- stats::model.matrix(attr(mf, "terms"), data = mf)
  y <- stats::model.response(mf)
  if (!is.numeric(y) || !is.null(dim(y))) {
    stop("Use a single numeric response (0/1 for the binary example).")
  }
  if (any(!is.finite(X)) || any(!is.finite(y))) {
    stop("Model variables must be finite and contain no missing values.")
  }

  fit <- stats::glm.fit(x = X, y = y, family = family(link = link))
  if (!isTRUE(fit$converged)) {
    stop("The GLM did not converge. Inspect the data and model specification.")
  }
  if (fit$rank < ncol(X) || any(!is.finite(fit$coefficients))) {
    stop("The model has coefficients that cannot be estimated uniquely.")
  }
  fit$coefficients
}

# ---- predictions-and-s3 ----
# Input: omitted-row coefficients, original data and model settings.
# Output: predict_fun() and S3 print, summary and plot methods.
#' Make row-wise LOO predictions and assemble a result object.
#' @param beta Matrix whose ith row contains coefficients fitted without row i.
#' @param dat The original data frame, in its original row order.
#' @param formula The formula used in every fit.
#' @param family The family function used in every fit.
#' @param link The link string used in every fit.
#' @return An object of class loo_results.
predict_fun <- function(beta, dat, formula, family = gaussian,
                        link = "identity") {
  mf <- stats::model.frame(formula, data = dat, na.action = stats::na.fail)
  X <- stats::model.matrix(attr(mf, "terms"), data = mf)
  y <- stats::model.response(mf)

  if (!is.matrix(beta) || nrow(beta) != nrow(X) ||
      ncol(beta) != ncol(X) ||
      !setequal(colnames(beta), colnames(X))) {
    stop("beta must have one row per observation and matching model columns.")
  }
  beta <- beta[, colnames(X), drop = FALSE]
  family_spec <- family(link = link)
  eta <- rowSums(X * beta)
  pred <- family_spec$linkinv(eta)
  if (any(!is.finite(pred))) {
    stop("The model produced non-finite predictions.")
  }
  bias <- pred - y

  results <- list(
    formula = formula,
    family = family_spec,
    nrow = nrow(dat),
    ncol = ncol(dat),
    coefficients = beta,
    observed = y,
    predicted = pred,
    bias = bias,
    mae = mean(abs(bias)),
    rmse = sqrt(mean(bias^2))
  )
  class(results) <- "loo_results"
  results
}

#' @param x A loo_results object.
#' @param ... Additional method arguments.
#' @return The input object, invisibly.
print.loo_results <- function(x, ...) {
  cat("Leave-one-out prediction metrics\n")
  cat(sprintf("MAE:  %.6f\nRMSE: %.6f\n", x$mae, x$rmse))
  invisible(x)
}

#' @param object A loo_results object.
#' @param ... Additional method arguments.
#' @return The input object, invisibly, after displaying its summary.
summary.loo_results <- function(object, ...) {
  cat("Formula:", paste(deparse(object$formula), collapse = " "), "\n")
  cat("Data:", object$nrow, "rows and", object$ncol, "columns\n")
  cat("Family:", object$family$family,
      "| Link:", object$family$link, "\n")
  print(object)
  invisible(object)
}

# R already provides the plot() generic for S3 dispatch.
#' @param x A loo_results object.
#' @param bins Number of histogram bins.
#' @param ... Reserved for additional arguments.
#' @return A ggplot histogram of predicted minus observed errors.
plot.loo_results <- function(x, bins = 10L, ...) {
  ggplot2::ggplot(data.frame(bias = x$bias), ggplot2::aes(x = bias)) +
    ggplot2::geom_histogram(bins = bins, color = "white", fill = "steelblue") +
    ggplot2::labs(
      title = "LOO prediction errors",
      x = "Predicted - observed", y = "Count"
    ) +
    ggplot2::theme_minimal()
}

# ---- run-loo ----
# Input: formula, full data, family, link and worker count.
# Output: run_loo(), returning predictions, errors, MAE and RMSE.
#' Run one-row-at-a-time LOO validation.
#' @param formula A model formula.
#' @param data The complete data frame.
#' @param family A family function, for example gaussian or binomial.
#' @param link A link string.
#' @param workers Number of workers. The default 1 runs serially.
#' @return An object of class loo_results.
run_loo <- function(formula, data, family = gaussian, link = "identity",
                    workers = 1L) {
  if (!is.data.frame(data) || nrow(data) < 3L) {
    stop("data must be a data frame with at least three rows.")
  }
  if (!is.numeric(workers) || length(workers) != 1L ||
      !is.finite(workers) || workers < 1 || workers != floor(workers)) {
    stop("workers must be a positive integer.")
  }

  indices <- seq_len(nrow(data))
  if (workers == 1L) {
    res <- lapply(indices, function(i) {
      fit_fun(formula, data[-i, , drop = FALSE], family, link)
    })
  } else {
    cl <- parallel::makePSOCKcluster(as.integer(workers))
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterExport(
      cl, c("fit_fun", "formula", "data", "family", "link"),
      envir = environment()
    )
    res <- parallel::parLapplyLB(cl, indices, function(i) {
      fit_fun(formula, data[-i, , drop = FALSE], family, link)
    })
  }

  # Avoid silently combining coefficient vectors with different model columns.
  same_columns <- vapply(res, function(b) {
    identical(names(b), names(res[[1L]]))
  }, logical(1))
  if (!all(same_columns)) {
    stop("The model columns changed between LOO fits.")
  }
  beta <- do.call(rbind, res)
  predict_fun(beta, data, formula, family, link)
}

