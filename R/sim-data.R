#' Simulate predictors and an optional outcome
#'
#' @param n A positive integer giving the number of rows.
#' @param specs A list with one specification per predictor. Each specification
#'   has a character `name`, a character `type`, and a named list `params`.
#'   Supported types and their required parameters are `"norm"` (mean, sd),
#'   `"unif"` (min, max), `"pois"` (lambda), `"bernoulli"` (prob), and
#'   `"binom"` (size, prob). Bernoulli is binomial with size fixed at one.
#' @param outcome Use `"cont"` for a continuous outcome, `"binary"` for a
#'   0/1 outcome, or `"count"` for counts. With `NULL`, return predictors only.
#' @param beta A numeric vector with one coefficient per predictor, in the
#'   order of `specs`. Required when `outcome` is set.
#' @param intercept The intercept, given separately from `beta`. Defaults to zero.
#' @param noise_sd Standard deviation of additional normal noise. The default
#'   is 1 for continuous outcomes and no additional noise for binary or count
#'   outcomes. For binary and count outcomes, noise enters before the inverse link.
#' @param offset Optional numeric vector of length `n` added to the linear
#'   predictor. For example, use log exposure for a count outcome.
#' @return A data frame with `n` rows and predictors in specification order.
#'   If requested, the outcome is added as the final column, `y`.
#' @details The continuous outcome is the linear predictor plus normal noise.
#'   Binary outcomes are drawn from a Bernoulli distribution with probability
#'   `plogis(eta)`, and counts from a Poisson distribution with mean `exp(eta)`,
#'   where `eta` is the linear predictor including any offset or extra noise.
#'   Use `set.seed()` before calling this function to reproduce the draws.
#' @examples
#' set.seed(648)
#' predictors <- list(
#'   list(name = "age", type = "norm", params = list(mean = 50, sd = 8)),
#'   list(name = "events", type = "pois", params = list(lambda = 3)),
#'   list(name = "treated", type = "bernoulli", params = list(prob = 0.3))
#' )
#' sim_data(50, predictors, outcome = "binary",
#'          beta = c(0.02, 0.1, -0.4), intercept = -1)
#' @export
sim_data <- function(n, specs, outcome = NULL, beta = NULL,
                     intercept = 0, noise_sd = NULL, offset = NULL) {
  is_number <- function(x) {
    is.numeric(x) && length(x) == 1L && is.null(dim(x)) && is.finite(x)
  }
  is_string <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
  }
  has_fields <- function(x, fields) {
    is.list(x) && length(x) == length(fields) && setequal(names(x), fields)
  }
  if (!is_number(n) || n < 1 || n > .Machine$integer.max || n != floor(n)) {
    stop("n must be a positive integer.", call. = FALSE)
  }
  if (!is.list(specs) || length(specs) == 0L || is.data.frame(specs)) {
    stop("specs must be a nonempty list of column specifications.", call. = FALSE)
  }
  if (!is.null(outcome)) {
    if (!is_string(outcome) || !outcome %in% c("cont", "binary", "count")) {
      stop('outcome must be "cont", "binary", "count", or NULL.', call. = FALSE)
    }
    if (!is.numeric(beta) || !is.null(dim(beta)) ||
        length(beta) != length(specs) || any(!is.finite(beta))) {
      stop(sprintf("beta must have %d finite numeric coefficients, one per predictor.",
                   length(specs)), call. = FALSE)
    }
    if (!is_number(intercept)) {
      stop("intercept must be one finite number.", call. = FALSE)
    }
    if (!is.null(noise_sd) && (!is_number(noise_sd) || noise_sd < 0)) {
      stop("noise_sd must be one finite nonnegative number.", call. = FALSE)
    }
    if (!is.null(offset) &&
        (!is.numeric(offset) || !is.null(dim(offset)) ||
         length(offset) != n || any(!is.finite(offset)))) {
      stop("offset must have one finite numeric value per row.", call. = FALSE)
    }
  } else if (!is.null(beta) || !missing(intercept) ||
             !is.null(noise_sd) || !is.null(offset)) {
    stop("Specify outcome when providing outcome parameters.", call. = FALSE)
  }

  parameters <- list(norm = c("mean", "sd"), unif = c("min", "max"),
                     pois = "lambda", bernoulli = "prob",
                     binom = c("size", "prob"))
  column_names <- character(length(specs))
  for (i in seq_along(specs)) {
    spec <- specs[[i]]
    if (!has_fields(spec, c("name", "type", "params")) ||
        !is_string(spec$name) || !is_string(spec$type)) {
      stop(sprintf("specs[[%d]] must have a name, type, and params.", i),
           call. = FALSE)
    }
    column_names[i] <- spec$name
    required <- parameters[[spec$type]]
    if (is.null(required)) {
      stop(sprintf("Column '%s': type must be one of %s.", spec$name,
                   paste(names(parameters), collapse = ", ")), call. = FALSE)
    }
    p <- spec$params
    if (!has_fields(p, required) || !all(vapply(p, is_number, logical(1)))) {
      stop(sprintf("Column '%s': expected finite scalar parameters %s.",
                   spec$name, paste(required, collapse = ", ")), call. = FALSE)
    }
    problem <- switch(spec$type,
      norm = if (p$sd < 0) "sd must be nonnegative.",
      unif = if (p$min > p$max) "min must be at most max.",
      pois = if (p$lambda < 0) "lambda must be nonnegative.",
      binom = if (p$size < 0 || p$size != floor(p$size))
        "size must be a nonnegative integer."
    )
    if ("prob" %in% required && (p$prob < 0 || p$prob > 1)) {
      problem <- "prob must be between 0 and 1."
    }
    if (!is.null(problem)) {
      stop(sprintf("Column '%s': %s", spec$name, problem), call. = FALSE)
    }
  }
  if (anyDuplicated(column_names)) {
    stop("Column names must be unique.", call. = FALSE)
  }
  if (!is.null(outcome) && "y" %in% column_names) {
    stop('The name "y" is reserved for the outcome.', call. = FALSE)
  }

  columns <- lapply(specs, function(spec) {
    p <- spec$params
    switch(spec$type,
      norm = stats::rnorm(n, mean = p$mean, sd = p$sd),
      unif = stats::runif(n, min = p$min, max = p$max),
      pois = stats::rpois(n, lambda = p$lambda),
      bernoulli = stats::rbinom(n, size = 1, prob = p$prob),
      binom = stats::rbinom(n, size = p$size, prob = p$prob)
    )
  })
  names(columns) <- column_names
  data <- as.data.frame(columns, check.names = FALSE)
  if (is.null(outcome)) {
    return(data)
  }

  eta <- intercept + drop(as.matrix(data) %*% beta)
  if (!is.null(offset)) {
    eta <- eta + offset
  }
  if (is.null(noise_sd) && outcome == "cont") {
    noise_sd <- 1
  }
  if (!is.null(noise_sd)) {
    # Reuse the same underlying draws across scenarios, even at noise_sd = 0.
    eta <- eta + noise_sd * stats::rnorm(n)
  }
  if (any(!is.finite(eta))) {
    stop("The simulated linear predictor is not finite.", call. = FALSE)
  }
  data$y <- switch(outcome,
    cont = eta,
    binary = stats::rbinom(n, size = 1, prob = stats::plogis(eta)),
    count = {
      lambda <- exp(eta)
      if (any(!is.finite(lambda))) {
        stop("The simulated Poisson mean is not finite.", call. = FALSE)
      }
      stats::rpois(n, lambda = lambda)
    }
  )
  data
}
