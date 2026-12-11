#' Simulate a dataset with independent columns
#'
#' @param n A positive integer giving the number of rows.
#' @param specs A list with one specification per column. Each specification
#'   has a character `name`, a character `type`, and a named list `params`.
#'   Supported types and their required parameters are `"norm"` (mean, sd),
#'   `"unif"` (min, max), `"pois"` (lambda), `"bernoulli"` (prob), and
#'   `"binom"` (size, prob). Bernoulli is binomial with size fixed at one.
#' @return A data frame with `n` rows and columns in specification order.
#' @details Each parameter must be a single finite number. Use `set.seed()`
#'   before calling this function to reproduce the draws.
#' @examples
#' set.seed(648)
#' sim_data(50, list(
#'   list(name = "age", type = "norm", params = list(mean = 50, sd = 8)),
#'   list(name = "events", type = "pois", params = list(lambda = 3)),
#'   list(name = "treated", type = "bernoulli", params = list(prob = 0.3))
#' ))
#' @export
sim_data <- function(n, specs) {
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
  as.data.frame(columns, check.names = FALSE)
}
