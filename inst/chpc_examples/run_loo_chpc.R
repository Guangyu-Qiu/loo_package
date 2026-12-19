# Run one array task, or summarize a completed array with:
# Rscript run_loo_chpc.R --summarize loo_results_JOBID
args <- commandArgs(trailingOnly = TRUE)

escape_html <- function(x) {
  x <- gsub('&', '&amp;', x, fixed = TRUE)
  x <- gsub('<', '&lt;', x, fixed = TRUE)
  gsub('>', '&gt;', x, fixed = TRUE)
}

scenario_model <- function(normal_sd, outcome) {
  specs <- c(lapply(1:5, function(i) list(name=paste0('x', i), type='norm',
                     params=list(mean=0, sd=normal_sd))),
             list(list(name='x6', type='pois', params=list(lambda=3)),
                  list(name='x7', type='pois', params=list(lambda=3)),
                  list(name='x8', type='bernoulli', params=list(prob=0.3)),
                  list(name='x9', type='unif', params=list(min=0, max=1)),
                  list(name='x10', type='unif', params=list(min=0, max=1))))
  list(specs = specs,
       beta = c(0.25, -0.2, 0.15, -0.1, 0.1, 0.04, -0.04, 0.2, -0.2, 0.1),
       intercept = c(continuous = 1, count = 0.3, binary = -0.5)[[outcome]])
}

theoretical_binary_error <- function(eta, noise_sd) {
  p <- stats::plogis(eta)
  if (noise_sd > 0) {
    # Average over noise that the prediction model cannot observe.
    p <- vapply(eta, function(value) {
      stats::integrate(function(z) stats::plogis(value + noise_sd * z) *
                         stats::dnorm(z), -Inf, Inf, rel.tol = 1e-8)$value
    }, numeric(1))
  }
  mean(2 * p * (1 - p))
}

if (length(args) && args[1] == '--summarize') {
  if (length(args) != 2L || !dir.exists(args[2])) {
    stop('Use: Rscript run_loo_chpc.R --summarize loo_results_JOBID')
  }
  output_dir <- args[2]
  grid <- expand.grid(outcome = c('continuous', 'count', 'binary'),
                      predictor_level = 1:3, noise_level = 1:3,
                      stringsAsFactors = FALSE)
  grid$scenario <- (grid$predictor_level - 1L) * 3L + grid$noise_level
  ids <- paste0(grid$outcome, '_s', grid$scenario)
  files <- file.path(output_dir, paste0('loo_metrics_', ids, '.csv'))
  missing <- files[!file.exists(files)]
  if (length(missing)) stop('Missing scenario results: ', paste(missing, collapse = ', '))
  results <- do.call(rbind, lapply(files, utils::read.csv))
  if (anyDuplicated(paste(results$outcome, results$scenario)) ||
      !all(results$outcome == grid$outcome & results$scenario == grid$scenario) ||
      length(unique(results$n)) != 1L) stop('Scenario results are inconsistent.')
  results <- results[order(match(results$outcome, c('continuous','count','binary')),
                           results$scenario), ]
  results$theoretical_error_rate <- NA_real_
  for (sd in unique(results$normal_sd[results$outcome == 'binary'])) {
    rows <- which(results$outcome == 'binary' & results$normal_sd == sd)
    model <- scenario_model(sd, 'binary')
    set.seed(648)
    predictors <- looglm::sim_data(results$n[rows[1]], model$specs)
    eta <- model$intercept + drop(as.matrix(predictors) %*% model$beta)
    results$theoretical_error_rate[rows] <- vapply(
      results$noise_sd[rows], function(noise) theoretical_binary_error(eta, noise),
      numeric(1)
    )
  }
  utils::write.csv(results, file.path(output_dir, 'loo_scenario_comparison.csv'), row.names = FALSE)
  shown <- results[results$predictor_level == 1L, ]
  html <- c('<!doctype html><html lang="en"><meta charset="utf-8">',
            '<title>LOO noise comparison</title>',
            '<body style="max-width:70rem;margin:3rem auto;font:16px system-ui">',
            '<h1>LOO noise comparison</h1>',
            '<p>Normal predictor SD is fixed at 1. Noise enters the outcome for Gaussian models and the linear predictor for count and binary models.</p>',
            '<p>Let <em>p</em> be each person&#39;s true event probability after averaging over unobserved noise.</p>',
            '<p><strong>Theoretical error = average of 2 &times; p &times; (1 &minus; p)</strong>. This averages the chance that two independent 0/1 draws from the same probability differ.</p>')
  for (outcome in c('continuous', 'count', 'binary')) {
    rows <- shown[shown$outcome == outcome, ]
    table <- if (outcome == 'binary') {
      data.frame('Noise SD' = rows$noise_sd,
                 'LOO error' = sprintf('%.2f%%', 100 * rows$error_rate),
                 'Theoretical error' = sprintf('%.2f%%', 100 * rows$theoretical_error_rate),
                 check.names = FALSE)
    } else {
      data.frame('Noise SD' = rows$noise_sd, MAE = round(rows$mae, 3),
                 RMSE = round(rows$rmse, 3), check.names = FALSE)
    }
    out <- utils::capture.output(print(table, row.names = FALSE))
    html <- c(html, paste0('<h2>', escape_html(outcome), '</h2>'), '<pre>', escape_html(out), '</pre>')
  }
  reference_ids <- paste0(shown$outcome[shown$scenario == 1L], '_s1')
  links <- paste0('<li><a href="loo_summary_', reference_ids, '.html">', reference_ids, '</a></li>')
  writeLines(c(html, '<h2>Scenario diagnostics</h2><ul>', links, '</ul></body></html>'),
             file.path(output_dir, 'loo_scenario_comparison.html'))
  print(results, row.names = FALSE)
} else {
  library(looglm)
  task_id <- suppressWarnings(as.integer(Sys.getenv('SLURM_ARRAY_TASK_ID', '1')))
  cpus <- suppressWarnings(as.integer(Sys.getenv('SLURM_CPUS_PER_TASK', '1')))
  n <- suppressWarnings(as.integer(Sys.getenv('LOO_N', '10000')))
  if (is.na(task_id) || !task_id %in% 1:27) stop('Array task must be 1 through 27.')
  if (is.na(cpus) || cpus < 1L) stop('SLURM_CPUS_PER_TASK must be positive.')
  if (is.na(n) || n < 30L) stop('LOO_N must be at least 30.')
  workers <- max(1L, cpus - 1L)
  job_id <- Sys.getenv('SLURM_ARRAY_JOB_ID', 'local')
  if (!grepl('^[A-Za-z0-9_-]+$', job_id)) stop('Invalid SLURM_ARRAY_JOB_ID.')
  output_dir <- paste0('loo_results_', job_id)
  dir.create(output_dir, showWarnings = FALSE)
  if (!dir.exists(output_dir)) stop('Cannot create output directory: ', output_dir)

  outcome <- c('continuous', 'count', 'binary')[(task_id - 1L) %/% 9L + 1L]
  scenario <- (task_id - 1L) %% 9L + 1L
  predictor_level <- (scenario - 1L) %/% 3L + 1L
  noise_level <- (scenario - 1L) %% 3L + 1L
  normal_sd <- c(1, 1.5, 2)[predictor_level]
  noise_sd <- if (outcome == 'continuous') c(0.5, 1, 2)[noise_level] else c(0, 0.5, 1)[noise_level]

  set.seed(648)
  model <- scenario_model(normal_sd, outcome)
  family <- c(continuous = "gaussian", count = "poisson", binary = "binomial")[[outcome]]
  outcome_type <- if (outcome == "continuous") "cont" else outcome
  dat <- sim_data(n, model$specs, outcome = outcome_type, beta = model$beta,
                  intercept = model$intercept, noise_sd = noise_sd)
  elapsed <- system.time(result <- run_loo(y ~ ., dat, family=family, workers=workers))[["elapsed"]]
  id <- sprintf('%s_s%d', outcome, scenario)
  report <- utils::capture.output(summary(result))
  cat(sprintf('%s | n=%d | %d workers | %.2f seconds\n', id, n, workers, elapsed))
  writeLines(report)
  metrics <- data.frame(outcome=outcome, scenario=scenario,
                        predictor_level=predictor_level, noise_level=noise_level,
                        n=n, normal_sd=normal_sd, poisson_lambda=3, noise_sd=noise_sd,
                        noise_type=if (outcome=='continuous') 'outcome' else 'linear predictor',
                        workers=workers, elapsed_seconds=elapsed,
                        mae=if (is.null(result$mae)) NA_real_ else result$mae,
                        rmse=if (is.null(result$rmse)) NA_real_ else result$rmse,
                        error_rate=if (is.null(result$error_rate)) NA_real_ else result$error_rate)
  utils::write.csv(metrics, file.path(output_dir, paste0('loo_metrics_', id, '.csv')), row.names=FALSE)
  image_file <- paste0('loo_diagnostic_', id, '.png')
  grDevices::png(file.path(output_dir, image_file), width=1000, height=650, res=120)
  plot(result)
  grDevices::dev.off()
  writeLines(c('<!doctype html><html lang="en"><meta charset="utf-8">',
    '<title>LOO scenario</title><body style="max-width:54rem;margin:3rem auto;font:18px system-ui">',
    paste0('<h1>', escape_html(id), '</h1>'),
    paste0('<p>n = ', n, '; normal predictor SD = ', normal_sd, '; noise SD = ', noise_sd,
           if (outcome == 'continuous') ' on outcome' else ' on linear predictor',
           '; elapsed = ', round(elapsed, 2), ' seconds</p>'),
    '<pre>', escape_html(report), '</pre>',
    paste0('<img src="', image_file, '" alt="LOO prediction errors" style="max-width:100%">'),
    '</body></html>'), file.path(output_dir, paste0('loo_summary_', id, '.html')))
}
