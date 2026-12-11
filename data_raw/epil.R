# Run from the package root to regenerate the dataset.
if (!requireNamespace("MASS", quietly = TRUE) ||
    utils::packageVersion("MASS") < "7.3-65") {
  stop("Regenerating epil requires MASS 7.3-65 or later.")
}

epil <- stats::aggregate(
  y ~ subject + trt + base + age, data = MASS::epil, FUN = sum
)
save(epil, file = "data/epil.rda", compress = "xz")
