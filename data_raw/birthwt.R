# Run from the package root to regenerate the dataset.
data("birthwt", package = "MASS")
save(birthwt, file = "data/birthwt.rda", compress = "xz")
