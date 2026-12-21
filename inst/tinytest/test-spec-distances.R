# distances-specific behavior

# -- filtration constraints ----------------------------------------------------

# TODO: Check for argument name, incidental phrasing.
expect_error(
  PersistenceDistances(filtration = "alpha"),
  "must be one of"
)
# TODO: Check for argument name, incidental phrasing.
expect_error(
  PersistenceDistances(filtration = "unrecognized"),
  "must be one of"
)

# -- successful specification & computation ------------------------------------

if (requireNamespace("ripserr", quietly = TRUE) &&
    requireNamespace("phutil", quietly = TRUE)) {
  data <- eurodist
  spec <- PersistenceDistances(
    filtration = "vietoris_rips",
    engine = "ripserr",
    max_dimension = 1,
    max_value = 2000
  )
  out <- compute_persistence(spec, data)
  expect_inherits(out, "persistence")
}

if (requireNamespace("TDA", quietly = TRUE)) {
  spec <- PersistenceDistances(
    filtration = "vietoris_rips",
    engine = "TDA",
    library = "Dionysus",
    max_dimension = 1,
    max_value = 2000
  )
  out <- compute_persistence(spec, eurodist)
  expect_inherits(out, "persistence")
}
