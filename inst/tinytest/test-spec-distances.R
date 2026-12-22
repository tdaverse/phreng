# distances-specific behavior

# -- filtration constraints ----------------------------------------------------

expect_error(
  PersistenceDistances(filtration = "alpha"),
  "filtration"
)
expect_error(
  PersistenceDistances(filtration = "alpha", engine = "TDA"),
  "filtration"
)
expect_error(
  PersistenceDistances(filtration = "unrecognized"),
  "filtration"
)
expect_error(
  PersistenceDistances(filtration = "unrecognized", "ripserr"),
  "filtration"
)

# -- agglomeration -------------------------------------------------------------

expect_error(
  PersistenceDistances(agglomeration = "unrecognized"),
  "agglomeration"
)

# -- successful specification & computation ------------------------------------

if (requireNamespace("phutil", quietly = TRUE)) {
  spec <- PersistenceDistances(
    filtration = "hierarchical_cluster",
    engine = "hclust",
    agglomeration = "single"
  )
  out <- compute_persistence(spec, eurodist)
  expect_inherits(out, "persistence")
}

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
