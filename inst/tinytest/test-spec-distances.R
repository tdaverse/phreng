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

# -- successful specification & computation ------------------------------------

if (requireNamespace("phutil", quietly = TRUE)) {
  spec <- PersistenceDistances(
    filtration = "hierarchical_cluster",
    engine = "hclust",
    engine_args = list(method = "single")
  )
  out <- compute_persistence(spec, eurodist)
  expect_inherits(out, "persistence")
  expect_equal(attr(out, "phreng_call")$method, "single")

  spec <- PersistenceDistances(
    filtration = "hierarchical_cluster",
    engine = "hclust"
  )
  out <- compute_persistence(spec, eurodist)
  expect_inherits(out, "persistence")
  expect_null(attr(out, "phreng_call")$method)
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
    engine_args = list(library = "Dionysus"),
    max_dimension = 1,
    max_value = 2000
  )
  out <- compute_persistence(spec, eurodist)
  expect_inherits(out, "persistence")
}
