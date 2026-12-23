# coordinates-specific behavior

# -- `distance_metric` ---------------------------------------------------------

for (metric in c(
  "euclidean", "maximum", "manhattan", "canberra", "binary", "minkowski"
)) {
  spec <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    distance_metric = metric
  )
  expect_equal(spec@distance_metric, metric)
}

expect_error(
  PersistenceCoordinates(distance_metric = "unrecognized"),
  "must be one of"
)
expect_error(
  PersistenceCoordinates(distance_metric = c("euclidean", "manhattan")),
  "must be one of"
)

# -- validator constraints -----------------------------------------------------

expect_error(
  PersistenceCoordinates(filtration = "alpha", engine = "ripserr"),
  "TDA"
)
expect_error(
  PersistenceCoordinates(filtration = "alpha", max_value = 1),
  "max_value"
)
expect_error(
  PersistenceCoordinates(filtration = "alpha", distance_metric = "manhattan"),
  "euclidean"
)

# -- successful specification & computation ------------------------------------

coords <- matrix(
  c(0, 0, 1, 0, 0, 1, 1, 1),
  ncol = 2,
  byrow = TRUE
)

if (requireNamespace("phutil", quietly = TRUE)) {
  spec <- PersistenceCoordinates(
    filtration = "hierarchical_cluster",
    engine = "hclust",
    distance_metric = "manhattan",
    engine_args = list(method = "single")
  )
  out <- compute_persistence(spec, coords)
  expect_inherits(out, "persistence")
  expect_equal(attr(out, "phreng_call")$method, "single")
}

if (requireNamespace("ripserr", quietly = TRUE)) {
  spec <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    engine = "ripserr",
    max_dimension = 1,
    max_value = 3
  )
  out <- compute_persistence(spec, coords)
  expect_inherits(out, "persistence")

  # non-euclidean metric
  spec <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    engine = "ripserr",
    distance_metric = "manhattan",
    max_dimension = 1,
    max_value = 3
  )
  out <- compute_persistence(spec, coords)
  expect_inherits(out, "persistence")
}

if (requireNamespace("TDA", quietly = TRUE)) {
  spec <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    engine = "TDA",
    max_dimension = 1,
    max_value = 3
  )
  out <- compute_persistence(spec, coords)
  expect_inherits(out, "persistence")

  spec <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    engine = "TDA",
    distance_metric = "manhattan",
    max_dimension = 1,
    max_value = 3
  )
  out <- compute_persistence(spec, coords)
  expect_inherits(out, "persistence")
}
