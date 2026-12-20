spec <- PersistenceCoordinates(
  filtration = "vietoris_rips",
  engine = "ripserr",
  max_dimension = 1,
  max_value = 2
)

# constructor test
expect_inherits(spec, "phreng::PersistenceCoordinates")
expect_inherits(spec, "phreng::Persistence")
expect_equal(spec@filtration, "vietoris_rips")
expect_equal(spec@engine, "ripserr")
expect_equal(spec@max_dimension, 1)
expect_equal(spec@max_value, 2)
expect_equal(spec@distance_metric, "euclidean")

# default argument test
spec <- PersistenceCoordinates()

expect_inherits(spec, "phreng::PersistenceCoordinates")
expect_equal(spec@engine, "TDA")
expect_true(is.na(spec@library))
expect_equal(spec@max_dimension, 1)
expect_equal(spec@filtration, "alpha")
expect_true(is.na(spec@max_value))
expect_equal(spec@distance_metric, "euclidean")

# max_value test
spec <- PersistenceCoordinates(filtration = "vietoris_rips", max_value = 10)

expect_equal(spec@max_value, 10)

# max_value boundary test
spec <- PersistenceCoordinates(filtration = "vietoris_rips", max_value = 0)

expect_equal(spec@max_value, 0)

# max_dimension boundary test
spec <- PersistenceCoordinates(max_dimension = 0)

expect_equal(spec@max_dimension, 0)

expect_error(
  PersistenceCoordinates(filtration = c("alpha", "cech")),
  "must be one of"
)

expect_error(
  PersistenceCoordinates(filtration = "unrecognized"),
  "must be one of"
)

# `distance_metric` tests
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

# library value tests
spec <- PersistenceCoordinates(library = "GUDHI")
expect_equal(spec@library, "GUDHI")

spec <- PersistenceCoordinates(library = "PHAT")
expect_equal(spec@library, "PHAT")

spec <- PersistenceCoordinates(library = "Dionysus")
expect_equal(spec@library, "Dionysus")

# validator tests
expect_error(
  PersistenceCoordinates(engine = "bad_engine"),
  "TDA"
)
expect_error(
  PersistenceCoordinates(engine = "bad_engine"),
  "ripserr"
)
expect_error(
  PersistenceCoordinates(library = "bad_engine"),
  "GUDHI"
)
expect_error(
  PersistenceCoordinates(filtration = "bad_filtration"),
  "vietoris_rips"
)

expect_error(
  PersistenceCoordinates(filtration = "bad_filtration"),
  "alpha"
)
expect_error(
  PersistenceCoordinates(filtration = "bad_filtration"),
  "cech"
)
expect_error(
  PersistenceCoordinates(max_dimension = -1),
  "non-negative"
)
expect_error(
  PersistenceCoordinates(max_dimension = 1.5),
  "integer"
)
expect_error(
  PersistenceCoordinates(engine = "ripserr", library = "GUDHI"),
  "TDA"
)
expect_error(
  PersistenceCoordinates(filtration = "alpha", engine = "ripserr"),
  "TDA"
)

# engine value tests
spec <- PersistenceCoordinates(engine = "TDA")
expect_equal(spec@engine, "TDA")

spec <- PersistenceCoordinates(filtration = "vietoris_rips", engine = "ripserr")
expect_equal(spec@engine, "ripserr")


# data type test
expect_error(
  compute_persistence(spec, as.double(1:5)),
  "matrix"
)
expect_error(
  compute_persistence(spec, as.double(1:5)),
  "array"
)

expect_error(
  compute_persistence(
    PersistenceCoordinates(),
    matrix(as.double(1:4), ncol = 2),
    foo = 1
  ),
  "must be empty"
)

# compute test
exit_if_not(
  requireNamespace("phutil", quietly = TRUE)
)
data <- phutil::noisy_circle_points
# coordinate matrix
coords <- matrix(
  c(0, 0, 1, 0, 0, 1, 1, 1),
  ncol = 2,
  byrow = TRUE
)

# ripserr tests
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

# TDA tests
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
