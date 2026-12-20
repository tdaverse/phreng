spec <- PersistenceDistances(
  filtration = "vietoris_rips",
  engine = "ripserr",
  max_dimension = 1,
  max_value = 2
)

# constructor test
expect_inherits(spec, "phreng::PersistenceDistances")
expect_inherits(spec, "phreng::Persistence")
expect_equal(spec@filtration, "vietoris_rips")
expect_equal(spec@engine, "ripserr")
expect_equal(spec@max_dimension, 1)
expect_equal(spec@max_value, 2)

# default argument test
spec <- PersistenceDistances()

expect_inherits(spec, "phreng::PersistenceDistances")
expect_equal(spec@engine, "ripserr")
expect_true(is.na(spec@library))
expect_equal(spec@max_dimension, 1)
expect_equal(spec@filtration, "vietoris_rips")
expect_true(is.na(spec@max_value))

# max_value test
spec <- PersistenceDistances(max_value = 10)

expect_equal(spec@max_value, 10)

# max_value boundary test
spec <- PersistenceDistances(max_value = 0)

expect_equal(spec@max_value, 0)

# max_dimension boundary test
spec <- PersistenceDistances(max_dimension = 0)

expect_equal(spec@max_dimension, 0)

expect_error(
  PersistenceDistances(max_dimension = NA_real_),
  "non-negative"
)

expect_error(
  PersistenceDistances(max_dimension = Inf),
  "non-negative"
)

expect_error(
  PersistenceDistances(filtration = c("vietoris_rips", "vietoris_rips")),
  "must be one of"
)

expect_error(
  PersistenceDistances(engine = c("TDA", "ripserr")),
  "TDA"
)

expect_error(
  PersistenceDistances(library = c("GUDHI", "PHAT")),
  "GUDHI"
)

# filtration validator tests
expect_error(
  PersistenceDistances(filtration = "alpha"),
  "must be one of"
)
expect_error(
  PersistenceDistances(filtration = "unrecognized"),
  "must be one of"
)

# library value tests
spec <- PersistenceDistances(engine = "TDA", library = "GUDHI")
expect_equal(spec@library, "GUDHI")

spec <- PersistenceDistances(engine = "TDA", library = "PHAT")
expect_equal(spec@library, "PHAT")

spec <- PersistenceDistances(engine = "TDA", library = "Dionysus")
expect_equal(spec@library, "Dionysus")

# validator tests
expect_error(
  PersistenceDistances(engine = "bad_engine"),
  "TDA"
)
expect_error(
  PersistenceDistances(engine = "bad_engine"),
  "ripserr"
)
expect_error(
  PersistenceDistances(library = "bad_engine"),
  "GUDHI"
)
expect_error(
  PersistenceDistances(max_dimension = -1),
  "non-negative"
)
expect_error(
  PersistenceDistances(max_dimension = 1.5),
  "integer"
)
expect_error(
  PersistenceDistances(engine = "ripserr", library = "GUDHI"),
  "TDA"
)

# engine value tests
spec <- PersistenceDistances(engine = "TDA")
expect_equal(spec@engine, "TDA")

spec <- PersistenceDistances(filtration = "vietoris_rips", engine = "ripserr")
expect_equal(spec@engine, "ripserr")

# numeric matrices are not distances
spec <- PersistenceDistances(
  filtration = "vietoris_rips",
  engine = "ripserr",
  max_dimension = 1,
  max_value = 2
)
expect_warning(
  compute_persistence(spec, as.matrix(eurodist)),
  "as.matrix"
)

expect_error(
  compute_persistence(PersistenceDistances(), eurodist, foo = 1),
  "must be empty"
)

# compute test
exit_if_not(
  requireNamespace("ripserr", quietly = TRUE),
  requireNamespace("phutil", quietly = TRUE)
)
data <- eurodist
spec <- PersistenceDistances(
  filtration = "vietoris_rips",
  engine = "ripserr",
  max_dimension = 1,
  max_value = 2000
)
out <- compute_persistence(spec, data)
expect_inherits(out, "persistence")

# coordinate matrix
coords <- matrix(
  c(0, 0, 1, 0, 0, 1, 1, 1),
  ncol = 2,
  byrow = TRUE
)
spec <- PersistenceDistances(
  filtration = "vietoris_rips",
  engine = "ripserr",
  max_dimension = 1,
  max_diameter = 3
)
out <- compute_persistence(spec, coords)
expect_inherits(out, "persistence")
# numeric vectors are not recognized as distances
expect_error(
  compute_persistence(spec, as.double(1:5)),
  "dist"
)

# compute test with TDA
if (requireNamespace("TDA", quietly = TRUE)) {
  spec <- PersistenceDistances(
    filtration = "vietoris_rips",
    engine = "TDA",
    library = "Dionysus",
    max_dimension = 1,
    max_value = 2000
  )
  out <- compute_persistence(spec, data)
  expect_inherits(out, "persistence")
}
