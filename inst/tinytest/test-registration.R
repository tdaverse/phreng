# registration internals & helpers

# -- validate category-specific data -------------------------------------------

m <- matrix(1:4, nrow = 2)
a <- array(1:8, dim = c(2, 2, 2))

expect_silent(phreng:::validate_grid_data(NULL, m))
expect_silent(phreng:::validate_grid_data(NULL, a))
expect_error(phreng:::validate_grid_data(NULL, 1:5), "matrix.*array")
expect_error(phreng:::validate_grid_data(NULL, list(1)), "matrix.*array")

expect_silent(phreng:::validate_coordinates_data(NULL, m))
expect_silent(phreng:::validate_coordinates_data(NULL, a))
expect_error(phreng:::validate_coordinates_data(NULL, 1:5), "matrix.*array")
expect_error(phreng:::validate_coordinates_data(NULL, list(1)), "matrix.*array")

# -- declared S3 classes -------------------------------------------------------

expect_true(inherits(phreng:::class_dist, "S7_S3_class"))
expect_equal(S7::S7_class_desc(phreng:::class_dist), "S3<dist>")

# -- `register_coupling()` -----------------------------------------------------

expect_error(
  phreng:::register_coupling(
    spec_class = phreng::PersistenceDistances,
    data_class = phreng:::class_dist,
    filtration = 1,
    engine = "ripserr",
    recommended = TRUE,
    make_call = function(object, data, data_expr = quote(data)) quote(foo())
  ),
  "filtration"
)

expect_error(
  phreng:::register_coupling(
    spec_class = phreng::PersistenceDistances,
    data_class = phreng:::class_dist,
    filtration = "vietoris_rips",
    engine = 1,
    recommended = TRUE,
    make_call = function(object, data, data_expr = quote(data)) quote(foo())
  ),
  "engine"
)

expect_error(
  phreng:::register_coupling(
    spec_class = phreng::PersistenceDistances,
    data_class = phreng:::class_dist,
    filtration = "vietoris_rips",
    engine = "ripserr",
    validate = "phalse",
    recommended = TRUE,
    make_call = function(object, data, data_expr = quote(data)) quote(foo())
  ),
  "validate"
)

expect_error(
  phreng:::register_coupling(
    spec_class = phreng::PersistenceDistances,
    data_class = phreng:::class_dist,
    filtration = "vietoris_rips",
    engine = "ripserr",
    recommended = NA,
    make_call = function(object, data, data_expr = quote(data)) quote(foo())
  ),
  "recommended"
)

expect_error(
  phreng:::register_coupling(
    spec_class = phreng::PersistenceDistances,
    data_class = phreng:::class_dist,
    filtration = "vietoris_rips",
    engine = "ripserr",
    recommended = TRUE,
    make_call = "phalse"
  ),
  "make_call"
)

# duplicate existing key
expect_error(
  phreng:::register_coupling(
    spec_class = phreng::PersistenceDistances,
    data_class = phreng:::class_dist,
    filtration = "vietoris_rips",
    engine = "ripserr",
    recommended = FALSE,
    make_call = function(object, data, data_expr = quote(data)) quote(foo())
  ),
  "already registered"
)

# duplicate recommendation
expect_error(
  phreng:::register_coupling(
    spec_class = phreng::PersistenceDistances,
    data_class = phreng:::class_dist,
    filtration = "vietoris_rips",
    engine = "other_engine",
    recommended = TRUE,
    make_call = function(object, data, data_expr = quote(data)) quote(foo())
  ),
  "recommended"
)
