# registration internals & helpers

# -- declared S3 classes -------------------------------------------------------

expect_true(inherits(phreng:::class_dist, "S7_S3_class"))
expect_equal(S7::S7_class_desc(phreng:::class_dist), "S3<dist>")
expect_true(inherits(phreng:::class_array, "S7_S3_class"))
expect_equal(S7::S7_class_desc(phreng:::class_array), "S3<array>")
expect_true(inherits(phreng:::class_matrix, "S7_S3_class"))
expect_equal(S7::S7_class_desc(phreng:::class_matrix), "S3<matrix>")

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
