# spec construction / properties / defaults / validation / default_engine()

# -- constructor defaults and outputs ------------------------------------------

coords_default <- PersistenceCoordinates()
dist_default <- PersistenceDistances()
grid_default <- PersistenceGrid()

# sub-classes and parent class
expect_inherits(coords_default, "phreng::PersistenceCoordinates")
expect_inherits(coords_default, "phreng::Persistence")
expect_inherits(dist_default, "phreng::PersistenceDistances")
expect_inherits(dist_default, "phreng::Persistence")
expect_inherits(grid_default, "phreng::PersistenceGrid")
expect_inherits(grid_default, "phreng::Persistence")

# default values for coordinates
expect_equal(coords_default@engine, "TDA")
expect_equal(coords_default@max_dimension, 1)
expect_equal(coords_default@filtration, "alpha")
expect_true(is.na(coords_default@max_value))
expect_equal(coords_default@distance_metric, "euclidean")
expect_true(is.na(coords_default@library))

# default values for distances
expect_equal(dist_default@engine, "ripserr")
expect_equal(dist_default@max_dimension, 1)
expect_equal(dist_default@filtration, "vietoris_rips")
expect_true(is.na(dist_default@max_value))
expect_true(is.na(dist_default@library))
expect_equal(dist_default@agglomeration, "complete")

# default values for grid
expect_equal(grid_default@engine, "ripserr")
expect_equal(grid_default@max_dimension, 1)
expect_equal(grid_default@filtration, "cubical")
expect_true(is.na(grid_default@max_value))
expect_true(is.na(grid_default@library))
expect_equal(grid_default@sublevel, TRUE)

# -- argument value preservation & rejection -----------------------------------

coords_spec <- PersistenceCoordinates(
  filtration = "vietoris_rips",
  engine = "ripserr",
  max_dimension = 1,
  max_value = 2
)
expect_equal(coords_spec@filtration, "vietoris_rips")
expect_equal(coords_spec@engine, "ripserr")
expect_equal(coords_spec@max_dimension, 1)
expect_equal(coords_spec@max_value, 2)
expect_equal(coords_spec@distance_metric, "euclidean")

dist_spec <- PersistenceDistances(
  filtration = "vietoris_rips",
  engine = "ripserr",
  max_dimension = 1,
  max_value = 2
)
expect_equal(dist_spec@filtration, "vietoris_rips")
expect_equal(dist_spec@engine, "ripserr")
expect_equal(dist_spec@max_dimension, 1)
expect_equal(dist_spec@max_value, 2)
expect_equal(dist_spec@agglomeration, "complete")

grid_spec <- PersistenceGrid(
  filtration = "cubical",
  engine = "ripserr",
  max_dimension = 1,
  max_value = 2,
  sublevel = TRUE
)
expect_equal(grid_spec@filtration, "cubical")
expect_equal(grid_spec@engine, "ripserr")
expect_equal(grid_spec@max_dimension, 1)
expect_equal(grid_spec@max_value, 2)
expect_equal(grid_spec@sublevel, TRUE)

# acceptable `max_value` / `max_dimension` values
expect_equal(PersistenceGrid(max_value = 10)@max_value, 10)
expect_equal(PersistenceDistances(max_value = 0)@max_value, 0)
expect_equal(PersistenceCoordinates(max_dimension = 0)@max_dimension, 0)

# unacceptable `max_value` / `max_dimension` values
expect_error(PersistenceCoordinates(max_dimension = -1), "non-negative integer")
expect_error(PersistenceGrid(max_dimension = NA_real_), "non-negative integer")
expect_error(PersistenceDistances(max_dimension = Inf), "non-negative integer")
expect_error(PersistenceDistances(max_dimension = 1.5), "non-negative integer")

# `library`
expect_equal(
  PersistenceCoordinates(engine = "TDA", library = "GUDHI")@library,
  "GUDHI"
)
expect_equal(
  PersistenceDistances(engine = "TDA", library = "PHAT")@library,
  "PHAT"
)
expect_equal(
  PersistenceDistances(engine = "TDA", library = "Dionysus")@library,
  "Dionysus"
)

# `engine`
expect_equal(PersistenceCoordinates(engine = "TDA")@engine, "TDA")
expect_equal(
  PersistenceCoordinates(
    filtration = "vietoris_rips", engine = "ripserr"
  )@engine, "ripserr"
)
expect_equal(PersistenceDistances(engine = "TDA")@engine, "TDA")
expect_equal(
  PersistenceDistances(
    filtration = "vietoris_rips", engine = "ripserr"
  )@engine, "ripserr"
)

# -- validator errors ----------------------------------------------------------

expect_error(PersistenceCoordinates(engine = "bad_engine"), "TDA")
expect_error(PersistenceCoordinates(library = "bad_engine"), "GUDHI")
expect_error(
  PersistenceCoordinates(filtration = "phake"),
  "vietoris_rips"
)
expect_error(
  PersistenceCoordinates(engine = "ripserr", library = "GUDHI"),
  "TDA"
)
expect_error(PersistenceDistances(engine = c("TDA", "ripserr")), "TDA")
expect_error(PersistenceDistances(library = c("GUDHI", "PHAT")), "GUDHI")
expect_error(
  PersistenceDistances(filtration = c("vietoris_rips", "vietoris_rips")),
  "must be one of"
)
expect_error(PersistenceGrid(filtration = "phake"), "cubical")
expect_error(PersistenceGrid(engine = "ripserr", library = "GUDHI"), "TDA")
expect_error(
  PersistenceGrid(filtration = c("cubical", "cubical")),
  "must be one of"
)
expect_error(PersistenceGrid(sublevel = c(TRUE, FALSE)), "sublevel")
expect_error(PersistenceGrid(sublevel = NA), "TRUE.*FALSE")
expect_error(PersistenceGrid(sublevel = "TRUE"), "sublevel")
expect_error(PersistenceGrid(sublevel = 1), "sublevel")

# -- `default_engine()` --------------------------------------------------------

expect_silent(
  phreng:::default_engine(
    "hierarchical_cluster",
    phreng:::filtration_type_distances
  )
)
expect_silent(
  phreng:::default_engine("vietoris_rips", phreng:::filtration_type_distances)
)
expect_silent(
  phreng:::default_engine("vietoris_rips", phreng:::filtration_type_coordinates)
)
expect_silent(
  phreng:::default_engine("alpha", phreng:::filtration_type_coordinates)
)
# expect_silent(
#   phreng:::default_engine("cech", phreng:::filtration_type_coordinates)
# )
expect_silent(
  phreng:::default_engine("cubical", phreng:::filtration_type_grid)
)

expect_error(
  phreng:::default_engine("phake", phreng:::filtration_type_coordinates),
  "must be one of"
)
