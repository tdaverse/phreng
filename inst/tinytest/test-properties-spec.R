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
expect_equal(coords_default@engine_args, list())

# default values for distances
expect_equal(dist_default@engine, "ripserr")
expect_equal(dist_default@max_dimension, 1)
expect_equal(dist_default@filtration, "vietoris_rips")
expect_true(is.na(dist_default@max_value))
expect_equal(dist_default@engine_args, list())

# default values for grid
expect_equal(grid_default@engine, "ripserr")
expect_equal(grid_default@max_dimension, 1)
expect_equal(grid_default@filtration, "cubical")
expect_true(is.na(grid_default@max_value))
expect_equal(grid_default@level_set, "sublevel")
expect_equal(grid_default@engine_args, list())

graph_default <- PersistenceWeightedGraph()
expect_inherits(graph_default, "phreng::PersistenceWeightedGraph")
expect_inherits(graph_default, "phreng::Persistence")
expect_equal(graph_default@engine_args, list())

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
grid_spec <- PersistenceGrid(
  filtration = "cubical",
  engine = "ripserr",
  max_dimension = 1,
  max_value = 2,
  level_set = "sublevel"
)
expect_equal(grid_spec@filtration, "cubical")
expect_equal(grid_spec@engine, "ripserr")
expect_equal(grid_spec@max_dimension, 1)
expect_equal(grid_spec@max_value, 2)
expect_equal(grid_spec@level_set, "sublevel")

# acceptable `max_value` / `max_dimension` values
expect_equal(PersistenceGrid(max_value = 10)@max_value, 10)
expect_equal(PersistenceDistances(max_value = 0)@max_value, 0)
expect_equal(PersistenceCoordinates(max_dimension = 0)@max_dimension, 0)

# unacceptable `max_value` / `max_dimension` values
expect_error(PersistenceCoordinates(max_dimension = -1), "non-negative integer")
expect_error(PersistenceGrid(max_dimension = NA_real_), "non-negative integer")
expect_error(PersistenceDistances(max_dimension = Inf), "non-negative integer")
expect_error(PersistenceDistances(max_dimension = 1.5), "non-negative integer")

# `engine_args`
engine_args <- list(library = "GUDHI", printProgress = FALSE)
expect_equal(
  PersistenceCoordinates(engine_args = engine_args)@engine_args,
  engine_args
)
expect_equal(
  PersistenceDistances(engine_args = engine_args)@engine_args,
  engine_args
)
expect_equal(
  PersistenceGrid(engine_args = engine_args)@engine_args,
  engine_args
)
expect_equal(
  PersistenceWeightedGraph(engine_args = engine_args)@engine_args,
  engine_args
)

expect_error(PersistenceCoordinates(engine_args = 1), "<list>")
expect_error(PersistenceCoordinates(engine_args = list(1)), "names")
expect_error(
  PersistenceCoordinates(engine_args = list(a = 1, a = 2)),
  "names"
)
expect_error(
  PersistenceDistances(engine_args = setNames(list(1), "")),
  "names"
)

expect_error(PersistenceDistances(library = "GUDHI"), "argument")
expect_error(PersistenceCoordinates(library = "GUDHI"), "argument")
expect_error(PersistenceGrid(library = "GUDHI"), "argument")
expect_error(PersistenceWeightedGraph(pairing = "single_pass"), "argument")
expect_error(PersistenceDistances(agglomeration = "single"), "argument")
expect_error(PersistenceCoordinates(agglomeration = "single"), "argument")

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

expect_error(PersistenceCoordinates(engine = "phraud"), "TDA")
expect_error(
  PersistenceCoordinates(filtration = "phake"),
  "vietoris_rips"
)
expect_error(PersistenceDistances(engine = c("TDA", "ripserr")), "TDA")
expect_error(
  PersistenceDistances(filtration = c("vietoris_rips", "vietoris_rips")),
  "must be one of"
)
expect_error(PersistenceGrid(filtration = "phake"), "cubical")
expect_error(
  PersistenceGrid(filtration = c("cubical", "cubical")),
  "must be one of"
)
expect_error(
  PersistenceGrid(level_set = c("sublevel", "superlevel")),
  "level_set"
)
expect_error(PersistenceGrid(level_set = NA), "level_set")
expect_error(PersistenceGrid(level_set = TRUE), "level_set")
expect_error(PersistenceGrid(level_set = 1), "level_set")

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
