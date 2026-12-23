library(phreng)

# default specifications (engine deriven from filtration)
PersistenceDistances()
PersistenceCoordinates()
PersistenceCoordinates(filtration = "vietoris_rips")
PersistenceGrid()
PersistenceGrid(filtration = "triangulation")
PersistenceWeightedGraph()

# full explicit specification
spec <- PersistenceCoordinates(
  # shared properties
  filtration = "vietoris_rips",
  engine = "TDA",
  # parent properties
  max_dimension = 2,
  max_value = 3,
  # subclass-specific properties
  distance_metric = "manhattan",
  # engine-specific arguments
  engine_args = list(library = "GUDHI", printProgress = FALSE)
)
# modify specification
spec@max_dimension <- 1
spec@distance_metric <- "canberra"
spec@engine_args$library <- "PHAT"
spec
# incompatible modification
try(spec@filtration <- "alpha")

# partial specification
PersistenceGrid(level_set = "superlevel", max_value = 300)
PersistenceDistances(
  filtration = "hierarchical_cluster",
  engine_args = list(method = "single")
)

# reuse specifications across data sets of compatible classes
if (requireNamespace("ripserr", quietly = TRUE)) {
  coords <- matrix(c(0, 0, 1, 0, 0, 1, 1, 1), ncol = 2, byrow = TRUE)
  vr <- PersistenceDistances(filtration = "vietoris_rips", max_dimension = 0)
  as.data.frame(compute_persistence(vr, dist(coords)))
  as.data.frame(compute_persistence(vr, eurodist))
}

# flag incompatible properties before deployment
try(PersistenceCoordinates(filtration = "alpha", engine = "ripserr"))
try(PersistenceCoordinates(filtration = "alpha", max_value = 1))
