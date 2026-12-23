library(phreng)

# `hclust` via stats
hc_spec <- PersistenceDistances(
  filtration = "hierarchical_cluster",
  engine_args = list(method = "single")
)
hc_ph <- compute_persistence(hc_spec, eurodist)
as.matrix(hc_ph)

if (requireNamespace("ripserr", quietly = TRUE)) {

  # coordinates in matrix or data frame format
  coord_spec <- PersistenceCoordinates(filtration = "vietoris_rips")
  compute_persistence(coord_spec, quakes[, 1:2])
  compute_persistence(coord_spec, as.matrix(quakes[, 1:2]))

  # distances in `dist` format
  dist_spec <- PersistenceDistances(filtration = "vietoris_rips")
  compute_persistence(dist_spec, eurodist)

  # grid in `array` format
  grid_spec <- PersistenceGrid(filtration = "cubical", max_value = 150)
  as.matrix(compute_persistence(grid_spec, volcano))
}

if (requireNamespace("TDA", quietly = TRUE)) {

  vr_spec <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    engine = "TDA",
    engine_args = list(library = "GUDHI", printProgress = FALSE)
  )
  coords <- matrix(c(0, 0, 1, 0, 0, 1, 1, 1), ncol = 2, byrow = TRUE)
  vr_res <- compute_persistence(vr_spec, coords)
  attr(vr_res, "phreng_call")

  # collision between parent/shared argument and engine argument
  a_spec <- PersistenceCoordinates(
    engine = "TDA",
    engine_args = list(maxdimension = 9)
  )
  try(compute_persistence(a_spec, quakes[, 1:2]))
  # unrecognized arguments to `...`
  try(compute_persistence(vr_spec, quakes[, 1:2], library = "GUDHI"))
}

if (requireNamespace("rgph", quietly = TRUE)) {

  # weighted graph in `reeb_graph` format
  wg_spec <- PersistenceWeightedGraph(
    engine_args = list(method = "single_pass")
  )
  reeb_ex <- rgph::read_reeb_graph(
    system.file("extdata", "running_example.txt", package = "rgph")
  )
  compute_persistence(wg_spec, reeb_ex)
}

# unrecognized data class
try(compute_persistence(PersistenceGrid(), 1:5))
