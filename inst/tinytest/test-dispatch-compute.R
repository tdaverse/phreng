# compute dispatch behavior (mixed categories)

# -- dispatch guards -----------------------------------------------------------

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

coords_spec <- PersistenceCoordinates(filtration = "vietoris_rips")
expect_error(compute_persistence(coords_spec, as.double(1:5)), "matrix")

grid_spec <- PersistenceGrid()
expect_error(compute_persistence(grid_spec, as.double(1:5)), "matrix")

# -- output structure ----------------------------------------------------------

coords <- matrix(c(0, 0, 1, 0, 0, 1, 1, 1), ncol = 2, byrow = TRUE)

if (requireNamespace("ripserr", quietly = TRUE)) {
  # coordinates / VR / ripserr
  spec_c <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    engine = "ripserr",
    max_dimension = 1,
    max_value = 3
  )
  out_c <- compute_persistence(spec_c, coords)
  expect_inherits(out_c, "persistence")
  expect_true(is.call(attr(out_c, "phreng_call")))

  # distances / VR / ripserr
  spec_d <- PersistenceDistances(
    filtration = "vietoris_rips",
    engine = "ripserr",
    max_dimension = 1,
    max_value = 2000
  )
  out_d <- compute_persistence(spec_d, eurodist)
  expect_inherits(out_d, "persistence")
  expect_true(is.call(attr(out_d, "phreng_call")))

  # grid / cubical / ripserr
  spec_g <- PersistenceGrid(
    filtration = "cubical",
    engine = "ripserr",
    max_dimension = 1,
    max_value = 300,
    sublevel = TRUE
  )
  out_g <- compute_persistence(spec_g, volcano)
  expect_inherits(out_g, "persistence")
  expect_true(is.call(attr(out_g, "phreng_call")))
}

# -- no-coupling error ---------------------------------------------------------

expect_error(
  phreng:::lookup_coupling(
    phreng::PersistenceDistances,
    phreng:::class_dist,
    "cubical",
    "ripserr"
  ),
  "[Nn]o registered coupling"
)
