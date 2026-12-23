# grid-specific behavior

# -- sub/super-level & filtration constraints ----------------------------------

expect_equal(PersistenceGrid(level_set = "sublevel")@level_set, "sublevel")
expect_equal(PersistenceGrid(level_set = "superlevel")@level_set, "superlevel")

expect_error(
  PersistenceGrid(filtration = "vietoris_rips", engine = "ripserr"),
  "cubical"
)

# -- successful specification & computation ------------------------------------

if (requireNamespace("ripserr", quietly = TRUE) &&
    requireNamespace("phutil", quietly = TRUE)) {
  data <- volcano
  spec <- PersistenceGrid(
    filtration = "cubical",
    engine = "ripserr",
    max_dimension = 1,
    max_value = 300,
    level_set = "sublevel"
  )
  out <- compute_persistence(spec, data)
  expect_inherits(out, "persistence")
}
