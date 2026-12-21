# grid-specific behavior

# -- sub/super-level & filtration constraints ----------------------------------

expect_equal(PersistenceGrid(sublevel = TRUE)@sublevel, TRUE)
expect_equal(PersistenceGrid(sublevel = FALSE)@sublevel, FALSE)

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
    sublevel = TRUE
  )
  out <- compute_persistence(spec, data)
  expect_inherits(out, "persistence")
}
