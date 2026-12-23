# weighted-graph-specific behavior

# -- filtration constraints ----------------------------------------------------

expect_error(PersistenceWeightedGraph(level_set = NA), "level_set")

# -- successful specification & computation ------------------------------------

if (requireNamespace("rgph", quietly = TRUE)) {
  rg <- rgph::read_reeb_graph(
    system.file("extdata", "running_example.txt", package = "rgph")
  )
  out <- compute_persistence(PersistenceWeightedGraph(), rg)
  expect_inherits(out, "persistence")
  expect_equal(attr(out, "phreng_call")[[1L]], quote(rgph::reeb_graph_persistence))
  expect_equal(attr(out, "phreng_call")$scale, "value")
  expect_equal(attr(out, "phreng_call")$sublevel, TRUE)
  expect_null(attr(out, "phreng_call")$method)
  expect_equal(nrow(phutil::get_pairs(out, dimension = 0)), 4L)
  expect_equal(nrow(phutil::get_pairs(out, dimension = 1)), 4L)

  out <- compute_persistence(
    PersistenceWeightedGraph(engine_args = list(method = "single_pass")),
    rg
  )
  expect_inherits(out, "persistence")
  expect_equal(attr(out, "phreng_call")$method, "single_pass")
}
