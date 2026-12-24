# compute dispatch behavior (mixed categories)

# -- dispatch guards -----------------------------------------------------------

coords_spec <- PersistenceCoordinates(filtration = "vietoris_rips")
expect_error(compute_persistence(coords_spec, 1:5), "method")

grid_spec <- PersistenceGrid()
expect_error(compute_persistence(grid_spec, 1:5), "method")

# -- output structure ----------------------------------------------------------

coords <- matrix(c(0, 0, 1, 0, 0, 1, 1, 1), ncol = 2, byrow = TRUE)

# coordinates / hierarchical_cluster / hclust
spec_h <- PersistenceCoordinates(
  filtration = "hierarchical_cluster",
  engine_args = list(method = "single")
)
out_h <- compute_persistence(spec_h, coords)
expect_identical(
  attr(out_h, "phreng_call")[[2L]][[1L]],
  quote(stats::dist)
)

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
  expect_identical(
    attr(out_c, "phreng_call")[[2L]][[1L]],
    quote(stats::dist)
  )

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
    level_set = "sublevel"
  )
  out_g <- compute_persistence(spec_g, volcano)
  expect_inherits(out_g, "persistence")
  call_g <- attr(out_g, "phreng_call")
  expect_true(is.call(call_g))
  if (utils::packageVersion("ripserr") >= "2.0.0") {
    expect_equal(call_g$level_set, "sublevel")
    expect_false("sublevel" %in% names(call_g))
  } else {
    expect_false(any(c("level_set", "sublevel") %in% names(call_g)))
  }

  # grid / cubical / ripserr, superlevel
  spec_gs <- PersistenceGrid(
    filtration = "cubical",
    engine = "ripserr",
    max_dimension = 1,
    max_value = 300,
    level_set = "superlevel"
  )
  if (utils::packageVersion("ripserr") >= "2.0.0") {
    out_gs <- compute_persistence(spec_gs, volcano)
    expect_inherits(out_gs, "persistence")
    expect_equal(attr(out_gs, "phreng_call")$level_set, "superlevel")
  } else {
    expect_error(
      compute_persistence(spec_gs, volcano),
      class = "phreng_error_ripserr_version"
    )
  }
}

# -- engine arguments ----------------------------------------------------------

if (requireNamespace("TDA", quietly = TRUE)) {
  spec_args <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    engine = "TDA",
    engine_args = list(library = "GUDHI", printProgress = FALSE)
  )
  out_args <- compute_persistence(spec_args, coords)
  expect_inherits(out_args, "persistence")
  expect_equal(attr(out_args, "phreng_call")$library, "GUDHI")
  expect_equal(attr(out_args, "phreng_call")$printProgress, FALSE)
  expect_equal(attr(out_args, "phreng_call")$maxdimension, 1)
  expect_identical(
    attr(out_args, "phreng_call")[[2L]][[1L]],
    quote(stats::dist)
  )

  spec_collide <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    engine = "TDA",
    engine_args = list(maxdimension = 9)
  )
  expect_error(
    compute_persistence(spec_collide, coords),
    class = "phreng_error_engine_args_collision"
  )

  # TDA ripsDiag + arbitrary dist bug workaround
  spec_bug_fix <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    engine = "TDA",
    max_dimension = 2
  )
  expect_silent(out_bug_fix <- compute_persistence(spec_bug_fix, coords))
  expect_equal(attr(out_bug_fix, "phreng_call")$library, "Dionysus")

  spec_bug_force <- PersistenceCoordinates(
    filtration = "vietoris_rips",
    engine = "TDA",
    max_dimension = 2,
    engine_args = list(library = "GUDHI")
  )
  expect_error(compute_persistence(spec_bug_force, coords), "bug")
}

expect_error(PersistenceDistances(engine_args = NULL), "list")
expect_error(
  PersistenceDistances(engine_args = list(library = "GUDHI", library = "PHAT")),
  "names"
)
expect_error(
  compute_persistence(coords_spec, coords, library = "GUDHI"),
  "must be empty"
)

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
