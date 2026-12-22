# registry query surface

# -- `couplings()` -------------------------------------------------------------

all_keys <- couplings()
expect_true(is.character(all_keys))
expect_true(all(grepl("distances|coordinates|grid|weightedgraph", all_keys)))
expect_true(all(grepl("dist|matrix|array|igraph|network|reeb_graph", all_keys)))
expect_true(all(grepl(
  "vietoris_rips|hierarchical_cluster|cech|alpha|cubical|triangulation|lower_star",
  all_keys
)))
expect_true(all(grepl("ripserr|TDA|rgph|hclust", all_keys)))

expect_equal(couplings(category = "phalse"), character(0))
expect_error(couplings(category = 1), "must be a string or NULL")

# -- `show_couplings()` --------------------------------------------------------

# NB: Revise with any formatting changes.
out <- capture.output(res <- show_couplings(category = "grid"))
expect_equal(
  res,
  c("grid|S3<array>|cubical|ripserr", "grid|S3<array>|triangulation|TDA")
)
expect_true(any(grepl("^grid$", out)))
expect_true(any(grepl("cubical", out)))
expect_true(any(grepl("ripserr\\(array\\)", out)))

expect_equal(phreng:::format_coupling_tree(list()), "<no couplings>")

# -- `registered_couplings()` --------------------------------------------------

all_couplings <- registered_couplings()
expect_inherits(all_couplings, "data.frame")
expect_equal(
  names(all_couplings),
  c("category", "data_class", "filtration", "engine", "recommended")
)
expect_true(is.character(all_couplings$category))
expect_true(is.character(all_couplings$data_class))
expect_true(is.character(all_couplings$filtration))
expect_true(is.character(all_couplings$engine))
expect_true(is.logical(all_couplings$recommended))

expect_equal(nrow(all_couplings), length(all_keys))
expect_equal(anyDuplicated(all_couplings), 0L)

expect_silent(phalse_couplings <- registered_couplings(category = "nope"))
expect_inherits(phalse_couplings, "data.frame")
expect_equal(nrow(phalse_couplings), 0L)

expect_error(registered_couplings(category = 1), "category")

# -- `lookup_coupling()` -------------------------------------------------------

rec <- phreng:::lookup_coupling(
  phreng::PersistenceDistances,
  phreng:::class_dist,
  "vietoris_rips",
  "ripserr"
)
expect_true(is.list(rec))
expect_equal(rec$category, "distances")
expect_equal(rec$filtration, "vietoris_rips")
expect_equal(rec$engine, "ripserr")
expect_true(is.function(rec$make_call))

expect_error(
  phreng:::lookup_coupling(
    phreng::PersistenceDistances,
    phreng:::class_dist,
    "vietoris_rips",
    "phony"
  ),
  "No registered coupling"
)
