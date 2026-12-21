# registry query surface

# -- `couplings()` -------------------------------------------------------------

all_keys <- couplings()
expect_true(is.character(all_keys))
expect_true(all(grepl("distances|coordinates|grid", all_keys)))
expect_true(all(grepl("S3<dist>|<double>", all_keys)))
expect_true(all(grepl(
  "vietoris_rips|cech|alpha|cubical|triangulation",
  all_keys
)))
expect_true(all(grepl("ripserr|TDA|rgph", all_keys)))

expect_equal(couplings(category = "phalse"), character(0))
expect_error(couplings(category = 1), "must be a string or NULL")

# -- `show_couplings()` --------------------------------------------------------

# NB: Revise with any formatting changes.
out <- capture.output(res <- show_couplings(category = "grid"))
expect_equal(
  res,
  c("grid|<double>|cubical|ripserr", "grid|<double>|triangulation|TDA")
)
expect_true(any(grepl("^grid$", out)))
expect_true(any(grepl("cubical", out)))
expect_true(any(grepl("ripserr\\(double\\)", out)))

expect_equal(phreng:::format_coupling_tree(list()), "<no couplings>")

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
