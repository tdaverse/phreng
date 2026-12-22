#' @include aaa.R
#' @include properties.R
#'
#' @title Specify Persistent Homology for Dispatch
#'
#' @description [S7 classes][S7::S7_classes] to specify filtrations, parameters,
#'   and engines to compute persistent homology on categories of mathematical
#'   objects.
#'
#' @details `Persistence` is a parent S7 class with 2 properties: the maximum
#'   dimension and the maximum value, which bound filtrations and reduce
#'   run-time. The `Persistence*` subclasses provide the additional parameters
#'   needed to specify persistent homology calculations. These specifications
#'   serve to flag incompatibilities before deployment and can be reused on
#'   multiple data sets.
#'
#'   Each subclass specifies a calculation for a certain category of data:
#'   \describe{
#'     \item{distances}{
#'       pairwise distances between a collection of objects,
#'       as encoded in [`dist`][stats::dist] objects.
#'     }
#'     \item{coordinates}{
#'       coordinates of a point cloud in a vector space,
#'       as encoded in [`matrix`][base::matrix] objects.
#'     }
#'     \item{grid}{
#'       values of a function over a regular lattice,
#'       as encoded in [`array`][base::array] objects.
#'     }
#'     \item{weighted graphs}{
#'       node- or edge-weighted graphs,
#'       as encoded in `igraph`, `network`, or
#'       [`reeb_graph`][rgph::reeb_graph] objects.
#'     }
#'   }
#'   Each category admits only certain filtrations and parameters, and each
#'   implementation of a given filtration accepts only certain input data
#'   structures and classes. These category–class–filtration–engine couplings
#'   are handled at compute time by [compute_persistence()].
#'
#' @param max_dimension Numeric; the maximum dimension at which to compute
#'   persistent features.
#' @param max_value Numeric; the value at which to bound the filtration whose
#'   persistent homology is computed.
#' @param filtration Character; the graded topological structure built on a data
#'   set, whose persistent homology to compute.
#' @param engine Character; the back-end function or package used to compute
#'   persistent homology. Pass `NULL` to derive the default from `filtration`.
#' @param distance_metric Character; (quasipseudo)metric used to compute
#'   pairwise distances from coordinate matrices. Passed to [stats::dist()].
#' @param sublevel Logical; whether to compute persistent homology of a sublevel
#'   (default) or superlevel filtration.
#' @param library Character; C++ library used by [TDA][TDA::TDA-package]
#'   engines.
#' @param agglomeration Character; hierarchical clustering method passed to
#'   [stats::hclust()].
#' @param pairing Character; pairing method passed to
#'   [rgph::reeb_graph_persistence()].
#'
#' @return A `Persistence` object.
#'
#' @rdname Persistence_classes
Persistence <- new_class(
  "Persistence",
  properties = list(
    max_dimension = max_dimension_type,
    max_value = max_value_type
  )
)

check_engine_library <- function(self) {
  if (! identical(self@engine, "TDA") && ! is.na(self@library)) {
    cli::format_inline(paste0(
      "{.arg library} is only supported with the {.val TDA} engine;",
      " leave it as {.val NA} when using the {.val {self@engine}} engine."
    ))
  }
}

check_filtration_engine <- function(self) {
  recs <- filter_couplings(
    category = spec_category(S7::S7_class(self)),
    filtration = self@filtration
  )
  engines <- sort(unique(vapply(recs, `[[`, character(1), "engine")))
  if (length(engines) == 0L || self@engine %in% engines) return(NULL)
  cli::format_inline(paste0(
    "{.val {self@filtration}} filtrations require one of {.val {engines}},",
    " not {.val {self@engine}}."
  ))
}

#' @rdname Persistence_classes
#' @export
PersistenceDistances <- new_class(
  "PersistenceDistances",
  parent = Persistence,
  properties = list(
    filtration = filtration_type_distances,
    engine = engine_type,
    library = library_type,
    agglomeration = agglomeration_type
  ),
  constructor = function(
    engine = NULL,
    library = NA_character_,
    max_dimension = 1,
    max_value = NA_real_,
    filtration = "vietoris_rips",
    agglomeration = "complete"
  ) {
    if (is.null(engine)) {
      engine <- default_engine(filtration, filtration_type_distances)
    }
    S7::new_object(
      Persistence(max_dimension = max_dimension, max_value = max_value),
      filtration = filtration,
      engine = engine,
      library = library,
      agglomeration = agglomeration
    )
  },
  validator = function(self) {
    problems <- character()
    engine_problem <- check_engine_library(self)
    if (! is.null(engine_problem)) {
      problems <- c(problems, engine_problem)
    }
    problems
  }
)

#' @rdname Persistence_classes
#' @export
PersistenceCoordinates <- new_class(
  "PersistenceCoordinates",
  parent = Persistence,
  properties = list(
    filtration = filtration_type_coordinates,
    engine = engine_type,
    distance_metric = distance_metric_type,
    library = library_type,
    agglomeration = agglomeration_type
  ),
  constructor = function(
    engine = NULL,
    library = NA_character_,
    max_dimension = 1,
    max_value = NA_real_,
    filtration = "alpha",
    distance_metric = "euclidean",
    agglomeration = "complete"
  ) {
    if (is.null(engine)) {
      engine <- default_engine(filtration, filtration_type_coordinates)
    }
    S7::new_object(
      Persistence(max_dimension = max_dimension, max_value = max_value),
      distance_metric = distance_metric,
      filtration = filtration,
      engine = engine,
      library = library,
      agglomeration = agglomeration
    )
  },
  validator = function(self) {
    problems <- character()
    problems <- c(problems, check_engine_library(self))
    problems <- c(problems, check_filtration_engine(self))
    if (identical(self@filtration, "alpha") && ! is.na(self@max_value)) {
      problems <- c(
        problems,
        cli::format_inline(
          "{.arg max_value} is not supported for {.val alpha} filtrations."
        )
      )
    }
    if (
      identical(self@filtration, "alpha") &&
      self@distance_metric != "euclidean"
    ) {
      problems <- c(
        problems,
        cli::format_inline(paste0(
          "{.arg distance_metric} must be {.val euclidean}",
          " for {.val alpha} filtrations."
        ))
      )
    }
    problems
  }
)

#' @rdname Persistence_classes
#' @export
PersistenceGrid <- new_class(
  "PersistenceGrid",
  parent = Persistence,
  properties = list(
    filtration = filtration_type_grid,
    engine = engine_type,
    library = library_type,
    sublevel = sublevel_type
  ),
  constructor = function(
    engine = NULL,
    library = NA_character_,
    max_dimension = 1,
    max_value = NA_real_,
    filtration = "cubical",
    sublevel = TRUE
  ) {
    if (is.null(engine)) {
      engine <- default_engine(filtration, filtration_type_grid)
    }
    S7::new_object(
      Persistence(max_dimension = max_dimension, max_value = max_value),
      filtration = filtration,
      engine = engine,
      library = library,
      sublevel = sublevel
    )
  },
  validator = function(self) {
    problems <- character()
    problems <- c(problems, check_engine_library(self))
    problems <- c(problems, check_filtration_engine(self))
    problems
  }
)

#' @rdname Persistence_classes
#' @export
PersistenceWeightedGraph <- new_class(
  "PersistenceWeightedGraph",
  parent = Persistence,
  properties = list(
    filtration = filtration_type_weighted_graph,
    engine = engine_type,
    sublevel = sublevel_type,
    pairing = pairing_type
  ),
  constructor = function(
    engine = NULL,
    max_dimension = 1,
    max_value = NA_real_,
    filtration = "lower_star",
    sublevel = TRUE,
    pairing = "single_pass"
  ) {
    if (is.null(engine)) {
      engine <- default_engine(filtration, filtration_type_weighted_graph)
    }
    S7::new_object(
      Persistence(max_dimension = max_dimension, max_value = max_value),
      filtration = filtration,
      engine = engine,
      sublevel = sublevel,
      pairing = pairing
    )
  },
  validator = function(self) {
    problems <- character()
    problems <- c(problems, check_filtration_engine(self))
    problems
  }
)
