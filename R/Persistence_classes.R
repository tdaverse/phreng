#' @include aaa.R
#' @include properties.R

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
#' @param library Character; C++ library used by the [TDA][TDA::TDA-package]
#'   engine.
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
  if (identical(self@engine, "ripserr") && ! is.na(self@library)) {
    cli::format_inline(paste0(
      "{.arg library} is only supported with the {.val TDA} engine;",
      " leave it as {.val NA} when using the {.val ripserr} engine."
    ))
  }
}

#' @rdname Persistence_classes
#' @export
PersistenceDistances <- new_class(
  "PersistenceDistances",
  parent = Persistence,
  properties = list(
    filtration = filtration_type_distances,
    engine = engine_type,
    library = library_type
  ),
  constructor = function(
    engine = NULL,
    library = NA_character_,
    max_dimension = 1,
    max_value = NA_real_,
    filtration = "vietoris_rips"
  ) {
    if (is.null(engine)) {
      engine <- default_engine(filtration, filtration_type_distances)
    }
    S7::new_object(
      Persistence(max_dimension = max_dimension, max_value = max_value),
      filtration = filtration,
      engine = engine,
      library = library
    )
  },
  # validator = check_engine_library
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
    library = library_type
  ),
  constructor = function(
    engine = NULL,
    library = NA_character_,
    max_dimension = 1,
    max_value = NA_real_,
    filtration = "alpha",
    distance_metric = "euclidean"
  ) {
    if (is.null(engine)) {
      engine <- default_engine(filtration, filtration_type_coordinates)
    }
    S7::new_object(
      Persistence(max_dimension = max_dimension, max_value = max_value),
      distance_metric = distance_metric,
      filtration = filtration,
      engine = engine,
      library = library
    )
  },
  validator = function(self) {
    problems <- character()
    engine_problem <- check_engine_library(self)
    if (! is.null(engine_problem)) {
      problems <- c(problems, engine_problem)
    }
    if (identical(self@filtration, "alpha") &&
      identical(self@engine, "ripserr")) {
      # TODO: Consult the coupling registry and suggest compatible alternatives.
      problems <- c(
        problems,
        cli::format_inline("Alpha complexes require the {.val TDA} engine.")
      )
    }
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
    engine_problem <- check_engine_library(self)
    if (! is.null(engine_problem)) {
      problems <- c(problems, engine_problem)
    }
    if (! self@filtration %in% grid_filtrations) {
      problems <- c(
        problems,
        cli::format_inline(paste0(
          "{.cls PersistenceGrid} objects",
          " require one of {.val {grid_filtrations}}."
        ))
      )
    }
    if (identical(self@filtration, "cubical") &&
      ! identical(self@engine, "ripserr")) {
      # TODO: Consult the coupling registry and suggest compatible alternatives.
      problems <- c(
        problems,
        cli::format_inline(
          "Cubical filtrations require the {.val ripserr} engine."
        )
      )
    }
    if (identical(self@filtration, "triangulation") &&
      ! identical(self@engine, "TDA")) {
      # TODO: Consult the coupling registry and suggest compatible alternatives.
      problems <- c(
        problems,
        cli::format_inline(
          "Triangulation filtrations require the {.val TDA} engine."
        )
      )
    }
    problems
  }
)
