#' @include aaa.R
#' @include properties.R

#' @title Classes for persistent homology specifications
#'
#' @description These classes define the parameters needed for persistence
#'   calculations and allow for reuse of specifications for different data
#'   sets. The parent class, `Persistence`, stores core attributes that are
#'   common among all persistence calculations. The distances subclass is used
#'   to handle pairwise distance data, the coordinates subclass is used to
#'   handle coordinate matrices, and the grid subclass is used to handle
#'   matrix or array data treated as function values over a lattice.
#'
#' @param filtration character; filtration used in persistence calculation
#' @param engine character; back-end engine used in persistence calculation;
#'   use `NULL` to derive it from `filtration`: `"ripserr"` for VR and cubical
#'   filtrations, `"TDA"` for alpha and triangulation filtrations
#' @param library character; c++ library used for TDA engine
#' @param max_dimension numeric; maximum homological dimension to compute
#'   persistence
#' @param max_value numeric; maximum filtration value used in thresheld
#'   calculations
#'
#' @return S7 object storing user specification for calculating persistence
#' @rdname Persistence_classes
Persistence <- new_class(
  "Persistence",
  properties = list(
    max_dimension = max_dimension_type,
    max_value = max_value_type
  )
)

default_engine <- function(filtration) {
  if (identical(filtration, "vietoris_rips") ||
    identical(filtration, "cubical")) {
    "ripserr"
  } else {
    "TDA"
  }
}

validate_engine_library <- function(self) {
  if (identical(self@engine, "ripserr") && ! is.na(self@library)) {
    cli::format_inline(
      "{.arg library} is only supported with the {.val TDA} engine; leave it as {.val NA} when using the {.val ripserr} engine."
    )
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
      engine <- default_engine(filtration)
    }
    S7::new_object(
      Persistence(max_dimension = max_dimension, max_value = max_value),
      filtration = filtration,
      engine = engine,
      library = library
    )
  },
  validator = validate_engine_library
)

# TODO: Introduce a `distance_metric` property that defaults to `"euclidean"`.
#' @rdname Persistence_classes
#' @export
PersistenceCoordinates <- new_class(
  "PersistenceCoordinates",
  parent = Persistence,
  properties = list(
    filtration = filtration_type_coordinates,
    engine = engine_type,
    library = library_type
  ),
  constructor = function(
    engine = NULL,
    library = NA_character_,
    max_dimension = 1,
    max_value = NA_real_,
    filtration = "alpha"
  ) {
    if (is.null(engine)) {
      engine <- default_engine(filtration)
    }
    S7::new_object(
      Persistence(max_dimension = max_dimension, max_value = max_value),
      filtration = filtration,
      engine = engine,
      library = library
    )
  },
  validator = function(self) {
    problems <- character()
    engine_problem <- validate_engine_library(self)
    if (! is.null(engine_problem)) {
      problems <- c(problems, engine_problem)
    }
    if (identical(self@filtration, "alpha") &&
      identical(self@engine, "ripserr")) {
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
    problems
  }
)

#' @param sublevel boolean; specifies sublevel or superlevel filtration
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
      engine <- default_engine(filtration)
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
    engine_problem <- validate_engine_library(self)
    if (! is.null(engine_problem)) {
      problems <- c(problems, engine_problem)
    }
    if (! self@filtration %in% grid_filtrations) {
      problems <- c(
        problems,
        cli::format_inline(
          "{.cls PersistenceGrid} objects require one of {.val {grid_filtrations}}."
        )
      )
    }
    if (identical(self@filtration, "cubical") &&
      ! identical(self@engine, "ripserr")) {
      problems <- c(
        problems,
        cli::format_inline(
          "Cubical filtrations require the {.val ripserr} engine."
        )
      )
    }
    if (identical(self@filtration, "triangulation") &&
      ! identical(self@engine, "TDA")) {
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
