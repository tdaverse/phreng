#' @include registry.R
#'
#' @title Compute Persistent Homology by Dispatch
#'
#' @description An [S7 generic][S7::S7_generics] to dispatch a persistent
#'   homology engine based on persistence specification and data type.
#'
#' @param object Specification of class [`PersistenceDistances`],
#'   [`PersistenceCoordinates`], [`PersistenceGrid`], or
#'   [`PersistenceWeightedGraph`].
#' @param data Data set (object) on which to compute persistent homology; must
#'   be of a class compatible with the specification.
#' @param ... reserved for future engine-specific arguments; currently must be
#'   empty.
#'
#' @details `compute_persistence()` is an S7 generic that uses double dispatch
#'   on a [`Persistence`] specification `object` and a compatible data set
#'   `data` to deploy an engine to compute `object`-specified persistent
#'   homology of `data`.
#'
#'   `compute_persistence()` relies on a collection of registered couplings of
#'   the following variables:
#'   \describe{
#'     \item{category}{
#'       the type of mathematical object;
#'       each has its own `Persistence` specification subclass
#'     }
#'     \item{class}{
#'       the S3 or S7 class of the data set,
#'       e.g. `"dist"`, `"matrix"`, `"array"`
#'     }
#'     \item{filtration}{
#'       the graded topological structure built on the data set,
#'       whose persistent homology is to be computed
#'     }
#'     \item{engine}{
#'       the R package or function that will compute persistent homology,
#'       e.g. `"TDA"`
#'     }
#'   }
#'   Double dispatch on the specification category and data class hard-gate
#'   inputs to compatible pairings. An internal helper then seeks a coupling
#'   with the specified filtration and engine. Engine arguments are appended
#'   verbatim to the engine call and must not collide with specification
#'   arguments.
#'
#' @return A [`persistence`][phutil::persistence] object.
#'
#' @example inst/examples/ex-compute-persistence.R
#'
#' @export
compute_persistence <- new_generic(
  "compute_persistence",
  c("object", "data"),
  fun = function(object, data, ...) {
    data <- explicit_dispatch_data(data)
    S7::S7_dispatch()
  }
)

lookup_coupling <- function(
    spec_class,
    data_class,
    filtration,
    engine,
    call = rlang::caller_env()
) {
  spec_class <- S7::as_class(spec_class)
  data_class <- S7::as_class(data_class)
  key <- coupling_key(spec_category(spec_class), data_class, filtration, engine)

  if (! exists(key, envir = .ph_couplings, inherits = FALSE)) {
    cli::cli_abort(
      c(
        "No registered coupling for {.val {S7::S7_class_desc(spec_class)}}",
        " and {.val {S7::S7_class_desc(data_class)}}.",
        "x" = "Filtration: {.val {filtration}}.",
        "x" = "Engine: {.val {engine}}."
      ),
      class = "phreng_error_no_coupling",
      call = call
    )
  }

  get(key, envir = .ph_couplings, inherits = FALSE)
}

# make implicit classes explicit for S7 dispatch
explicit_dispatch_data <- function(data) {
  if (! is.object(data)) {
    data_classes <- class(data)
    if (any(data_classes %in% implicit_dispatch_classes)) {
      attr(data, "class") <- data_classes
    }
  }
  data
}

dispatch_coupling <- function(
    object,
    data,
    data_class,
    ...,
    call = rlang::caller_env()
) {
  rlang::check_dots_empty(call = call)
  coupling <- lookup_coupling(
    S7::S7_class(object),
    data_class,
    object@filtration,
    object@engine,
    call = call
  )
  check_engine(object@engine, call = call)
  if (! is.null(coupling$validate)) {
    coupling$validate(object, data)
  }
  ph_call <- coupling$make_call(object, data, data_expr = quote(data))

  extras <- object@engine_args
  if (is.null(extras)) extras <- list()

  # TDA `library` bug
  defaults <- if (is.function(coupling$engine_default)) {
    coupling$engine_default(object, data)
  } else {
    list()
  }
  if (is.null(defaults)) defaults <- list()
  merged <- utils::modifyList(as.list(defaults), as.list(extras))

  mapped <- names(ph_call)
  mapped <- mapped[nzchar(mapped)]
  collisions <- intersect(names(merged), mapped)
  if (length(collisions) > 0L) {
    cli::cli_abort(
      c(
        "Engine argument(s) collide with spec-mapped arguments.",
        "x" = "Conflicting names: {.val {collisions}}."
      ),
      class = "phreng_error_engine_args_collision",
      call = call
    )
  }
  ph_call <- rlang::call_modify(ph_call, !!! merged)

  res <- rlang::eval_tidy(ph_call, env = rlang::current_env())
  # FIXME: Remove this line once `as_persistence()` accommodates missing values.
  res[is.na(res)] <- Inf
  res <- as_persistence(res)
  attr(res, "phreng_call") <- ph_call
  res
}

method(
  compute_persistence,
  list(PersistenceDistances, class_dist)
) <- function(object, data, ...) {
  dispatch_coupling(
    object,
    data,
    class_dist,
    ...,
    call = rlang::caller_env(2)
  )
}

method(
  compute_persistence,
  list(PersistenceCoordinates, class_matrix)
) <- function(object, data, ...) {
  dispatch_coupling(
    object,
    data,
    class_matrix,
    ...,
    call = rlang::caller_env(2)
  )
}

# REVIEW: Shortcut past registry by converting to known class in method.
method(
  compute_persistence,
  list(PersistenceCoordinates, class_data.frame)
) <- function(object, data, ...) {
  dispatch_coupling(
    object,
    as.matrix(data),
    class_matrix,
    ...,
    call = rlang::caller_env(2)
  )
}

method(
  compute_persistence,
  list(PersistenceGrid, class_array)
) <- function(object, data, ...) {
  dispatch_coupling(
    object,
    data,
    class_array,
    ...,
    call = rlang::caller_env(2)
  )
}

method(
  compute_persistence,
  list(PersistenceWeightedGraph, class_igraph)
) <- function(object, data, ...) {
  dispatch_coupling(
    object,
    data,
    class_igraph,
    ...,
    call = rlang::caller_env(2)
  )
}

method(
  compute_persistence,
  list(PersistenceWeightedGraph, class_network)
) <- function(object, data, ...) {
  dispatch_coupling(
    object,
    data,
    class_network,
    ...,
    call = rlang::caller_env(2)
  )
}

method(
  compute_persistence,
  list(PersistenceWeightedGraph, class_reeb_graph)
) <- function(object, data, ...) {
  dispatch_coupling(
    object,
    data,
    class_reeb_graph,
    ...,
    call = rlang::caller_env(2)
  )
}
