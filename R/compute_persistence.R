#' @include aaa.R
#' @include Persistence_classes.R
#' @include register-couplings.R

#' @title Compute Persistent Homology
#'
#' @description This function is an S7 generic which dispatches based on the
#'   user specification and the class of the data. The function standardizes
#'   output by converting it to a `persistence` object.
#'
#' @param object user specification of class [PersistenceDistances],
#'   [PersistenceCoordinates], or [PersistenceGrid]
#' @param data object on which to compute persistent homology, must be of a
#'   class compatible with object
#' @param ... reserved for future engine-specific arguments; currently must be
#'   empty
#'
#' @return class `persistence` object
#' @export
compute_persistence <- new_generic("compute_persistence", c("object", "data"))

# REVIEW: Can we set up conditionals to use an alternative package if the
# requested package is not installed? (Should we do this?)
dispatch_coupling <- function(object, data, data_class, ..., call = rlang::caller_env()) {
  rlang::check_dots_empty(call = call)
  coupling <- lookup_coupling(
    S7::S7_class(object),
    data_class,
    object@filtration,
    object@engine,
    call = call
  )
  check_packages(object)
  if (! is.null(coupling$validate)) {
    coupling$validate(object, data)
  }
  ph_call <- coupling$make_call(object, data, data_expr = quote(data))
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
  list(PersistenceDistances, class_double)
) <- function(object, data, ...) {
  rlang::check_dots_empty(call = rlang::caller_env(2))
  cli::cli_abort(
    c(
      "Data must be a {.cls dist} object for {.fn PersistenceDistances}.",
      "i" = "Use {.fn PersistenceCoordinates} for coordinate matrices, or coerce distance matrices with {.fn as.dist}."
    ),
    class = "phreng_error_bad_data"
  )
}

method(
  compute_persistence,
  list(PersistenceCoordinates, class_double)
) <- function(object, data, ...) {
  dispatch_coupling(
    object,
    data,
    class_double,
    ...,
    call = rlang::caller_env(2)
  )
}

method(
  compute_persistence,
  list(PersistenceGrid, class_double)
) <- function(object, data, ...) {
  dispatch_coupling(
    object,
    data,
    class_double,
    ...,
    call = rlang::caller_env(2)
  )
}
