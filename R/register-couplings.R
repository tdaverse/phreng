#' @include aaa.R
#' @include properties.R
#' @include Persistence_classes.R
#' @include package_check.R

class_dist <- new_S3_class("dist")

.ph_couplings <- new.env(parent = emptyenv())

coupling_key <- function(category, data_class, filtration, engine) {
  paste(
    category,
    S7::S7_class_desc(data_class),
    filtration,
    engine,
    sep = "|"
  )
}

spec_category <- function(spec_class) {
  name <- spec_class@name
  if (! startsWith(name, "Persistence")) {
    cli::cli_abort("Cannot derive a category from {.cls {name}}.")
  }
  category <- tolower(sub("^Persistence", "", name))
  if (! nzchar(category)) {
    cli::cli_abort("Cannot derive a non-empty category from {.cls {name}}.")
  }
  category
}

register_coupling <- function(
  spec_class,
  data_class,
  filtration,
  engine,
  recommended,
  make_call,
  validate = NULL
) {
  spec_class <- S7::as_class(spec_class)
  data_class <- S7::as_class(data_class)
  category <- spec_category(spec_class)
  if (! rlang::is_string(filtration)) {
    cli::cli_abort("{.arg filtration} must be a string.")
  }
  if (! rlang::is_string(engine)) {
    cli::cli_abort("{.arg engine} must be a string.")
  }
  if (! rlang::is_bool(recommended)) {
    cli::cli_abort("{.arg recommended} must be TRUE or FALSE.")
  }
  if (! is.function(make_call)) {
    cli::cli_abort("{.arg make_call} must be a function.")
  }
  if (! is.null(validate) && ! is.function(validate)) {
    cli::cli_abort("{.arg validate} must be a function or NULL.")
  }
  key <- coupling_key(category, data_class, filtration, engine)
  if (exists(key, envir = .ph_couplings, inherits = FALSE)) {
    cli::cli_abort(
      "A coupling is already registered for {.val {key}}."
    )
  }

  coupling <- list(
    spec_class = spec_class,
    data_class = data_class,
    category = category,
    filtration = filtration,
    engine = engine,
    recommended = recommended,
    make_call = make_call,
    validate = validate
  )
  assign(key, coupling, envir = .ph_couplings)
  invisible(coupling)
}

ph_couplings <- function() {
  as.list(.ph_couplings, all.names = TRUE)
}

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
        "No registered coupling for {.val {S7::S7_class_desc(spec_class)}} and {.val {S7::S7_class_desc(data_class)}}.",
        "x" = "Filtration: {.val {filtration}}.",
        "x" = "Engine: {.val {engine}}."
      ),
      class = "phreng_error_no_coupling",
      call = call
    )
  }

  get(key, envir = .ph_couplings, inherits = FALSE)
}

validate_grid_data <- function(object, data) {
  if (! (is.matrix(data) || is.array(data))) {
    cli::cli_abort(
      "Data must be a matrix or an array for {.fn PersistenceGrid}.",
      class = "phreng_error_bad_data"
    )
  }
}

validate_coordinates_data <- function(object, data) {
  if (! (is.matrix(data) || is.array(data))) {
    cli::cli_abort(
      "Data must be a matrix or an array for {.fn PersistenceCoordinates}.",
      class = "phreng_error_bad_data"
    )
  }
}

register_coupling(
  spec_class = PersistenceDistances,
  data_class = class_dist,
  filtration = "vietoris_rips",
  engine = "ripserr",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    threshold <- if (is.na(object@max_value)) max(data) else object@max_value
    rlang::call2(
      quote(ripserr::vietoris_rips),
      data_expr,
      max_dim = object@max_dimension,
      threshold = threshold
    )
  }
)

register_coupling(
  spec_class = PersistenceDistances,
  data_class = class_dist,
  filtration = "vietoris_rips",
  engine = "TDA",
  recommended = FALSE,
  make_call = function(object, data, data_expr = quote(data)) {
    library <- if (is.na(object@library)) "Dionysus" else object@library
    maxscale <- if (is.na(object@max_value)) max(data) else object@max_value
    rlang::call2(
      quote(TDA::ripsDiag),
      data_expr,
      library = library,
      maxdimension = object@max_dimension,
      dist = "arbitrary",
      maxscale = maxscale
    )
  }
)

register_coupling(
  spec_class = PersistenceCoordinates,
  data_class = S7::class_double,
  validate = validate_coordinates_data,
  filtration = "vietoris_rips",
  engine = "ripserr",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    threshold <- if (is.na(object@max_value)) max(dist(data)) else object@max_value
    rlang::call2(
      quote(ripserr::vietoris_rips),
      data_expr,
      max_dim = object@max_dimension,
      threshold = threshold
    )
  }
)

register_coupling(
  spec_class = PersistenceCoordinates,
  data_class = S7::class_double,
  validate = validate_coordinates_data,
  filtration = "vietoris_rips",
  engine = "TDA",
  recommended = FALSE,
  make_call = function(object, data, data_expr = quote(data)) {
    library <- if (is.na(object@library)) "GUDHI" else object@library
    maxscale <- if (is.na(object@max_value)) max(dist(data)) else object@max_value
    rlang::call2(
      quote(TDA::ripsDiag),
      data_expr,
      dist = "euclidean",
      library = library,
      maxdimension = object@max_dimension,
      maxscale = maxscale
    )
  }
)

register_coupling(
  spec_class = PersistenceCoordinates,
  data_class = S7::class_double,
  filtration = "alpha",
  engine = "TDA",
  recommended = TRUE,
  validate = validate_coordinates_data,
  make_call = function(object, data, data_expr = quote(data)) {
    fn <- if (NCOL(data) == 3L) {
      quote(TDA::alphaShapeDiag)
    } else {
      quote(TDA::alphaComplexDiag)
    }
    library <- if (is.na(object@library)) "GUDHI" else object@library
    rlang::call2(
      fn,
      data_expr,
      library = library,
      maxdimension = object@max_dimension
    )
  }
)

register_coupling(
  spec_class = PersistenceGrid,
  data_class = S7::class_double,
  filtration = "cubical",
  engine = "ripserr",
  recommended = TRUE,
  validate = validate_grid_data,
  make_call = function(object, data, data_expr = quote(data)) {
    threshold <- if (is.na(object@max_value)) max(dist(data)) else object@max_value
    sublevel <- object@sublevel
    rlang::call2(
      quote(ripserr::cubical),
      data_expr,
      threshold = threshold,
      sublevel = sublevel
    )
  }
)

register_coupling(
  spec_class = PersistenceGrid,
  data_class = S7::class_double,
  filtration = "triangulation",
  engine = "TDA",
  recommended = TRUE,
  validate = validate_grid_data,
  make_call = function(object, data, data_expr = quote(data)) {
    library <- if (is.na(object@library)) "GUDHI" else object@library
    rlang::call2(
      quote(TDA::gridDiag),
      FUNvalues = data_expr,
      library = library,
      sublevel = object@sublevel,
      maxdimension = object@max_dimension
    )
  }
)
