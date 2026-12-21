#' @include aaa.R
#' @include couplings.R
#'

if_na_then <- function(x, y) {
  if (is.na(x)) y else x
}

class_dist <- new_S3_class("dist")

register_coupling(
  spec_class = PersistenceDistances,
  data_class = class_dist,
  filtration = "vietoris_rips",
  engine = "ripserr",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    threshold <- if_na_then(object@max_value, max(data))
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
  data_class = S7::class_double,
  filtration = "vietoris_rips",
  engine = "ripserr",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    # TODO: Change default to `Inf`.
    threshold <- if_na_then(object@max_value, max(dist(data)))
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
    library <- if_na_then(object@library, "Dionysus")
    maxscale <- if_na_then(object@max_value, max(data))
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
  spec_class = PersistenceDistances,
  data_class = S7::class_double,
  filtration = "vietoris_rips",
  engine = "TDA",
  recommended = FALSE,
  make_call = function(object, data, data_expr = quote(data)) {
    library <- if_na_then(object@library, "Dionysus")
    maxscale <- if_na_then(object@max_value, max(dist(data)))
    rlang::call2(
      quote(TDA::ripsDiag),
      data_expr,
      library = library,
      maxdimension = object@max_dimension,
      dist = "euclidean",
      maxscale = maxscale
    )
  }
)

# TODO: Revise VR couplings to class 'double' to accept & use distance metric.

register_coupling(
  spec_class = PersistenceCoordinates,
  data_class = S7::class_double,
  filtration = "vietoris_rips",
  engine = "ripserr",
  validate = validate_coordinates_data,
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    dist_data_call <- rlang::call2(
      stats::dist,
      data_expr,
      method = object@distance_metric
    )
    threshold <- if_na_then(object@max_value, max(dist(data)))
    rlang::call2(
      quote(ripserr::vietoris_rips),
      dist_data_call,
      max_dim = object@max_dimension,
      threshold = threshold
    )
  }
)

register_coupling(
  spec_class = PersistenceCoordinates,
  data_class = S7::class_double,
  filtration = "vietoris_rips",
  engine = "TDA",
  validate = validate_coordinates_data,
  recommended = FALSE,
  make_call = function(object, data, data_expr = quote(data)) {
    dist_data_call <- rlang::call2(
      stats::dist,
      data_expr,
      method = object@distance_metric
    )
    library <- if_na_then(object@library, "Dionysus")
    maxscale <- if_na_then(object@max_value, max(dist(data)))
    rlang::call2(
      quote(TDA::ripsDiag),
      dist_data_call,
      dist = "arbitrary",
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
  validate = validate_coordinates_data,
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    fn <- if (NCOL(data) == 3L) {
      quote(TDA::alphaShapeDiag)
    } else {
      quote(TDA::alphaComplexDiag)
    }
    library <- if_na_then(object@library, "GUDHI")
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
  validate = validate_grid_data,
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    threshold <- if_na_then(object@max_value, max(dist(data)))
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
  validate = validate_grid_data,
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    library <- if_na_then(object@library, "GUDHI")
    rlang::call2(
      quote(TDA::gridDiag),
      FUNvalues = data_expr,
      library = library,
      sublevel = object@sublevel,
      maxdimension = object@max_dimension
    )
  }
)
