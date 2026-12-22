#' @include aaa.R
#' @include couplings.R
#'

if_na_then <- function(x, y) {
  if (is.na(x)) y else x
}

class_dist <- new_S3_class("dist")
class_array <- new_S3_class("array")
class_matrix <- new_S3_class("matrix")

implicit_dispatch_classes <- c("array", "matrix")

# distances

register_coupling(
  spec_class = PersistenceDistances,
  data_class = class_dist,
  filtration = "hierarchical_cluster",
  engine = "hclust",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    rlang::call2(
      quote(stats::hclust),
      d = data_expr,
      method = object@agglomeration
    )
  }
)

register_coupling(
  spec_class = PersistenceDistances,
  data_class = class_matrix,
  filtration = "hierarchical_cluster",
  engine = "hclust",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    dist_data_expr <- rlang::call2(quote(stats::as.dist), data_expr)
    rlang::call2(
      quote(stats::hclust),
      d = dist_data_expr,
      method = object@agglomeration
    )
  }
)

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
  data_class = class_matrix,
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
  data_class = class_matrix,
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

# coordinates

register_coupling(
  spec_class = PersistenceCoordinates,
  data_class = class_matrix,
  filtration = "hierarchical_cluster",
  engine = "hclust",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    dist_data_expr <- rlang::call2(
      stats::dist,
      data_expr,
      method = object@distance_metric
    )
    rlang::call2(
      quote(stats::hclust),
      d = dist_data_expr,
      method = object@agglomeration
    )
  }
)

register_coupling(
  spec_class = PersistenceCoordinates,
  data_class = class_matrix,
  filtration = "vietoris_rips",
  engine = "ripserr",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    dist_data_expr <- rlang::call2(
      stats::dist,
      data_expr,
      method = object@distance_metric
    )
    threshold <- if_na_then(object@max_value, max(dist(data)))
    rlang::call2(
      quote(ripserr::vietoris_rips),
      dist_data_expr,
      max_dim = object@max_dimension,
      threshold = threshold
    )
  }
)

register_coupling(
  spec_class = PersistenceCoordinates,
  data_class = class_matrix,
  filtration = "vietoris_rips",
  engine = "TDA",
  recommended = FALSE,
  make_call = function(object, data, data_expr = quote(data)) {
    dist_data_expr <- rlang::call2(
      stats::dist,
      data_expr,
      method = object@distance_metric
    )
    library <- if_na_then(object@library, "Dionysus")
    maxscale <- if_na_then(object@max_value, max(dist(data)))
    rlang::call2(
      quote(TDA::ripsDiag),
      dist_data_expr,
      dist = "arbitrary",
      library = library,
      maxdimension = object@max_dimension,
      maxscale = maxscale
    )
  }
)

register_coupling(
  spec_class = PersistenceCoordinates,
  data_class = class_matrix,
  filtration = "alpha",
  engine = "TDA",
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

# grid

register_coupling(
  spec_class = PersistenceGrid,
  data_class = class_array,
  filtration = "cubical",
  engine = "ripserr",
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
  data_class = class_array,
  filtration = "triangulation",
  engine = "TDA",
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
