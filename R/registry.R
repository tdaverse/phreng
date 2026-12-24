#' @include couplings.R
#'

if_na_then <- function(x, y) {
  if (is.na(x)) y else x
}

class_dist <- new_S3_class("dist")
class_array <- new_S3_class("array")
class_matrix <- new_S3_class("matrix")
class_data.frame <- new_S3_class("data.frame")
class_igraph <- new_S3_class("igraph")
class_network <- new_S3_class("network")
class_reeb_graph <- new_S3_class("reeb_graph")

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
      d = data_expr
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
  data_class = class_dist,
  filtration = "vietoris_rips",
  engine = "TDA",
  recommended = FALSE,
  engine_default = function(object, data) {
    if (object@max_dimension > 1L) list(library = "Dionysus") else list()
  },
  make_call = function(object, data, data_expr = quote(data)) {
    maxscale <- if_na_then(object@max_value, max(data))
    rlang::call2(
      quote(TDA::ripsDiag),
      data_expr,
      maxdimension = object@max_dimension,
      dist = "arbitrary",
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
      quote(stats::dist),
      data_expr,
      method = object@distance_metric
    )
    rlang::call2(
      quote(stats::hclust),
      d = dist_data_expr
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
      quote(stats::dist),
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
  engine_default = function(object, data) {
    if (object@max_dimension > 1L) list(library = "Dionysus") else list()
  },
  make_call = function(object, data, data_expr = quote(data)) {
    dist_data_expr <- rlang::call2(
      quote(stats::dist),
      data_expr,
      method = object@distance_metric
    )
    maxscale <- if_na_then(object@max_value, max(dist(data)))
    rlang::call2(
      quote(TDA::ripsDiag),
      dist_data_expr,
      dist = "arbitrary",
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
    rlang::call2(
      fn,
      data_expr,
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
  validate = function(object, data) {
    if (identical(object@level_set, "superlevel") &&
        utils::packageVersion("ripserr") < "2.0.0") {
      cli::cli_abort(
        c(
          "Superlevel cubical filtrations require {.pkg ripserr} (>= 2.0.0).",
          "i" = paste0(
            "Install a newer version of {.pkg ripserr}, or use the",
            " {.val triangulation} filtration with the {.pkg TDA} engine."
          )
        ),
        class = "phreng_error_ripserr_version"
      )
    }
  },
  make_call = function(object, data, data_expr = quote(data)) {
    threshold <- if_na_then(object@max_value, max(dist(data)))
    level_arg <- if (utils::packageVersion("ripserr") >= "2.0.0") {
      list(level_set = object@level_set)
    } else {
      list()
    }
    rlang::call2(
      quote(ripserr::cubical),
      data_expr,
      threshold = threshold,
      !!! level_arg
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
    rlang::call2(
      quote(TDA::gridDiag),
      FUNvalues = data_expr,
      sublevel = identical(object@level_set, "sublevel"),
      maxdimension = object@max_dimension
    )
  }
)

# weighted graphs

register_coupling(
  spec_class = PersistenceWeightedGraph,
  data_class = class_igraph,
  filtration = "lower_star",
  engine = "rgph",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    rlang::call2(
      quote(rgph::reeb_graph_persistence),
      data_expr,
      scale = "value",
      sublevel = identical(object@level_set, "sublevel")
    )
  }
)

register_coupling(
  spec_class = PersistenceWeightedGraph,
  data_class = class_network,
  filtration = "lower_star",
  engine = "rgph",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    rlang::call2(
      quote(rgph::reeb_graph_persistence),
      data_expr,
      scale = "value",
      sublevel = identical(object@level_set, "sublevel")
    )
  }
)

register_coupling(
  spec_class = PersistenceWeightedGraph,
  data_class = class_reeb_graph,
  filtration = "lower_star",
  engine = "rgph",
  recommended = TRUE,
  make_call = function(object, data, data_expr = quote(data)) {
    rlang::call2(
      quote(rgph::reeb_graph_persistence),
      data_expr,
      scale = "value",
      sublevel = identical(object@level_set, "sublevel")
    )
  }
)
