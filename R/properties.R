#' @include aaa.R
#'

# parent class properties

max_dimension_type <- new_property(
  class = class_numeric,
  validator = function(value) {
    if (! (rlang::is_scalar_integer(value) ||
          rlang::is_scalar_double(value)) ||
        ! is.finite(value) || value < 0 || value %% 1 != 0) {
      cli::format_inline("must be a non-negative integer, not {.val {value}}.")
    }
  },
  default = 1
)

max_value_type <- new_property(
  class = class_numeric,
  default = NA_real_
)

# specification categories & filtration properties

distances_filtrations <- c(
  "vietoris_rips",
  "hierarchical_cluster"
)

coordinates_filtrations <- c(
  "cech",
  "alpha",
  distances_filtrations
)

grid_filtrations <- c(
  "cubical",
  "triangulation"
)

weighted_graph_filtrations <- c(
  "lower_star"
)

filtration_type_distances <- new_property(
  class = class_character,
  validator = function(value) {
    if (! rlang::is_string(value) || ! value %in% distances_filtrations) {
      cli::format_inline(
        "must be one of {.val {distances_filtrations}}, not {.val {value}}."
      )
    }
  },
  setter = function(self, value) {
    self@filtration <- value
    self
  },

  default = "vietoris_rips"
)

filtration_type_coordinates <- new_property(
  class = class_character,
  validator = function(value) {
    if (! rlang::is_string(value) || ! value %in% coordinates_filtrations) {
      cli::format_inline(
        "must be one of {.val {coordinates_filtrations}}, not {.val {value}}."
      )
    }
  },
  setter = function(self, value) {
    self@filtration <- value
    self
  },

  default = "alpha"
)

filtration_type_grid <- new_property(
  class = class_character,
  validator = function(value) {
    if (! rlang::is_string(value) || ! value %in% grid_filtrations) {
      cli::format_inline(
        "must be one of {.val {grid_filtrations}}, not {.val {value}}."
      )
    }
  },
  setter = function(self, value) {
    self@filtration <- value
    self
  },

  default = "cubical"
)

filtration_type_weighted_graph <- new_property(
  class = class_character,
  validator = function(value) {
    if (! rlang::is_string(value) || ! value %in% weighted_graph_filtrations) {
      cli::format_inline(paste0(
        "must be one of {.val {weighted_graph_filtrations}},",
        " not {.val {value}}."
      ))
    }
  },
  setter = function(self, value) {
    self@filtration <- value
    self
  },

  default = "lower_star"
)

# engine & other implementation properties

engine_validator <- function(value) {
  engines <- sort(unique(vapply(
    ph_couplings(),
    function(record) record$engine,
    character(1L)
  )))
  if (! rlang::is_string(value) || ! value %in% engines) {
    cli::format_inline(
      "must be one of {.val {engines}}, not {.val {value}}."
    )
  }
}

engine_type <- new_property(
  class = class_character,
  validator = engine_validator,
  default = "TDA"
)

engine_args_type <- new_property(
  class = class_list,
  default = quote(list()),
  validator = function(value) {
    if (! is.list(value)) {
      return(cli::format_inline(
        "must be a named list, not {.obj_type_friendly {value}}."
      ))
    }
    nms <- names(value)
    if (
      length(value) > 0L &&
      (is.null(nms) || anyNA(nms) || any(! nzchar(nms)))
    ) {
      return(cli::format_inline(
        "must be a list with non-empty names."
      ))
    }
    if (anyDuplicated(nms) > 0L) {
      dups <- unique(nms[duplicated(nms)])
      return(cli::format_inline(
        "must not have duplicate names: {.val {dups}}."
      ))
    }
    NULL
  }
)

# TODO: Support {proxy} metrics.
distance_metrics <- c(
  "euclidean",
  "maximum",
  "manhattan",
  "canberra",
  "binary",
  "minkowski"
)

distance_metric_type <- new_property(
  class = class_character,
  validator = function(value) {
    if (length(value) != 1L || ! (value %in% distance_metrics)) {
      cli::format_inline(
        "must be one of {.val {distance_metrics}}, not {.val {value}}."
      )
    }
  },
  default = "euclidean"
)

# additional parameter properties

# FIXME: Make this character-valued, per best practices.
# (Need then to decide on a name; `direction`? `regions`?)
sublevel_type <- new_property(
  class = class_logical,
  validator = function(value) {
    if (! rlang::is_bool(value)) {
      cli::format_inline("must be either {.code TRUE} or {.code FALSE}.")
    }
  },
  default = TRUE
)
