#' @include aaa.R
#' @include properties.R
#' @include Persistence_classes.R
#' @include package_check.R

#' @title Query Available Couplings for Persistent Homology Dispatch
#'
#' @description Query available persistent homology computations, optionally for
#'   specified categories (mathematical object types), filtration constructions,
#'   engines, and supported data classes.
#'
#' @param category Character; a [`Persistence`] category (e.g. `"grid"`).
#' @param data_class Character; a data class (e.g. `"dist"`).
#' @param filtration Character; a `Persistence` filtration (e.g. `"alpha"`).
#' @param engine Character; a `Persistence` engine (e.g. `"TDA"`).
#'
#' @details Compatible combinations of category (mathematical object type),
#'   filtration, engine, and data class ("couplings") are internally registered
#'   to an invisible environment. These functions query that environment for
#'   available couplings; `couplings()` returns their internal key strings,
#'   `show_couplings()` additionally prints them as a tree diagram, and
#'   `registered_couplings()` returns them a data frame.
#'
#' @return A character vector of coupling keys, either visibly (`couplings()`)
#'   or invisibly with a tree diagram to console output (`show_couplings()`), or
#'   a data frame with one row per coupling and columns `category`,
#'   `data_class`, `filtration`, `engine`, and `recommended`.
#'
#' @export
couplings <- function(
    category = NULL,
    data_class = NULL,
    filtration = NULL,
    engine = NULL
) {
  coupling_keys(filter_couplings(category, data_class, filtration, engine))
}

#' @rdname couplings
#' @export
show_couplings <- function(
    category = NULL,
    data_class = NULL,
    filtration = NULL,
    engine = NULL
) {
  records <- filter_couplings(category, data_class, filtration, engine)
  keys <- coupling_keys(records)
  lines <- format_coupling_tree(records)
  cat(lines, sep = "\n")
  invisible(keys)
}

#' @rdname couplings
#' @export
registered_couplings <- function(
    category = NULL,
    data_class = NULL,
    filtration = NULL,
    engine = NULL
) {
  records <- filter_couplings(category, data_class, filtration, engine)
  .registered_couplings <- data.frame(
    category = vapply(
      records,
      function(record) record$category,
      character(1)
    ),
    data_class = vapply(
      records,
      function(record) data_class_label(record$data_class),
      character(1)
    ),
    filtration = vapply(
      records,
      function(record) record$filtration,
      character(1)
    ),
    engine = vapply(
      records,
      function(record) record$engine,
      character(1)
    ),
    recommended = vapply(
      records,
      function(record) record$recommended,
      logical(1)
    ),
    stringsAsFactors = FALSE
  )
  rownames(.registered_couplings) <- NULL
  .registered_couplings
}

# helpers for registering couplings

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
  validate = NULL,
  recommended,
  make_call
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
  if (! is.null(validate) && ! is.function(validate)) {
    cli::cli_abort("{.arg validate} must be a function or NULL.")
  }
  if (! rlang::is_bool(recommended)) {
    cli::cli_abort("{.arg recommended} must be TRUE or FALSE.")
  }
  if (! is.function(make_call)) {
    cli::cli_abort("{.arg make_call} must be a function.")
  }
  key <- coupling_key(category, data_class, filtration, engine)
  if (exists(key, envir = .ph_couplings, inherits = FALSE)) {
    cli::cli_abort(
      "A coupling is already registered for {.val {key}}."
    )
  }

  # ensure unique recommendations
  if (recommended) {
    records <- ph_couplings()
    conflicts <- Filter(function(record) {
      identical(record$filtration, filtration) &&
        identical(
          data_class_label(record$data_class),
          data_class_label(data_class)
        ) &&
        isTRUE(record$recommended) &&
        ! identical(record$engine, engine)
    }, records)
    if (length(conflicts) > 0L) {
      cli::cli_abort(
        c(
          "Only one engine may be recommended for a filtration and data class.",
          "x" = "Filtration: {.val {filtration}}.",
          "x" = "Data class: {.val {data_class_label(data_class)}}.",
          "x" = "Engines: {.val {unique(c(conflicts[[1]]$engine, engine))}}."
        )
      )
    }
  }

  coupling <- list(
    spec_class = spec_class,
    data_class = data_class,
    category = category,
    filtration = filtration,
    engine = engine,
    validate = validate,
    recommended = recommended,
    make_call = make_call
  )
  assign(key, coupling, envir = .ph_couplings)
  invisible(coupling)
}

ph_couplings <- function() {
  as.list(.ph_couplings, all.names = TRUE)
}

# query registered couplings

data_class_label <- function(data_class) {
  desc <- S7::S7_class_desc(data_class)
  desc <- sub("^S3<(.+)>$", "\\1", desc)
  sub("^<(.+)>$", "\\1", desc)
}

filter_couplings <- function(
  category = NULL,
  data_class = NULL,
  filtration = NULL,
  engine = NULL
) {
  filters <- list(
    category = category,
    data_class = data_class,
    filtration = filtration,
    engine = engine
  )
  for (nm in names(filters)) {
    value <- filters[[nm]]
    if (! is.null(value) && ! rlang::is_string(value)) {
      cli::cli_abort("{.arg {nm}} must be a string or NULL.")
    }
  }

  records <- ph_couplings()
  if (length(records) == 0L) return(records)

  keep <- vapply(records, function(record) {
    values <- list(
      category = record$category,
      data_class = data_class_label(record$data_class),
      filtration = record$filtration,
      engine = record$engine
    )
    all(vapply(names(filters), function(nm) {
      is.null(filters[[nm]]) || identical(values[[nm]], filters[[nm]])
    }, logical(1)))
  }, logical(1))

  records <- unname(records[keep])
  if (length(records) == 0L) return(records)

  ord <- order(vapply(records, function(record) {
    paste(
      record$category,
      record$filtration,
      record$engine,
      data_class_label(record$data_class),
      sep = "|"
    )
  }, character(1)))
  records[ord]
}

coupling_keys <- function(records) {
  vapply(records, function(record) {
    coupling_key(
      record$category,
      record$data_class,
      record$filtration,
      record$engine
    )
  }, character(1))
}

check_engine <- function(engine, call = rlang::caller_env()) {
  if (! rlang::is_installed(engine)) {
    cli::cli_abort(
      c(
        paste0(
          "The {.pkg {engine}} package is required",
          " to use the {.val {engine}} engine."
        ),
        "i" = "Install it with {.run install.packages(\"{engine}\")}."
      ),
      class = "phreng_error_missing_package",
      package = engine,
      call = call
    )
  }
}

default_engine <- function(filtration, property) {
  problem <- property$validator(filtration)
  if (! is.null(problem)) {
    cli::cli_abort(problem)
  }

  records <- filter_couplings(filtration = filtration)
  recommended <- Filter(function(record) isTRUE(record$recommended), records)
  if (length(recommended) == 0L) {
    cli::cli_abort(
      c(
        "No recommended engine is registered for the requested filtration.",
        "x" = "Filtration: {.val {filtration}}."
      )
    )
  }
  rec <- recommended[order(coupling_keys(recommended))][[1L]]

  check_engine(rec$engine)

  return(rec$engine)
}

format_coupling_tree <- function(records) {
  if (length(records) == 0L) return("<no couplings>")

  v <- "\u2502"; h <- "\u2500"; l <- "\u2514"; j <- "\u251c"
  branch <- function(last) paste0(if (last) l else j, h, " ")
  pad <- function(last) if (last) "   " else paste0(v, "  ")
  vals <- function(x, f) unique(vapply(x, `[[`, character(1), f))
  pick <- function(x, f, value) Filter(function(r) identical(r[[f]], value), x)

  lines <- character()
  for (cat in vals(records, "category")) {
    lines <- c(lines, cat)
    rec_cat <- pick(records, "category", cat)
    fils <- vals(rec_cat, "filtration")

    for (i in seq_along(fils)) {
      last_fil <- i == length(fils)
      lines <- c(lines, paste0(branch(last_fil), fils[[i]]))
      rec_fil <- pick(rec_cat, "filtration", fils[[i]])
      engs <- vals(rec_fil, "engine")

      for (k in seq_along(engs)) {
        rec_eng <- pick(rec_fil, "engine", engs[[k]])
        classes <- unique(vapply(
          rec_eng,
          function(x) data_class_label(x$data_class),
          character(1)
        ))
        lines <- c(
          lines,
          paste0(
            pad(last_fil),
            branch(k == length(engs)),
            engs[[k]],
            "(",
            paste(classes, collapse = ","),
            ")"
          )
        )
      }
    }
  }

  lines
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

# TODO: Separate above into 'R/registration.R' and below into 'R/couplings.R'.

# register couplings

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
