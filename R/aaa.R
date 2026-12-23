# NB: The S7::`prop<-` re-export is unused so removed; to restore, follow the
# "Managing imports and exports" vignette at
# <https://roxygen2.r-lib.org/articles/namespace.html>.
#' @importFrom phutil as_persistence
#' @export
as_persistence
#' @importFrom S7 new_property
#' @export
new_property
#' @importFrom S7 class_character
#' @export
class_character
#' @importFrom S7 class_double
#' @export
class_double
#' @importFrom S7 new_class
#' @export
new_class
#' @importFrom S7 class_list
#' @export
class_list
#' @importFrom S7 class_logical
#' @export
class_logical
#' @importFrom S7 class_numeric
#' @export
class_numeric
#' @importFrom S7 new_S3_class
#' @export
new_S3_class
#' @importFrom S7 new_generic
#' @export
new_generic
#' @importFrom S7 `method<-`
#' @export
`method<-`

# enable usage of <S7_object>@name in package code
#' @rawNamespace if (getRversion() < "4.3.0") importFrom("S7", "@")
NULL
