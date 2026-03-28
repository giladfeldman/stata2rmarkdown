#' @keywords internal
"_PACKAGE"

#' @importFrom glue glue
#' @importFrom haven read_dta
#' @importFrom dplyr %>%
#' @importFrom stringr str_detect str_extract str_replace str_replace_all str_trim
#' @importFrom stats na.omit quantile median sd cor
#' @importFrom utils write.csv
NULL

#' Pipe operator
#'
#' @name %>%
#' @rdname pipe
#' @keywords internal
#' @export
#' @importFrom dplyr %>%
#' @usage lhs \%>\% rhs
NULL

# Package-level environment for internal state
.pkg_env <- new.env(parent = emptyenv())
