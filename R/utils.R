# utils.R
# Utility functions for STATA2Rmarkdown

#' Null-coalescing operator
#' Returns x if not NULL, otherwise y
#' @noRd
`%||%` <- function(x, y) if (!is.null(x)) x else y

#' Safe variable quoting for R code
#' Backticks variable names with special characters
#'
#' @param var Variable name
#' @return Properly quoted variable name
#' @noRd
quote_var <- function(var) {
  if (grepl("[^a-zA-Z0-9_.]", var) || grepl("^[0-9]", var)) {
    paste0("`", var, "`")
  } else {
    var
  }
}

#' Build a c() string from variable names for generated R code
#'
#' @param vars Character vector of variable names
#' @return String like c("var1", "var2", "var3")
#' @noRd
make_vars_str <- function(vars) {
  if (length(vars) == 0) return('c()')
  if (length(vars) == 1) return(paste0('"', vars, '"'))
  paste0('c(', paste0('"', vars, '"', collapse = ', '), ')')
}

#' Create output directory with timestamp
#'
#' Creates a timestamped subdirectory for converter output files.
#'
#' @param base_name Base name for the directory.
#' @param output_root Root output directory (default \code{"output"}).
#' @return Path to the created directory.
#' @export
create_output_dir <- function(base_name, output_root = "output") {
  timestamp <- format(Sys.time(), "%Y-%m-%d-%H-%M-%S")
  dir_name <- paste0(timestamp, "-", gsub("[^a-zA-Z0-9_-]", "_", base_name))
  dir_path <- file.path(output_root, dir_name)
  dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
  dir_path
}

#' Validate that required columns exist in data
#'
#' @param data Data frame
#' @param vars Required variable names (case-insensitive match)
#' @return TRUE if all exist, error otherwise
#' @noRd
validate_vars <- function(data, vars) {
  data_names <- tolower(names(data))
  vars_lower <- tolower(vars)
  missing <- vars[!vars_lower %in% data_names]
  if (length(missing) > 0) {
    stop(paste("Variables not found in data:", paste(missing, collapse = ", ")))
  }
  TRUE
}

#' Convert factor/labelled to numeric if possible
#' Handles haven labelled variables from .dta files
#'
#' @param x Vector
#' @return Numeric vector
#' @noRd
safe_as_numeric <- function(x) {
  if (haven::is.labelled(x)) {
    x <- as.numeric(x)
  } else if (is.factor(x)) {
    x <- as.numeric(as.character(x))
  } else if (is.character(x)) {
    x <- suppressWarnings(as.numeric(x))
  }
  x
}

#' Normalize Stata variable names for R
#' Stata is case-preserving but case-insensitive
#'
#' @param x Character vector of variable names
#' @return Cleaned variable names safe for R
#' @noRd
normalize_stata_names <- function(x) {
  if (is.null(x)) return(x)
  # Stata preserves case (unlike SPSS which is always uppercase)
  # Replace special chars with underscores (Stata convention, not dots)
  x <- gsub("[^a-zA-Z0-9_]", "_", x)
  # Add X prefix if starts with number
  x <- ifelse(grepl("^[0-9]", x), paste0("X", x), x)
  x
}

#' Log message with timestamp
#'
#' @param msg Message to log
#' @param level Log level (INFO, WARN, ERROR)
#' @noRd
log_message <- function(msg, level = "INFO") {
  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  cat(sprintf("[%s] %s: %s\n", timestamp, level, msg))
}

#' Trim whitespace and collapse multiple spaces
#'
#' @param x Character string
#' @return Cleaned string
#' @noRd
clean_whitespace <- function(x) {
  x <- trimws(x)
  gsub("\\s+", " ", x)
}
