# utils.R
# Utility functions for STATA2Rmarkdown

#' Null-coalescing operator
#' Returns x if not NULL, otherwise y
#' @noRd
`%||%` <- function(x, y) if (!is.null(x)) x else y

#' Safe variable quoting for R code
#'
#' The single-name form of esc_r_name(): the result always parses to exactly
#' that one name, whatever the name contains (a backtick inside it can no
#' longer end the name), and reserved words and names starting with a digit or
#' underscore are quoted. The empty string and NA are refused.
#'
#' @param var Variable name
#' @return Properly quoted variable name
#' @noRd
quote_var <- function(var) {
  stopifnot(is.character(var), length(var) == 1L)
  esc_r_name(var)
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

#' Convert a Stata varlist (possibly containing `*`/`?` wildcards) into the
#' argument string for a `dplyr::select(...)` call.
#'
#' Stata varlists allow wildcards that are NOT valid R: a bare `tot*` parsed as
#' R is a syntax error (`select(tot*)` → "unexpected symbol"), and quoting it
#' (`select("tot*")`) only yields a "column not found" because no column is
#' literally named `tot*`. This helper maps each token to a tidyselect term:
#'   `tot*`   -> starts_with("tot")
#'   `*total` -> ends_with("total")
#'   `a*b`    -> matches("^a.*b$")   (interior wildcard)
#'   `x?y`    -> matches("^x.y$")    (single-char `?`)
#'   `_all`   -> everything()
#'   `plain`  -> "plain"            (literal column name, quoted)
#' Returns a single comma-separated string (no surrounding parens), e.g.
#' `starts_with("tot"), "id"`. Used by drop/keep/summarize converters so the
#' generated select() always parses. (Stata factor `i.`/`c.` prefixes and `-`
#' ranges are handled upstream; this only addresses `*`/`?` globs.)
#' @param vars Character vector of varlist tokens.
#' @return Length-1 character: the select() argument string.
#' @noRd
varlist_to_select_str <- function(vars) {
  if (length(vars) == 0) return('')
  terms <- vapply(vars, function(v) {
    v <- trimws(v)
    if (!nzchar(v)) return(NA_character_)
    if (v == "_all") return("everything()")
    has_glob <- grepl("[*?]", v)
    if (!has_glob) return(paste0('"', v, '"'))
    # Pure trailing `*`: prefix match -> starts_with()
    if (grepl("^[^*?]+\\*$", v)) {
      return(paste0('starts_with("', sub("\\*$", "", v), '")'))
    }
    # Pure leading `*`: suffix match -> ends_with()
    if (grepl("^\\*[^*?]+$", v)) {
      return(paste0('ends_with("', sub("^\\*", "", v), '")'))
    }
    # Anything else with a glob -> matches() with an anchored regex.
    rx <- gsub("\\*", ".*", gsub("\\?", ".", gsub("([.\\\\^$+(){}\\[\\]|])", "\\\\\\1", v)))
    paste0('matches("^', rx, '$")')
  }, character(1))
  terms <- terms[!is.na(terms)]
  paste(terms, collapse = ", ")
}

#' Create output directory with timestamp
#'
#' Creates a timestamped subdirectory for converter output files.
#'
#' @param base_name Base name for the directory.
#' @param output_root Root output directory (default \code{"output"}).
#' @return Path to the created directory.
#' @examples
#' \dontrun{
#' dir <- create_output_dir("my_analysis")
#' dir
#' }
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

#' Emit a string as an R raw-string literal that is safe to embed in generated code
#'
#' R raw strings (R >= 4.0, available since the Depends: R (>= 4.1.0) baseline of
#' this package) preserve backslashes verbatim, which is essential for Windows
#' paths like `\\fs01\home$\hmjung\SL` that would otherwise emit invalid escape
#' sequences (`\h`, `\f`, etc.) and break `parse(text = ...)` of the generated
#' Rmd. This helper picks a delimiter pair that does not collide with any
#' substring of the input.
#'
#' @param x Character string (length 1) to wrap. NA returns "NA".
#' @return A character string containing a parseable R raw-string literal.
#' @noRd
r_string_lit <- function(x) {
  if (is.null(x) || length(x) == 0) return('""')
  if (is.na(x)) return("NA_character_")
  x <- as.character(x)
  # Try common delimiter pairs in order; pick the first whose closing token
  # does not appear inside the payload.
  delims <- list(
    c("(", ")"),
    c("[", "]"),
    c("{", "}"),
    c("<", ">")
  )
  for (d in delims) {
    closer <- paste0(d[2], '"')
    if (!grepl(closer, x, fixed = TRUE)) {
      return(paste0('r"', d[1], x, d[2], '"'))
    }
  }
  # Last resort: dashed raw string with N hyphens until safe.
  for (n in 1:8) {
    pad <- strrep("-", n)
    closer <- paste0(")", pad, '"')
    if (!grepl(closer, x, fixed = TRUE)) {
      return(paste0('r"', pad, '(', x, ')', pad, '"'))
    }
  }
  # Defensive fallback: classical literal with backslashes/quotes escaped.
  esc <- gsub('\\\\', '\\\\\\\\', x)
  esc <- gsub('"', '\\\\"', esc)
  paste0('"', esc, '"')
}
