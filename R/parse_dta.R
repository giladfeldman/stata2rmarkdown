# parse_dta.R
# Parse Stata .DTA data files using haven

#' Parse a Stata .DTA file
#'
#' Reads a Stata \code{.dta} file using \pkg{haven} and extracts variable
#' metadata, value labels, and dataset-level attributes.
#'
#' @param dta_path Path to the .DTA file.
#' @return A list containing \code{data}, \code{metadata}, \code{value_labels},
#'   \code{dataset_label}, \code{n_obs}, \code{n_vars}, and \code{path}.
#' @examples
#' \dontrun{
#' # Parse a Stata .dta file
#' dta_info <- parse_dta("survey_data.dta")
#' dta_info$n_obs
#' dta_info$n_vars
#' head(dta_info$metadata)
#' }
#' @export
parse_dta <- function(dta_path) {
  if (!requireNamespace("haven", quietly = TRUE)) {
    stop("Package 'haven' is required. Install with: install.packages('haven')")
  }

  # Read Stata data file with all metadata preserved
  data <- read_dta(dta_path)

  # Extract variable metadata. Each per-variable attribute extractor MUST
  # return a length-1 scalar so data.frame() can bind it as a column with
  # nrow == length(data). Some .dta files have variables whose `label`
  # attribute is mis-stored as a multi-value vector (haven quirk seen in the
  # wild when value-labels leak into the label slot) — coerce defensively to
  # avoid "arguments imply differing number of rows" errors.
  scalar_chr <- function(x, default = "") {
    if (is.null(x) || length(x) == 0) return(default)
    if (length(x) > 1) return(paste(as.character(x), collapse = "; "))
    as.character(x)
  }
  var_info <- data.frame(
    name = names(data),
    label = vapply(data, function(x) scalar_chr(attr(x, "label")), character(1)),
    type = vapply(data, function(x) {
      if (haven::is.labelled(x)) "labelled" else class(x)[1]
    }, character(1)),
    format = vapply(data, function(x) scalar_chr(attr(x, "format.stata")), character(1)),
    n_missing = vapply(data, function(x) sum(is.na(x)), integer(1)),
    stringsAsFactors = FALSE
  )

  # Extract value labels for each variable
  value_labels <- lapply(data, function(x) {
    labels <- attr(x, "labels")
    if (is.null(labels)) return(NULL)
    data.frame(
      value = unname(labels),
      label = names(labels),
      stringsAsFactors = FALSE
    )
  })
  names(value_labels) <- names(data)

  # Remove NULL entries
  value_labels <- value_labels[!sapply(value_labels, is.null)]

  # Extract dataset label (Stata datasets can have labels)
  dataset_label <- attr(data, "label")
  if (is.null(dataset_label)) dataset_label <- ""

  list(
    data = data,
    metadata = var_info,
    value_labels = value_labels,
    dataset_label = dataset_label,
    n_obs = nrow(data),
    n_vars = ncol(data),
    path = dta_path
  )
}

#' Generate R code to recreate the data loading
#'
#' @param dta_info Result from parse_dta()
#' @param new_path Path to use in generated code
#' @return Character string of R code
generate_data_load_code <- function(dta_info, new_path = "data.dta") {
  glue::glue('
# Load Stata data file
library(haven)
data <- read_dta("{new_path}")

# Dataset overview
# Variables: {dta_info$n_vars}
# Observations: {dta_info$n_obs}
')
}

#' Convert haven labelled variables to appropriate R types
#'
#' @param data Data frame from haven::read_dta()
#' @return Data frame with labelled variables converted
convert_labelled <- function(data) {
  for (col in names(data)) {
    if (haven::is.labelled(data[[col]])) {
      # If it has few unique values, convert to factor; otherwise numeric
      n_unique <- length(unique(na.omit(as.numeric(data[[col]]))))
      if (n_unique <= 20 && !is.null(attr(data[[col]], "labels"))) {
        data[[col]] <- haven::as_factor(data[[col]])
      } else {
        data[[col]] <- as.numeric(data[[col]])
      }
    }
  }
  data
}
