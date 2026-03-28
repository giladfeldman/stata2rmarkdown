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
#' @export
parse_dta <- function(dta_path) {
  if (!requireNamespace("haven", quietly = TRUE)) {
    stop("Package 'haven' is required. Install with: install.packages('haven')")
  }

  # Read Stata data file with all metadata preserved
  data <- read_dta(dta_path)

  # Extract variable metadata
  var_info <- data.frame(
    name = names(data),
    label = sapply(data, function(x) {
      lbl <- attr(x, "label")
      if (is.null(lbl)) "" else lbl
    }),
    type = sapply(data, function(x) {
      if (haven::is.labelled(x)) {
        "labelled"
      } else {
        class(x)[1]
      }
    }),
    format = sapply(data, function(x) {
      fmt <- attr(x, "format.stata")
      if (is.null(fmt)) "" else fmt
    }),
    n_missing = sapply(data, function(x) sum(is.na(x))),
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
