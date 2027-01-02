#' Convert a Stata .do File to R Markdown
#'
#' High-level function that reads a Stata .do file, optionally loads a .dta
#' data file, converts all commands to R code, and generates a self-contained
#' R Markdown document.
#'
#' @param do_path Path to the Stata .do file.
#' @param dta_path Optional path to a .dta data file. If provided, the data
#'   is loaded via \code{\link[haven]{read_dta}} and used for variable metadata.
#' @param output_dir Directory for output files. Created if it doesn't exist.
#'   Defaults to a timestamped subdirectory under \code{"output/"}.
#' @param base_name Base name for output files. Defaults to the .do file name
#'   without extension.
#' @param include_original Logical. If \code{TRUE} (default), original Stata
#'   syntax is included as foldable code blocks in the output.
#' @param match_stata_se Logical. If \code{TRUE} (default), robust standard
#'   errors use HC1 to match Stata's default.
#' @param render_html Logical. If \code{TRUE} (default), the .Rmd is rendered
#'   to HTML via \code{\link[rmarkdown]{render}}.
#'
#' @return A list with components:
#'   \describe{
#'     \item{rmd_path}{Path to the generated .Rmd file.}
#'     \item{html_path}{Path to the rendered HTML (or \code{NULL} if not rendered).}
#'     \item{data_path}{Path to the saved .rds data file (or \code{NULL}).}
#'     \item{parsed}{List of parsed Stata commands.}
#'     \item{converted}{List of converted R code blocks.}
#'     \item{coverage}{Numeric. Percentage of commands for which R code was written.
#'       It does not say the conversion is complete: read \code{status}.}
#'     \item{status}{One of \code{"complete"}, \code{"partial"}, \code{"unrendered"},
#'       \code{"failed"}, \code{"empty"}, derived from the conversion ledger and from
#'       the rendered report (see \code{\link{conversion_result}}).}
#'     \item{ok}{\code{TRUE} only when \code{status} is \code{"complete"}: every command,
#'       weight, \code{if}, \code{in}, by-prefix and option was converted, the report
#'       rendered, and no analysis failed while it was produced.}
#'     \item{conversion}{The full result from \code{\link{conversion_result}}, with
#'       one entry per directive.}
#'   }
#'
#' @examples
#' \dontrun{
#' # Convert a .do file without data
#' result <- convert_do_to_rmd("analysis.do")
#'
#' # Convert with data file
#' result <- convert_do_to_rmd("analysis.do", dta_path = "data.dta")
#'
#' # Convert without rendering HTML
#' result <- convert_do_to_rmd("analysis.do", render_html = FALSE)
#' }
#'
#' @export
convert_do_to_rmd <- function(do_path,
                               dta_path = NULL,
                               output_dir = NULL,
                               base_name = NULL,
                               include_original = TRUE,
                               match_stata_se = TRUE,
                               render_html = TRUE) {

  if (!file.exists(do_path)) {
    stop("File not found: ", do_path, call. = FALSE)
  }

  # A data file that was named and is not there used to be ignored: the
  # report was then built without data and still returned as a success.
  if (!is.null(dta_path) && !(is.character(dta_path) && length(dta_path) == 1L && file.exists(dta_path))) {
    stop("Data file not found: ", paste(as.character(dta_path), collapse = " "), call. = FALSE)
  }

  # The report title shows the .do file's own name. The file stem on disk is
  # derived from it with every character that is not safe in a file name or in
  # generated code replaced, so an odd file name still converts.
  title_name <- tools::file_path_sans_ext(basename(do_path))
  if (is.null(base_name)) {
    base_name <- gsub("[/\\\\:*?\"<>|`[:cntrl:]]", "_", title_name)
    if (!nzchar(trimws(base_name)) || grepl("^\\.+$", trimws(base_name))) base_name <- "stata_conversion"
  }
  .s2r_check_base_name(base_name)

  if (is.null(output_dir)) {
    output_dir <- file.path("output",
                            paste0(format(Sys.time(), "%Y-%m-%d-%H-%M-%S"), "-", base_name))
  }

  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  # Step 1: Parse .dta if provided
  dta_info <- NULL
  if (!is.null(dta_path) && file.exists(dta_path)) {
    dta_info <- parse_dta(dta_path)
    message(sprintf("Loaded .dta: %d vars, %d obs", dta_info$n_vars, dta_info$n_obs))
  }

  # Step 2: Parse .do file
  parsed <- parse_do(do_path)
  message(sprintf("Parsed %d commands from %s", length(parsed), basename(do_path)))

  # Step 3: Convert commands, and record what became of every directive
  converted <- convert_all_commands(parsed, dta_info)
  ledger <- build_conversion_ledger(converted)

  n_total <- length(converted)
  n_skip <- sum(vapply(converted, function(x) isTRUE(x$skip), logical(1)))
  n_conv <- sum(vapply(converted, function(x) {
    !isTRUE(x$skip) && !grepl("^Unsupported:", as.character(x$analysis_type))
  }, logical(1)))
  actionable <- n_total - n_skip
  coverage <- if (actionable > 0) round(n_conv / actionable * 100, 1) else 100

  message(sprintf("Converted %d/%d commands (%.1f%%)", n_conv, actionable, coverage))

  # Step 4: Save data if available
  data_path <- NULL
  if (!is.null(dta_info)) {
    data_path <- file.path(output_dir, paste0(base_name, ".rds"))
    saveRDS(dta_info$data, data_path)
    tryCatch({
      utils::write.csv(dta_info$data,
                        file.path(output_dir, paste0(base_name, "_data.csv")),
                        row.names = FALSE)
    }, error = function(e) NULL)
  }

  # Step 5: Generate RMarkdown
  options <- list(
    include_original = include_original,
    match_stata_se = match_stata_se
  )

  rmd_result <- generate_rmd(
    dta_data = dta_info,
    dta_path = dta_path,
    parsed_syntax = parsed,
    converted_code = converted,
    output_dir = output_dir,
    options = options,
    base_name = base_name,
    report_title = title_name,
    ledger = ledger
  )

  # Step 6: Render HTML
  html_path <- NULL
  if (render_html) {
    html_path <- tryCatch({
      rmarkdown::render(
        rmd_result$rmd_path,
        output_dir = output_dir,
        quiet = TRUE,
        envir = new.env(parent = globalenv())   # nothing passes from one report into the next
      )
    }, error = function(e) {
      warning("HTML rendering failed: ", e$message,
              "\nThe .Rmd file is still available.", call. = FALSE)
      NULL
    })
  }

  # Step 7: Derive the status. It is never set by hand: it follows from the
  # ledger and from what the rendered report says about its own chunks.
  conversion <- conversion_outcome(ledger, html_path = html_path, render_attempted = render_html)
  message(sprintf("Conversion status: %s", conversion$status))

  list(
    rmd_path = rmd_result$rmd_path,
    html_path = html_path,
    data_path = data_path,
    parsed = parsed,
    converted = converted,
    coverage = coverage,
    status = conversion$status,
    ok = conversion$ok,
    conversion = conversion
  )
}
