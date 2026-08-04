# R-0010: the generated .Rmd setup chunk must install a GLOBAL knitr error hook
# that downgrades KNOWN infrastructure errors (missing package, object-not-found,
# could-not-find-function, etc.) to friendly HTML info-notes so a single failing
# chunk does not make the whole knitted report look broken. UNKNOWN errors still
# surface verbatim. Ported from JAMOVItoRmarkdown, with patterns generalized for
# the fixest/modelsummary/tidyverse pipeline (no jmv-specific patterns).

# Extract the body of the ```{r setup, include=FALSE}``` chunk from a rendered
# .Rmd as a single string of R code, so we can parse() it.
extract_setup_chunk <- function(rmd_lines) {
  start <- grep("^```\\{r setup", rmd_lines)
  expect_length(start, 1L)
  # First fence-close at-or-after the opening fence
  rest <- rmd_lines[(start[1] + 1L):length(rmd_lines)]
  close_rel <- grep("^```\\s*$", rest)[1]
  expect_true(!is.na(close_rel))
  paste(rest[seq_len(close_rel - 1L)], collapse = "\n")
}

# Drive the full pipeline to produce a real .Rmd, return its lines.
generate_rmd_lines <- function() {
  do_text <- 'use "no_such_file_xyz.dta", clear\nsummarize price\nregress price mpg\n'
  tmp_do <- tempfile(fileext = ".do")
  writeLines(do_text, tmp_do)
  on.exit(unlink(tmp_do), add = TRUE)

  parsed <- parse_do(tmp_do)
  converted <- convert_all_commands(parsed, NULL)
  out_dir <- tempfile()
  dir.create(out_dir, recursive = TRUE)
  result <- generate_rmd(
    dta_data = NULL,
    dta_path = NULL,
    parsed_syntax = parsed,
    converted_code = converted,
    output_dir = out_dir,
    base_name = "knitr_hook_test"
  )
  lines <- readLines(result$rmd_path)
  unlink(out_dir, recursive = TRUE)
  lines
}

test_that("generated setup chunk installs a global knitr error hook", {
  rmd <- generate_rmd_lines()
  rmd1 <- paste(rmd, collapse = "\n")
  # The hook must be registered
  expect_match(rmd1, "knit_hooks\\$set\\(error", fixed = FALSE)
  # Generic infrastructure patterns present; NO jmv-specific patterns
  expect_match(rmd1, "there is no package called", fixed = TRUE)
  expect_match(rmd1, "could not find function", fixed = TRUE)
  expect_match(rmd1, "object '.*' not found", fixed = TRUE)
  expect_match(rmd1, "loadNamespace", fixed = TRUE)
  # Known errors -> bootstrap info alert; unknown errors -> verbatim <pre><code>
  expect_match(rmd1, 'alert alert-info', fixed = TRUE)
  expect_match(rmd1, "<pre><code>", fixed = TRUE)
  # Must NOT carry over jmv-specific patterns from the JAMOVI source
  expect_false(grepl("var\\(x\\) on a factor", rmd1))
  expect_false(grepl("not present in the dataset", rmd1))
})

test_that("extracted setup chunk parses as valid R (escaping is correct)", {
  rmd <- generate_rmd_lines()
  setup_code <- extract_setup_chunk(rmd)
  # The hook body must be inside the extracted setup chunk
  expect_match(setup_code, "knit_hooks\\$set\\(error")
  # And the whole chunk must be syntactically valid R
  expect_silent(parse(text = setup_code))
})

test_that("existing setup-chunk infrastructure is preserved alongside the hook", {
  rmd <- generate_rmd_lines()
  setup_code <- extract_setup_chunk(rmd)
  # Pre-existing lines that must remain
  expect_match(setup_code, "knitr::opts_chunk\\$set")
  expect_match(setup_code, "error = TRUE")
  expect_match(setup_code, "library\\(fixest\\)")
  expect_match(setup_code, "library\\(dplyr\\)")
  expect_match(setup_code, "setFixest_notes\\(FALSE\\)")
  expect_match(setup_code, "resolve_dta <- function")
  # Whole chunk still parses with everything together
  expect_silent(parse(text = setup_code))
})
