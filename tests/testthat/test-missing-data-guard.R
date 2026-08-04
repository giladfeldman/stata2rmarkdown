# H7: per-scope missing-data guard — `use`, `sysuse`, `merge`, `append` must
# wrap resolve_dta() in tryCatch and emit a "Missing data:" markdown note when
# resolution fails. Subsequent chunks short-circuit via the is.null(data) gate
# emitted in render_*_chunk (covered by render-side tests).

test_that("convert_use wraps resolve_dta in tryCatch with Missing data note", {
  p <- parse_single_stata_command('use "markups_firmdata.dta", clear')
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "tryCatch")
  expect_match(r$r_code, "resolve_dta")
  expect_match(r$r_code, "Missing data:")
  expect_match(r$r_code, "markups_firmdata\\.dta")
  # Must leave `data` set to NULL on failure so downstream chunks short-circuit
  expect_match(r$r_code, "NULL")
})

test_that("convert_sysuse source defines a Missing data tryCatch path (defensive)", {
  # sysuse currently routes through SKIP_COMMANDS at convert_stata_to_r dispatch
  # time, so convert_sysuse() is reached only when called directly. We test the
  # function in isolation so the guard remains in place if SKIP_COMMANDS is
  # later relaxed (mirroring the cd-guard pattern across all data-loaders).
  p <- list(variables = list(filename = "auto"), body = "auto", options = list())
  r <- convert_sysuse(p, NULL)
  expect_match(r$r_code, "tryCatch")
  expect_match(r$r_code, "resolve_dta")
  expect_match(r$r_code, "Missing data:")
  expect_match(r$r_code, "auto\\.dta")
})

test_that("convert_merge wraps using-file in tryCatch and gates merge", {
  p <- parse_single_stata_command('merge 1:1 id using "lookup.dta"')
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "tryCatch")
  expect_match(r$r_code, "Missing data:")
  expect_match(r$r_code, "lookup\\.dta")
  # Merge must be gated on is.null(merge_data)
  expect_match(r$r_code, "if \\(!is\\.null\\(merge_data\\)\\)")
})

test_that("convert_append wraps using-file in tryCatch and gates append", {
  p <- parse_single_stata_command('append using "wave2.dta"')
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "tryCatch")
  expect_match(r$r_code, "Missing data:")
  expect_match(r$r_code, "wave2\\.dta")
  expect_match(r$r_code, "if \\(!is\\.null\\(append_data\\)\\)")
})

test_that("end-to-end: use of missing .dta -> Rmd contains markdown skip note", {
  # Build a minimal .do that references a non-existent .dta and run the full
  # converter pipeline. The generated Rmd must contain the "Missing data:"
  # marker and the per-chunk is.null(data) short-circuit so subsequent
  # analyses skip cleanly rather than erroring.
  do_text <- 'use "no_such_file_xyz.dta", clear\nsummarize price\nregress price mpg\n'
  tmp_do <- tempfile(fileext = ".do")
  writeLines(do_text, tmp_do)
  on.exit(unlink(tmp_do), add = TRUE)

  parsed <- parse_do(tmp_do)
  converted <- convert_all_commands(parsed, NULL)
  out_dir <- tempfile()
  dir.create(out_dir, recursive = TRUE)
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
  result <- generate_rmd(
    dta_data = NULL,
    dta_path = NULL,
    parsed_syntax = parsed,
    converted_code = converted,
    output_dir = out_dir,
    base_name = "missing_data_test"
  )
  rmd <- paste(readLines(result$rmd_path), collapse = "\n")

  # The Rmd source must contain the missing-data note (emitted at knit time)
  expect_match(rmd, "Missing data:")
  expect_match(rmd, "no_such_file_xyz\\.dta")
  # And the per-chunk gate so summarize / regress skip cleanly
  expect_match(rmd, "is\\.null\\(data\\)")
  expect_match(rmd, "skipped")
})

# §4 (parallel-empty / r(601) abort): emitted `use` / `sysuse` chunks must
# call knitr::knit_exit() when resolution fails, so downstream analysis
# chunks never render. Without this, chunks with invalid R syntax (Stata
# wildcards leaking into case_when, extended-missing tokens, etc.) cascade
# parse errors against an empty data frame.

test_that("convert_use emits knitr::knit_exit() after a failed load", {
  p <- parse_single_stata_command('use "no_such_file_xyz.dta", clear')
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "knitr::knit_exit\\(\\)")
  expect_match(r$r_code, "if \\(is\\.null\\(data\\)\\) knitr::knit_exit")
})

test_that("convert_sysuse emits knitr::knit_exit() after a failed load", {
  p <- list(variables = list(filename = "auto"), body = "auto", options = list())
  r <- convert_sysuse(p, NULL)
  expect_match(r$r_code, "knitr::knit_exit\\(\\)")
  expect_match(r$r_code, "if \\(is\\.null\\(data\\)\\) knitr::knit_exit")
})
