# Windows-path R-string escape: Stata `cd "\\fs01\..."`, `use "C:\..."`, etc.
# must emit into the generated Rmd as parseable R. Plain double-quoted string
# literals would interpret `\h`, `\f`, etc. as invalid escape sequences and
# break parse(text = ...) of the rendered chunk. Fix: emit paths as R raw
# strings via r_string_lit().

# Helper: every emitted r_code must be parseable as R syntax
expect_parseable <- function(r_code) {
  expect_silent(parse(text = r_code))
}

test_that("r_string_lit emits parseable R raw strings for Windows paths", {
  unc <- "\\\\fs01\\home$\\hmjung\\SL"            # literal \\fs01\home$\hmjung\SL
  drive <- "C:\\data\\file.dta"                    # literal C:\data\file.dta
  posix <- "/home/user/data.dta"
  with_paren <- "C:\\path\\(weird)\\file.dta"

  expect_silent(parse(text = paste0("x <- ", r_string_lit(unc))))
  expect_silent(parse(text = paste0("x <- ", r_string_lit(drive))))
  expect_silent(parse(text = paste0("x <- ", r_string_lit(posix))))
  expect_silent(parse(text = paste0("x <- ", r_string_lit(with_paren))))

  # Round-trip: evaluating the literal recovers the original character value
  expect_identical(eval(parse(text = r_string_lit(unc))), unc)
  expect_identical(eval(parse(text = r_string_lit(drive))), drive)
  expect_identical(eval(parse(text = r_string_lit(posix))), posix)
  expect_identical(eval(parse(text = r_string_lit(with_paren))), with_paren)
})

test_that("convert_cd emits parseable R for Windows UNC paths", {
  p <- parse_single_stata_command('cd "\\\\fs01\\home$\\hmjung\\SL"')
  r <- convert_stata_to_r(p, NULL)
  expect_parseable(r$r_code)
})

test_that("convert_cd emits parseable R for Windows drive paths", {
  p <- parse_single_stata_command('cd "C:\\data\\file"')
  r <- convert_stata_to_r(p, NULL)
  expect_parseable(r$r_code)
})

test_that("convert_cd still emits parseable R for POSIX paths", {
  p <- parse_single_stata_command('cd "/home/user"')
  r <- convert_stata_to_r(p, NULL)
  expect_parseable(r$r_code)
})

test_that("convert_use emits parseable R for Windows UNC paths", {
  p <- parse_single_stata_command(
    'use "\\\\fs01\\home$\\hmjung\\SL\\full.dta", clear'
  )
  r <- convert_stata_to_r(p, NULL)
  expect_parseable(r$r_code)
})

test_that("convert_use emits parseable R for Windows drive paths", {
  p <- parse_single_stata_command('use "C:\\data\\full.dta", clear')
  r <- convert_stata_to_r(p, NULL)
  expect_parseable(r$r_code)
})

test_that("convert_use still emits parseable R for POSIX paths", {
  p <- parse_single_stata_command('use "/home/user/data.dta", clear')
  r <- convert_stata_to_r(p, NULL)
  expect_parseable(r$r_code)
})

test_that("convert_merge emits parseable R for Windows paths", {
  p <- parse_single_stata_command('merge 1:1 id using "C:\\data\\lookup.dta"')
  r <- convert_stata_to_r(p, NULL)
  expect_parseable(r$r_code)
})

test_that("convert_append emits parseable R for Windows paths", {
  p <- parse_single_stata_command('append using "C:\\data\\extra.dta"')
  r <- convert_stata_to_r(p, NULL)
  expect_parseable(r$r_code)
})
