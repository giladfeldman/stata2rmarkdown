test_that("local macros expand", {
  lines <- c('local myvar "price"', 'summarize `myvar\'')
  result <- expand_macros(lines)
  expect_true(any(grepl("price", result)))
  expect_false(any(grepl("`myvar'", result, fixed = TRUE)))
})

test_that("global macros expand", {
  lines <- c('global path "C:/data"', 'use "$path/file.dta"')
  result <- expand_macros(lines)
  expect_true(any(grepl("C:/data", result)))
})

test_that("foreach loops unroll", {
  lines <- c('foreach var in x1 x2 x3 {', '  summarize `var\'', '}')
  result <- expand_macros(lines)
  expect_equal(sum(grepl("summarize", result)), 3)
  expect_true(any(grepl("x1", result)))
  expect_true(any(grepl("x3", result)))
})

test_that("forvalues loops unroll", {
  lines <- c('forvalues i = 1/3 {', '  gen x`i\' = `i\'', '}')
  result <- expand_macros(lines)
  expect_equal(sum(grepl("gen", result)), 3)
  expect_true(any(grepl("x1", result)))
  expect_true(any(grepl("x3", result)))
})

test_that("foreach of varlist wildcard emits TODO instead of literal *", {
  # Regression for b34jg residual: `foreach var of varlist * { destring `var', replace }`
  # used to substitute `*` literally for every `\`var'` reference, producing
  # invalid R like `data %>% mutate(* = as.numeric(*))`. Wildcards cannot be
  # resolved without runtime data context; emit a TODO comment instead.
  expanded <- expand_macros(c(
    "foreach var of varlist * {",
    "  destring `var', replace",
    "}"
  ))
  expect_true(any(grepl("TODO \\[STATA MACRO\\]", expanded)),
              info = paste("expected a TODO comment line, got:", paste(expanded, collapse = " | ")))
  expect_false(any(grepl("^destring \\*", trimws(expanded))),
               info = "literal `destring *` must NOT appear in expanded output")

  # Pattern wildcard (var*) also doesn't resolve at parse time.
  expanded2 <- expand_macros(c(
    "foreach v of varlist score_* {",
    "  replace `v' = 0 if `v' < 0",
    "}"
  ))
  expect_true(any(grepl("TODO \\[STATA MACRO\\]", expanded2)))

  # Explicit varlist still unrolls correctly (no regression).
  expanded3 <- expand_macros(c(
    "foreach v of varlist x1 x2 x3 {",
    "  destring `v', replace",
    "}"
  ))
  expect_equal(sum(grepl("destring", expanded3)), 3)
  expect_false(any(grepl("TODO", expanded3)))
})

test_that("nested global macros expand recursively in data paths", {
  # global data references another global -> must fully expand so the `use`
  # path resolves by basename. Regression for round-3-stata Incentives /
  # replication_do_file (data failed to load -> knit_exit -> zero output).
  tmp <- tempfile(fileext = ".do")
  writeLines(c(
    'global workingdirectory "/Users/foo/."',
    'global data "$workingdirectory/data"',
    'use "$data/mydata.dta", clear'
  ), tmp)
  pd <- parse_do(tmp)
  use_cmd <- Filter(function(c) tolower(c$command_type %||% "") == "use", pd)[[1]]
  fn <- use_cmd$variables$filename
  # no unexpanded $ macros should remain
  expect_false(grepl("$", fn, fixed = TRUE))
  expect_equal(basename(fn), "mydata.dta")
  expect_equal(fn, "/Users/foo/./data/mydata.dta")
})
