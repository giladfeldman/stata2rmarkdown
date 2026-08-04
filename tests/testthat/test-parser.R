test_that("parse_do handles basic commands", {
  tmp <- tempfile(fileext = ".do")
  writeLines(c(
    "clear all",
    "set more off",
    "regress y x1 x2, robust",
    "gen newvar = ln(price)",
    "summarize x1 x2"
  ), tmp)

  parsed <- parse_do(tmp)
  expect_true(length(parsed) >= 3)

  types <- sapply(parsed, function(x) x$command_type)
  expect_true("regress" %in% types)
  expect_true("gen" %in% types)
  expect_true("summarize" %in% types)

  unlink(tmp)
})

test_that("parse_single_stata_command identifies command types", {
  expect_equal(parse_single_stata_command("regress y x1 x2")$command_type, "regress")
  expect_equal(parse_single_stata_command("reg y x1, robust")$command_type, "regress")
  expect_equal(parse_single_stata_command("xtreg y x1 x2, fe")$command_type, "xtreg")
  expect_equal(parse_single_stata_command("logit y x1 x2")$command_type, "logit")
  expect_equal(parse_single_stata_command("gen x = 1")$command_type, "gen")
  expect_equal(parse_single_stata_command("egen m = mean(x), by(g)")$command_type, "egen")
  expect_equal(parse_single_stata_command("merge 1:1 id using d.dta")$command_type, "merge")
})

test_that("quietly prefix is stripped", {
  p <- parse_single_stata_command("quietly regress y x")
  expect_equal(p$command_type, "regress")

  p2 <- parse_single_stata_command("qui: reg y x")
  expect_equal(p2$command_type, "regress")
})

test_that("extract_qualifiers preserves strings containing 'in' / 'using' / 'if'", {
  # Regression for b34jg: a Stata string literal containing the literal word
  # "in" (e.g. `"Associate degree in college (2-year)"`) was truncating the
  # if-qualifier mid-string, producing an unclosed quote in the generated R
  # and 23 parse errors per chunk.
  p1 <- parse_single_stata_command(
    'replace edu = 2 if q1079 == "Associate degree in college (2-year)"'
  )
  expect_equal(p1$if_qualifier, 'q1079 == "Associate degree in college (2-year)"')
  expect_null(p1$in_qualifier)
  expect_null(p1$using)

  # The converted if-qualifier feeds convert_if_qualifier → convert_stata_expr,
  # whose output is interpolated into ifelse(...). Verify the resulting R
  # expression survives parse(text=...).
  r_if <- convert_if_qualifier(p1$if_qualifier)
  expect_silent(parse(text = paste0("ifelse(", r_if, ", 2, edu)")))

  # 'using' inside a string must NOT trigger the using-extractor.
  p2 <- parse_single_stata_command(
    'replace note = 1 if comment == "currently using treatment A"'
  )
  expect_null(p2$using)
  expect_equal(p2$if_qualifier, 'comment == "currently using treatment A"')

  # Real `in <range>` is still picked up alongside an in-string `in`.
  p3 <- parse_single_stata_command(
    'replace x = 1 if y == "stay in school" in 1/100'
  )
  expect_equal(p3$in_qualifier, "1/100")
  expect_equal(p3$if_qualifier, 'y == "stay in school"')
})
