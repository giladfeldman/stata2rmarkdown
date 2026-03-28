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
