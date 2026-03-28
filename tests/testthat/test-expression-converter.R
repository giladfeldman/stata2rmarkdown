test_that("Stata expressions convert to R", {
  expect_equal(convert_stata_expr("ln(x)"), "log(x)")
  expect_equal(convert_stata_expr("abs(x)"), "abs(x)")
  expect_equal(convert_stata_expr("int(x)"), "as.integer(x)")
  expect_equal(convert_stata_expr("missing(x)"), "is.na(x)")
  expect_equal(convert_stata_expr("strlen(s)"), "nchar(s)")
  expect_equal(convert_stata_expr("lower(s)"), "tolower(s)")
  expect_equal(convert_stata_expr("upper(s)"), "toupper(s)")
})

test_that("Stata operators convert to R", {
  expect_match(convert_stata_expr("x ~= y"), "!=")
  expect_match(convert_stata_expr("x & y"), "&")
  expect_match(convert_stata_expr("x | y"), "\\|")
})

test_that("inlist converts to %in%", {
  result <- convert_stata_expr("inlist(x, 1, 2, 3)")
  expect_match(result, "%in%")
})

test_that("factor variables convert correctly", {
  expect_equal(convert_factor_var("i.industry"), "factor(industry)")
  expect_equal(convert_factor_var("c.age"), "age")
  expect_equal(convert_factor_var("i.x##i.y"), "factor(x)*factor(y)")
  expect_equal(convert_factor_var("i.x#i.y"), "factor(x):factor(y)")
})
