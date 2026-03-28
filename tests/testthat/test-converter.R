test_that("regress converts to feols with robust SE", {
  p <- parse_single_stata_command("regress price mpg weight, robust")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "feols")
  expect_match(r$r_code, "HC1")
  expect_match(r$r_code, "price")
  expect_match(r$r_code, "mpg")
})

test_that("gen converts to mutate", {
  p <- parse_single_stata_command("gen lprice = ln(price)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "mutate")
  expect_match(r$r_code, "log\\(price\\)")
})

test_that("drop if converts to filter", {
  p <- parse_single_stata_command("drop if missing(x)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "filter")
  expect_match(r$r_code, "is.na")
})

test_that("logit converts to glm with binomial", {
  p <- parse_single_stata_command("logit y x1 x2")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "glm")
  expect_match(r$r_code, "logit")
})

test_that("unsupported commands produce TODO comments", {
  p <- parse_single_stata_command("some_unknown_command x y z")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "TODO")
})

test_that("set more off is skipped", {
  p <- parse_single_stata_command("set more off")
  r <- convert_stata_to_r(p, NULL)
  expect_true(isTRUE(r$skip))
})
