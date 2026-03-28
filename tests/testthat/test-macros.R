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
