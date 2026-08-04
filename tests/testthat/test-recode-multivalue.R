test_that("recode handles multi-value list with missing target", {
  p <- parse_single_stata_command("recode VAR (-9 -8 -1 = .)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "VAR %in% c\\(-9, -8, -1\\) ~ NA_real_", fixed = FALSE)
  # Must NOT contain the buggy "VAR == -9 -8 -1" pattern
  expect_false(grepl("VAR == -9 -8 -1", r$r_code, fixed = TRUE))
  # Generated R should parse cleanly
  expect_silent(parse(text = r$r_code))
})

test_that("recode handles multiple range rules", {
  p <- parse_single_stata_command("recode VAR (1/4 = 1) (5/9 = 2)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "VAR %in% 1:4 ~ 1")
  expect_match(r$r_code, "VAR %in% 5:9 ~ 2")
  expect_silent(parse(text = r$r_code))
})

test_that("recode handles single-value rules (regression check)", {
  p <- parse_single_stata_command("recode VAR (-9 = 999) (-8 = 998)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "VAR == -9 ~ 999")
  expect_match(r$r_code, "VAR == -8 ~ 998")
  expect_silent(parse(text = r$r_code))
})

test_that("recode handles mixed rules: list, range, single (osf_w6ch5 case)", {
  p <- parse_single_stata_command(
    "recode SOC2010B (-9 -8 -1 = 0) (11 12 = 1) (21/24 = 2) (91 92 = 9)"
  )
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "SOC2010B %in% c\\(-9, -8, -1\\) ~ 0")
  expect_match(r$r_code, "SOC2010B %in% c\\(11, 12\\) ~ 1")
  expect_match(r$r_code, "SOC2010B %in% 21:24 ~ 2")
  expect_match(r$r_code, "SOC2010B %in% c\\(91, 92\\) ~ 9")
  expect_silent(parse(text = r$r_code))
})

test_that("recode handles negative range -9/-1 = .", {
  p <- parse_single_stata_command("recode VAR (1=1) (2=0) (-9/-1=.)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "VAR %in% -9:-1 ~ NA_real_")
  expect_silent(parse(text = r$r_code))
})
