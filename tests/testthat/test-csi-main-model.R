# Regression tests for the round-3 CSI "CSI data Reanalysis" multi-covariate
# main model. Each test pins a converter fix that was needed to reproduce the
# ground-truth logistic (OR rateravg = 1.288051), LPM, saved-result PR, and
# pwcorr. See docs/handoff/2026-07-02 CSI main-model work.

# --- encode: honor gen()/generate() as the NEW column name (Defect A/C) ---

test_that("encode uses the gen() option for the target column name", {
  p <- parse_single_stata_command("encode positionnumb, gen(position)")
  r <- convert_stata_to_r(p, NULL)
  # Must create `position`, NOT the fallback `positionnumb_enc`.
  expect_match(r$r_code, "mutate\\(position = as.integer\\(factor\\(positionnumb\\)\\)\\)")
  expect_false(grepl("positionnumb_enc", r$r_code, fixed = TRUE))
  expect_silent(parse(text = r$r_code))
})

test_that("encode still falls back to <var>_enc without gen()", {
  p <- parse_single_stata_command("encode clubname")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "clubname_enc")
})

test_that("encode honors the full-word generate() spelling too", {
  p <- parse_single_stata_command("encode leaguecountry, generate(country)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "mutate\\(country = as.integer\\(factor\\(leaguecountry\\)\\)\\)")
})

# --- recode: target gen() var + keep unlisted values (Defect B) ---

test_that("recode with gen() targets the NEW variable and preserves the source", {
  p <- parse_single_stata_command(
    "recode position (3 9 13 = 1) (4 8 12 5 = 2) (2 7 11 = 3) (6=4)(10=5), gen(position_5)"
  )
  r <- convert_stata_to_r(p, NULL)
  # Writes position_5, not position.
  expect_match(r$r_code, "mutate\\(position_5 = case_when")
  expect_false(grepl("mutate\\(position = case_when", r$r_code))
  # Conditions still read the SOURCE column `position`.
  expect_match(r$r_code, "position %in% c\\(3, 9, 13\\) ~ 1")
  # Unlisted values are kept (Stata semantics), not dropped to NA.
  expect_match(r$r_code, "TRUE ~ as.numeric\\(position\\)")
  expect_silent(parse(text = r$r_code))
})

test_that("recode without gen() recodes in place and still adds a passthrough", {
  p <- parse_single_stata_command("recode x (1=2) (3=4)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "mutate\\(x = case_when")
  expect_match(r$r_code, "TRUE ~ as.numeric\\(x\\)")
  expect_silent(parse(text = r$r_code))
})

test_that("recode with an explicit else does NOT double the catch-all", {
  p <- parse_single_stata_command("recode x (1=2) (else=9), gen(y)")
  r <- convert_stata_to_r(p, NULL)
  # Exactly one TRUE ~ branch (the user's else), no appended passthrough.
  expect_equal(lengths(regmatches(r$r_code, gregexpr("TRUE ~", r$r_code))), 1L)
  expect_silent(parse(text = r$r_code))
})

# --- summarize: honor if-qualifier + capture r() saved results (Defect D) ---

test_that("summarize with if-qualifier reads the filtered frame and captures r()", {
  p <- parse_single_stata_command("sum y_redcards if rateravg == 1")
  r <- convert_stata_to_r(p, NULL)
  # Reads the filtered frame, not the whole `data`.
  expect_match(r$r_code, "dplyr::filter\\(data, rateravg == 1\\)")
  # Emits the saved-result scalars used by a later r(mean) reference.
  expect_match(r$r_code, "\\.r_mean <<- mean")
  expect_match(r$r_code, "\\.r_N <<-")
  expect_silent(parse(text = r$r_code))
})

test_that("gen v = r(mean) resolves to the captured .r_mean scalar", {
  p <- parse_single_stata_command("gen rc_black = r(mean)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "mutate\\(rc_black = \\.r_mean\\)")
  expect_false(grepl("r(mean)", r$r_code, fixed = TRUE))
  expect_silent(parse(text = r$r_code))
})

test_that("convert_stata_expr maps the common r() saved results", {
  expect_equal(convert_stata_expr("r(mean)"), ".r_mean")
  expect_equal(convert_stata_expr("r(N)"), ".r_N")
  expect_equal(convert_stata_expr("r(sd)"), ".r_sd")
  # arithmetic combining two saved results
  expect_match(convert_stata_expr("r(mean) / r(sd)"), "\\.r_mean\\s*/\\s*\\.r_sd")
})

# --- display of a numeric expression (Defect E) ---

test_that("display of an arithmetic expression emits cat() output", {
  p <- parse_single_stata_command("display rc_black / rc_white")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "with\\(data, rc_black / rc_white\\)")
  expect_match(r$r_code, "cat\\(")
  expect_false(isTRUE(r$skip))
  expect_silent(parse(text = r$r_code))
})

test_that("display of a pure string message is still skipped", {
  p <- parse_single_stata_command('display "all done"')
  r <- convert_stata_to_r(p, NULL)
  # Falls through to the metadata-skip path (no cat of a value).
  expect_true(isTRUE(r$skip) || grepl("skipped", r$r_code, ignore.case = TRUE))
})

# --- pwcorr, sig: base-R (no Hmisc) (Defect F) ---

test_that("pwcorr with sig emits self-contained base-R (no Hmisc dependency)", {
  p <- parse_single_stata_command("pwcorr redcards rateravg, sig")
  r <- convert_stata_to_r(p, NULL)
  expect_false(grepl("Hmisc", r$r_code, fixed = TRUE))
  expect_false("Hmisc" %in% r$packages)
  # Computes r via cor() and the two-sided t-based p-value.
  expect_match(r$r_code, 'cor\\(.pw, use = "pairwise.complete.obs"\\)')
  expect_match(r$r_code, "stats::pt\\(-abs")
  expect_silent(parse(text = r$r_code))
})

test_that("pwcorr without sig is a plain pairwise cor()", {
  p <- parse_single_stata_command("pwcorr a b c")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, 'use = "pairwise.complete.obs"')
  expect_false(grepl("Hmisc", r$r_code, fixed = TRUE))
})

# --- tab, gen(stub): dummy indicator columns + numbered-varlist range ---

test_that("tab var, gen(stub) emits indicator columns stub1..stubK", {
  p <- parse_single_stata_command("tab position_5, gen(pos_)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, 'paste0\\("pos_", .k\\)')
  expect_match(r$r_code, "as.integer\\(data\\[\\[\"position_5\"\\]\\] == .lvls\\[.k\\]\\)")
  expect_silent(parse(text = r$r_code))
})

test_that("tab gen() tolerates a space before the parenthesis (gen (c_))", {
  # Stata accepts `gen (c_)`; the option parser must still capture the stub.
  p <- parse_single_stata_command("tab country, gen (c_)")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, 'paste0\\("c_", .k\\)')
  expect_silent(parse(text = r$r_code))
})

test_that("parse_varlist expands numbered variable ranges", {
  expect_equal(parse_varlist("pos_2-pos_5"), c("pos_2", "pos_3", "pos_4", "pos_5"))
  expect_equal(parse_varlist("c_2-c_4"), c("c_2", "c_3", "c_4"))
  # Mixed with plain vars.
  expect_equal(parse_varlist("age pos_2-pos_4 weight"),
               c("age", "pos_2", "pos_3", "pos_4", "weight"))
  # Non-range hyphens / different stems are left alone.
  expect_equal(parse_varlist("x1-y3"), "x1-y3")
})

test_that("logit varlist with numbered ranges builds a clean additive formula", {
  p <- parse_single_stata_command(
    "logit redcards rateravg age pos_2-pos_5 c_2-c_4"
  )
  r <- convert_stata_to_r(p, NULL)
  # The range must become separate + terms, NOT `pos_2 - pos_5` subtraction.
  expect_match(r$r_code, "pos_2 \\+ pos_3 \\+ pos_4 \\+ pos_5")
  expect_match(r$r_code, "c_2 \\+ c_3 \\+ c_4")
  expect_silent(parse(text = r$r_code))
})

# --- option-parser space tolerance (general) ---

test_that("parse_stata_options captures arg with a space before the paren", {
  o <- parse_stata_options("gen (c_)")
  expect_equal(o$gen, "c_")
  o2 <- parse_stata_options("robust cluster (id)")
  expect_equal(o2$cluster, "id")
  expect_true(isTRUE(o2$robust))
})
