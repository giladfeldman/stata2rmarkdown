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

test_that("drop if var==. uses is.na (does not empty the data frame)", {
  p <- parse_single_stata_command("drop if rateravg==.")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "filter", fixed = TRUE)
  expect_match(r$r_code, "is.na(rateravg)", fixed = TRUE)
  # Must NOT emit the always-NA `== NA` comparison.
  expect_false(grepl("== NA", r$r_code, fixed = TRUE))
})

test_that("split creates var1..varN on the parse delimiter", {
  p <- parse_single_stata_command("split birthday, parse(.)")
  expect_equal(p$command_type, "split")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "strsplit", fixed = TRUE)
  expect_match(r$r_code, "birthday", fixed = TRUE)
  expect_match(r$r_code, 'fixed = TRUE', fixed = TRUE)   # literal delimiter
  # The generated code must parse as valid R.
  expect_silent(parse(text = r$r_code))
})

test_that("split honours generate() stub and the destring option", {
  p <- parse_single_stata_command("split date, parse(/) generate(dpart) destring")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "dpart", fixed = TRUE)
  expect_match(r$r_code, "as.numeric", fixed = TRUE)   # destring -> numeric pieces
  expect_silent(parse(text = r$r_code))
})

test_that("split default delimiter is a single space", {
  p <- parse_single_stata_command("split fullname")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, 'strsplit', fixed = TRUE)
  # source var name is the default stub
  expect_match(r$r_code, "fullname", fixed = TRUE)
  expect_silent(parse(text = r$r_code))
})

test_that("split is not shadowed by longer words or use as a varname", {
  expect_equal(identify_command("splitsample foo"), "splitsample")
  expect_equal(identify_command("splithalf y"), "splithalf")
  expect_equal(identify_command("reshape wide split, i(id) j(t)"), "reshape")
  expect_equal(identify_command("split x"), "split")
})

test_that("correlate applies an if-qualifier and uses listwise deletion", {
  p <- parse_single_stata_command("corr rater1 rater2 if pynr==1")
  r <- convert_stata_to_r(p, NULL)
  # if-filter is applied WITHOUT mutating global `data`.
  expect_match(r$r_code, "dplyr::filter(data, pynr==1)", fixed = TRUE)
  # `correlate` = casewise/listwise deletion.
  expect_match(r$r_code, 'use = "complete.obs"', fixed = TRUE)
  expect_false(grepl("pairwise.complete.obs", r$r_code, fixed = TRUE))
  expect_true("dplyr" %in% r$packages)
  expect_silent(parse(text = r$r_code))
})

test_that("correlate without a qualifier reads plain data (listwise)", {
  p <- parse_single_stata_command("corr a b c")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, 'cor((data)[, c("a", "b", "c")], use = "complete.obs")', fixed = TRUE)
  expect_false("dplyr" %in% r$packages)
})

test_that("pwcorr keeps pairwise deletion", {
  p <- parse_single_stata_command("pwcorr a b")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "pairwise.complete.obs", fixed = TRUE)
})

test_that("a malformed if-qualifier degrades to plain data (parseable output)", {
  # .analysis_data_expr must never emit unparseable R. Simulate a polluted
  # qualifier (an unbalanced condition a mis-joined parse could produce).
  parsed <- list(if_qualifier = "a_icysf != . \n stat_output foo",
                 in_qualifier = NULL, variables = list(all = c("x", "y")))
  # convert_correlate reads .analysis_data_expr; the whole r_code must parse.
  r <- convert_correlate(parsed, NULL)
  expect_silent(parse(text = r$r_code))
})

test_that("bysort gen _n / _N are group-relative (row_number/n per group)", {
  p1 <- parse_single_stata_command("bysort playerid: gen pynr = _n")
  r1 <- convert_stata_to_r(p1, NULL)
  expect_match(r1$r_code, "group_by(playerid)", fixed = TRUE)
  expect_match(r1$r_code, "mutate(pynr = row_number())", fixed = TRUE)
  expect_match(r1$r_code, "ungroup()", fixed = TRUE)

  p2 <- parse_single_stata_command("bysort playerid: gen pycount = _N")
  r2 <- convert_stata_to_r(p2, NULL)
  expect_match(r2$r_code, "group_by(playerid)", fixed = TRUE)
  expect_match(r2$r_code, "mutate(pycount = n())", fixed = TRUE)

  # No by-prefix -> plain (global) mutate, unchanged behaviour.
  p3 <- parse_single_stata_command("gen age = 2013 - birth_year")
  r3 <- convert_stata_to_r(p3, NULL)
  expect_false(grepl("group_by", r3$r_code, fixed = TRUE))
})

test_that("bysort replace is group-relative too", {
  p <- parse_single_stata_command("bysort id: replace seq = _n")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "group_by(id)", fixed = TRUE)
  expect_match(r$r_code, "ungroup()", fixed = TRUE)
})

test_that("logit/logistic/probit binarise a non-binary dependent variable", {
  # Stata treats the outcome as 0 vs non-zero; R glm(binomial) needs 0/1 or it
  # errors on a count DV -> no output. The LHS must be as.integer(dv != 0).
  for (cmd in c("logit redcards rateravg",
                "logistic redcards rateravg",
                "probit redcards rateravg")) {
    r <- convert_stata_to_r(parse_single_stata_command(cmd), NULL)
    expect_match(r$r_code, "as.integer(redcards != 0) ~ rateravg", fixed = TRUE)
    expect_silent(parse(text = r$r_code))
  }
  # logistic additionally emits odds ratios.
  r_or <- convert_stata_to_r(parse_single_stata_command("logistic redcards rateravg"), NULL)
  expect_match(r_or$r_code, "exp(coef(model))", fixed = TRUE)
})

test_that("expand duplicates each row by the count expression", {
  p <- parse_single_stata_command("expand games")
  expect_equal(p$command_type, "expand")
  r <- convert_stata_to_r(p, NULL)
  expect_match(r$r_code, "rep(seq_len(nrow(data)), times = .expand_n - 1)", fixed = TRUE)
  # The count expr is evaluated in the data's column scope.
  expect_match(r$r_code, "dplyr::mutate(data, .expand_n = pmax(floor((games) + 0.5), 1, na.rm = TRUE))", fixed = TRUE)
  expect_silent(parse(text = r$r_code))
})

test_that("expand runs and produces the right number of rows", {
  data <- data.frame(id = 1:3, cnt = c(2, 0, 3))
  r <- convert_stata_to_r(parse_single_stata_command("expand cnt"), NULL)
  eval(parse(text = r$r_code))
  # 2 + 1 + 3 = 6 rows: Stata 19 keeps the row with cnt==0 once ("zero
  # count ignored; observation not deleted"). The test said it is dropped.
  expect_equal(nrow(data), 6L)
  expect_equal(sort(data$id), c(1L, 1L, 2L, 3L, 3L, 3L))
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

test_that("time-series commands convert to urca/vars (analise_stata TS engine)", {
  # dfuller with trend+lags -> urca::ur.df tau3 (exact Stata Z(t)), NOT tseries
  p_adf <- parse_single_stata_command("dfuller ipca_l, trend lags(1)")
  r_adf <- convert_dfuller(p_adf, NULL)
  expect_true(grepl("urca::ur.df", r_adf$r_code, fixed = TRUE))
  expect_true(grepl('type = "trend"', r_adf$r_code, fixed = TRUE))
  expect_true(grepl("tau3", r_adf$r_code, fixed = TRUE))
  expect_false(grepl("tseries::adf.test", r_adf$r_code, fixed = TRUE))

  # varsoc -> vars::VARselect
  p_vs <- parse_single_stata_command("varsoc ipca_l d_selic")
  r_vs <- convert_varsoc(p_vs, NULL)
  expect_true(grepl("vars::VARselect", r_vs$r_code, fixed = TRUE))

  # pperron -> urca::ur.pp Z-tau/Z-alpha
  p_pp <- parse_single_stata_command("pperron ipca_l, trend lags(1)")
  r_pp <- convert_pperron(p_pp, NULL)
  expect_true(grepl("urca::ur.pp", r_pp$r_code, fixed = TRUE))
  expect_true(grepl("Z-tau", r_pp$r_code, fixed = TRUE))

  # var lags(1,2) -> vars::VAR(p=2) stored as .var_fit
  p_var <- parse_single_stata_command("var ipca_l d_selic, lags(1,2)")
  r_var <- convert_var(p_var, NULL)
  expect_true(grepl("vars::VAR", r_var$r_code, fixed = TRUE))
  expect_true(grepl("p = 2", r_var$r_code, fixed = TRUE))
  expect_true(grepl(".var_fit", r_var$r_code, fixed = TRUE))

  # irf create -> ML-Cholesky OIRF builder; irf table -> table; irf graph skipped
  p_irfc <- parse_single_stata_command("irf create var, step(12) set(myirf)")
  r_irfc <- convert_irf(p_irfc, NULL)
  expect_true(grepl(".oirf", r_irfc$r_code, fixed = TRUE))
  expect_true(grepl("chol", r_irfc$r_code, fixed = TRUE))

  p_irft <- parse_single_stata_command("irf table oirf, impulse(d_selic) response(ipca_l)")
  r_irft <- convert_irf(p_irft, NULL)
  expect_true(grepl('.oirf("d_selic", "ipca_l")', r_irft$r_code, fixed = TRUE))

  p_irfg <- parse_single_stata_command("irf graph oirf, impulse(d_selic) response(ipca_l)")
  r_irfg <- convert_irf(p_irfg, NULL)
  expect_true(isTRUE(r_irfg$skip))
})

test_that("predict maps the statistic option to the right R function", {
  # default / xb -> fitted values
  expect_match(convert_predict(parse_single_stata_command("predict yhat"), NULL)$r_code,
               "predict(model, newdata = data)", fixed = TRUE)
  expect_match(convert_predict(parse_single_stata_command("predict yhat, xb"), NULL)$r_code,
               "predict(model, newdata = data)", fixed = TRUE)
  # resid -> .s2r_resid_full() (setup-chunk helper), NOT predict(). Regression for
  # rohlfing_pp_2013 where `predict resid, resid` -> predict() gave a degenerate
  # R^2=1 autocorrelation regression (fitted values collinear with the
  # regressors). The helper (not the old match-by-name form) is required because
  # fixest::feols residuals are UNNAMED, so match(rownames, names(resid)) returned
  # ALL-NA and the following `regress resid ...` died with "dependent variable
  # contains only NAs" (numeric audit 2026-07-04).
  r_resid <- convert_predict(parse_single_stata_command("predict resid, resid"), NULL)$r_code
  expect_match(r_resid, ".s2r_resid_full(model, data)", fixed = TRUE)
  expect_false(grepl("predict(model", r_resid, fixed = TRUE))
  # Must NOT use the naive name-match form that all-NAs for feols.
  expect_false(grepl("match(rownames(data), names(resid(model)))", r_resid, fixed = TRUE))
  # rstandard / cooksd route through the same helper with the right stat FUN.
  expect_match(convert_predict(parse_single_stata_command("predict rs, rstandard"), NULL)$r_code,
               "FUN = stats::rstandard", fixed = TRUE)
  expect_match(convert_predict(parse_single_stata_command("predict cd, cooksd"), NULL)$r_code,
               "FUN = stats::cooks.distance", fixed = TRUE)
})

test_that(".s2r_resid_full aligns residuals for feols (unnamed) and lm (named)", {
  skip_if_not_installed("fixest")
  # Reconstruct the setup-chunk helper here (same body it emits) and exercise it
  # on the two model classes the converter produces. The feols path is the one
  # that regressed to ALL-NA before this fix.
  .s2r_resid_full <- function(model, data, FUN = stats::residuals) {
    r <- tryCatch(FUN(model), error = function(e) NULL)
    n <- nrow(data)
    if (is.null(r)) return(rep(NA_real_, n))
    if (!is.null(names(r)) && any(names(r) %in% rownames(data))) {
      return(as.numeric(r)[match(rownames(data), names(r))])
    }
    os <- tryCatch(model$obs_selection, error = function(e) NULL)
    if (!is.null(os) && !is.null(os$obsRemoved)) {
      kept <- tryCatch(seq_len(n)[os$obsRemoved], error = function(e) integer(0))
      if (length(kept) == length(r)) {
        out <- rep(NA_real_, n); out[kept] <- as.numeric(r); return(out)
      }
    }
    if (length(r) == n) return(as.numeric(r))
    rep(NA_real_, n)
  }
  set.seed(1)
  d <- data.frame(y = rnorm(50), x = rnorm(50), z = rnorm(50))
  d$y[c(3, 7, 15)] <- NA          # 3 rows dropped from the fit
  rownames(d) <- as.character(seq_len(nrow(d)))

  m_feols <- fixest::feols(y ~ x + z, data = d)
  rf <- .s2r_resid_full(m_feols, d)
  expect_equal(sum(!is.na(rf)), 47)             # NOT all-NA (the bug)
  expect_true(is.na(rf[3]))                      # NA where outcome was NA
  expect_false(all(is.na(rf)))

  m_lm <- lm(y ~ x + z, data = d)
  rl <- .s2r_resid_full(m_lm, d)
  expect_equal(sum(!is.na(rl)), 47)
  # feols and lm residuals agree on the kept rows.
  expect_equal(rf[!is.na(rf)], unname(rl[!is.na(rl)]), tolerance = 1e-8)
})

test_that("display of multiple space-separated expressions emits parseable R", {
  # rohlfing_pp_2013: `display conb conse conb/conse` -> `with(data, conb conse
  # conb/conse)` was a syntax error (`unexpected symbol`) that nuked the chunk.
  # Each space-separated token is its own expression; split, convert, cat.
  r <- convert_stata_to_r(parse_single_stata_command("display conb conse conb/conse"), NULL)
  expect_silent(parse(text = r$r_code))
  expect_match(r$r_code, "conb/conse", fixed = TRUE)
  # All three expressions are evaluated (three .disp locals) and cat on one line.
  expect_match(r$r_code, ".disp1", fixed = TRUE)
  expect_match(r$r_code, ".disp2", fixed = TRUE)
  expect_match(r$r_code, ".disp3", fixed = TRUE)
  expect_match(r$r_code, "cat(", fixed = TRUE)
  # The broken bare-space concatenation must NOT appear.
  expect_false(grepl("conb conse", r$r_code, fixed = TRUE))
})

test_that("display of a division sub-expression stays one token", {
  # `conb/conse` has no spaces so it is a single top-level token, not two.
  r <- convert_stata_to_r(parse_single_stata_command("display conb/conse"), NULL)
  expect_silent(parse(text = r$r_code))
  expect_match(r$r_code, "conb/conse", fixed = TRUE)
})

test_that("display of _b[]/_se[]/e() post-estimation refs is skipped, not broken R", {
  # part3_savedresults: `display _b[2.sex]` -> literal `_b` (invalid R identifier,
  # names can't start with `_`) broke parse() 4x. We can't resolve coefficient
  # matrix subscripts without tracking the last model, so skip cleanly.
  for (cmd in c("display _b[2.sex]",
                "display _se[4.agegrp]",
                "display _b[2.sex] - (1.96*_se[2.sex])",
                "display e(r2)")) {
    r <- convert_stata_to_r(parse_single_stata_command(cmd), NULL)
    expect_silent(parse(text = r$r_code))
    # Must NOT emit the invalid `with(data, _b...` / `with(data, _se...` form.
    expect_false(grepl("with(data, _b", r$r_code, fixed = TRUE))
    expect_false(grepl("with(data, _se", r$r_code, fixed = TRUE))
  }
})

test_that("display of a single variable / arithmetic / r(mean) still renders", {
  # Regression guard: the multi-expression rework must not break the common
  # single-expression displays.
  r1 <- convert_stata_to_r(parse_single_stata_command("display conb"), NULL)
  expect_silent(parse(text = r1$r_code))
  expect_match(r1$r_code, "with(data, conb)", fixed = TRUE)

  r2 <- convert_stata_to_r(parse_single_stata_command("display 2+2"), NULL)
  expect_silent(parse(text = r2$r_code))

  # r(mean) after a summarize resolves to the captured .r_mean scalar.
  r3 <- convert_stata_to_r(parse_single_stata_command("display r(mean)"), NULL)
  expect_silent(parse(text = r3$r_code))
  expect_match(r3$r_code, ".r_mean", fixed = TRUE)
})
