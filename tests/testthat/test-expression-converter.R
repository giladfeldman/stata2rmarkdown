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

test_that("Stata missing-value comparisons become is.na(), not == NA", {
  # `var == .` / `var != .` test missingness. Naive `.`->NA yields `var == NA`
  # (always NA in R), so `drop if x==.` -> filter(!(x == NA)) drops EVERY row.
  expect_equal(convert_stata_expr("rateravg==."), "is.na(rateravg)")
  expect_equal(convert_stata_expr("rateravg != ."), "!is.na(rateravg)")
  expect_equal(convert_stata_expr("age ~= ."), "!is.na(age)")
  expect_equal(convert_stata_expr("score=."), "is.na(score)")        # legacy single =
  expect_equal(convert_stata_expr("v1 == . | v2 != ."),
               "is.na(v1) | !is.na(v2)")
  # Only the missing-comparison term is rewritten; a normal comparison is left.
  expect_equal(convert_stata_expr("x == . & y == 1"), "is.na(x) & y == 1")
})

test_that("a decimal literal is NOT mistaken for a Stata missing dot", {
  # `income == 1.5` must stay a numeric comparison (the `.` here is a decimal
  # point, guarded by the digit-lookahead), never is.na().
  expect_equal(convert_stata_expr("income == 1.5"), "income == 1.5")
  expect_false(grepl("is.na", convert_stata_expr("income == 1.5"), fixed = TRUE))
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

test_that("varlist_to_select_str translates Stata wildcards to tidyselect", {
  # Trailing `*` -> starts_with; leading `*` -> ends_with; plain -> quoted.
  expect_equal(varlist_to_select_str("tot*"), 'starts_with("tot")')
  expect_equal(varlist_to_select_str("*total"), 'ends_with("total")')
  expect_equal(varlist_to_select_str("plainvar"), '"plainvar"')
  expect_equal(varlist_to_select_str("a*b"), 'matches("^a.*b$")')
  expect_equal(varlist_to_select_str(character()), "")
  # multi-token preserves order and mixes literal + tidyselect
  expect_equal(varlist_to_select_str(c("tot*", "id", "*end")),
               'starts_with("tot"), "id", ends_with("end")')
})

test_that("generated select() from a wildcard varlist is valid parseable R", {
  # Regression for the `select(tot*)` codegen bug: `tot*` parsed as R is a
  # syntax error ("unexpected symbol"), which failed knitr's parse(text=...)
  # and made round-3-stata items (e.g. `summarize tot*`) YELLOW. Every emitted
  # select() argument must parse.
  for (v in c("tot*", "average*", "a*b", "*x", "id", "x?y")) {
    code <- paste0("dplyr::select(df, ", varlist_to_select_str(v), ")")
    expect_silent(parse(text = code))
  }
})

test_that("convert_summarize/drop/keep emit parseable select() for wildcards", {
  # summarize tot*  ->  must not emit the raw `select(tot*)` that fails to parse
  s <- convert_summarize(list(variables = list(all = c("tot*")), options = list()), NULL)
  expect_false(grepl("select(tot*)", s$r_code, fixed = TRUE))
  expect_true(grepl('starts_with("tot")', s$r_code, fixed = TRUE))
  expect_silent(parse(text = gsub("\n", " ", s$r_code)))
  # drop average*
  d <- convert_drop(list(variables = list(all = c("average*")), if_qualifier = NULL), NULL)
  expect_true(grepl('starts_with("average")', d$r_code, fixed = TRUE))
  expect_silent(parse(text = d$r_code))
})

test_that("egen concat emits comma-separated paste() that parses", {
  # Regression: `egen ID = concat(state year)` previously emitted
  # `paste(state year, collapse = '')` — a space-separated varlist is invalid R
  # and broke parse() of the whole chunk (round-3-stata NHEA cleaning etc.).
  mk <- function(sv) convert_egen(list(
    variables = list(target = "ID", egen_func = "concat",
                     args = "state year", source_vars = sv),
    by_vars = NULL, options = list()), NULL)
  for (sv in list(c("state", "year"), character())) {
    code <- mk(sv)$r_code
    expect_false(grepl("paste(state year", code, fixed = TRUE))
    expect_true(grepl("paste(state, year, sep = '')", code, fixed = TRUE))
    expect_silent(parse(text = code))
  }
})

test_that("Stata wildcard rename emits valid parseable rename_with()", {
  # Regression: `rename BSAE* *` (prefix strip) previously emitted the invalid
  # `rename(* = BSAE*)`. Must emit dplyr::rename_with() that parses AND renames.
  strip <- convert_rename(list(variables = list(old = "BSAE*", new = "*")), NULL)
  expect_false(grepl("rename(* = BSAE*)", strip$r_code, fixed = TRUE))
  expect_match(strip$r_code, "rename_with", fixed = TRUE)
  expect_silent(parse(text = strip$r_code))
  # Functional: strips the BSAE prefix from matching columns only.
  df <- data.frame(BSAE_total = 1:2, BSAEcount = 3:4, other = 5:6)
  data <- df; eval(parse(text = strip$r_code))
  expect_setequal(names(data), c("_total", "count", "other"))
  # Prefix-replace form.
  repl <- convert_rename(list(variables = list(old = "pre*", new = "post*")), NULL)
  expect_silent(parse(text = repl$r_code))
  df2 <- data.frame(pre_a = 1, pre_b = 2, z = 3)
  data <- df2; eval(parse(text = repl$r_code))
  expect_setequal(names(data), c("post_a", "post_b", "z"))
})

test_that("reshape wide with multi-var i() emits parseable id_cols", {
  # Regression: `reshape wide BSAE outname, i(state pyear) j(outcome)` emitted
  # `id_cols = state pyear` (space-separated, invalid R). Must be c(state, pyear).
  w <- convert_reshape(list(
    variables = list(direction = "wide", stubs = c("BSAE", "outname")),
    options = list(i = "state pyear", j = "outcome")), NULL)
  expect_match(w$r_code, "id_cols = c(state, pyear)", fixed = TRUE)
  expect_silent(parse(text = w$r_code))
  # single-var i() stays a bare name
  s <- convert_reshape(list(
    variables = list(direction = "wide", stubs = c("x")),
    options = list(i = "id", j = "t")), NULL)
  expect_match(s$r_code, "id_cols = id", fixed = TRUE)
  expect_silent(parse(text = s$r_code))
})

test_that("Stata date literals translate to numeric SIF constants (parseable)", {
  # Regression (round-3 analise_stata): `drop if data<tm(1999m6)` emitted the
  # literal `tm(1999m6)` verbatim -> `Error in parse(text=...): unexpected
  # symbol` (the `1999m6` token is invalid R). The argument is always a
  # compile-time constant, so it must resolve to Stata's SIF integer.
  # tm(1999m6) = (1999-1960)*12 + (6-1) = 473  (the GT drops 17 obs at this cut).
  expect_equal(trimws(convert_stata_expr("tm(1999m6)")), "473")
  expect_equal(trimws(convert_stata_expr("tq(1999q2)")), "157")
  expect_equal(trimws(convert_stata_expr("th(2000h2)")), "81")
  expect_equal(trimws(convert_stata_expr("tw(1960w1)")), "0")
  expect_equal(trimws(convert_stata_expr("ty(1999)")),  "1999")
  # two-argument constructor form
  expect_equal(trimws(convert_stata_expr("tm(1999, 6)")), "473")
  # epoch anchors
  expect_equal(trimws(convert_stata_expr("tm(1960m1)")), "0")
  expect_equal(trimws(convert_stata_expr("tm(1961m1)")), "12")
  # the actual failing filter line now parses and compares against the integer
  drop <- convert_drop(list(if_qualifier = "data<tm(1999m6)",
                            variables = list(all = character())), NULL)
  expect_false(grepl("tm(1999m6)", drop$r_code, fixed = TRUE))
  expect_match(drop$r_code, "473", fixed = TRUE)
  expect_silent(parse(text = drop$r_code))
  # functional: drops rows below the cut, keeps rows at/after it. Eval in an
  # env where dplyr's %>% and filter() resolve (the generated Rmd library()s it).
  env <- new.env()
  env$data <- data.frame(data = c(470L, 472L, 473L, 480L))  # 473 == 1999m6
  env$`%>%` <- dplyr::`%>%`; env$filter <- dplyr::filter
  eval(parse(text = drop$r_code), envir = env)
  expect_equal(env$data$data, c(473L, 480L))
})

test_that("Stata daily date literal td() -> days since 1960-01-01", {
  # td(01jan1960) == 0, td(01jan1961) == 366 (1960 is a leap year).
  expect_equal(trimws(convert_stata_expr("td(01jan1960)")), "0")
  expect_equal(trimws(convert_stata_expr("td(02jan1960)")), "1")
  expect_equal(trimws(convert_stata_expr("td(01jan1961)")), "366")
  expect_silent(parse(text = convert_stata_expr("x < td(15mar2005)")))
})

test_that("ivregress translates Stata factor notation in IV formula (parseable)", {
  # Regression (round-3 'Do File_Syntax Study 1 and Study 2'): an IV regression
  # `ivregress 2sls inno (c.explor##c.exploi = i.condition posaff open cons)`
  # emitted `c.explor##c.exploi` / `i.condition` verbatim into the feols formula
  # -> `Error in parse: unexpected symbol`. Every term group (exog/endog/instr)
  # must pass through convert_factor_var (i./c./##/# -> R formula syntax).
  res <- convert_ivregress(list(variables = list(
    dependent = "inno", exogenous = character(0),
    endogenous = "c.explor##c.exploi",
    instruments = c("i.condition", "posaff", "open", "cons")), options = list()), NULL)
  expect_false(grepl("c.explor", res$r_code, fixed = TRUE))
  expect_false(grepl("i.condition", res$r_code, fixed = TRUE))
  expect_match(res$r_code, "explor*exploi", fixed = TRUE)
  expect_match(res$r_code, "factor(condition)", fixed = TRUE)
  expect_silent(parse(text = res$r_code))
  # plain (non-factor) IV still works unchanged
  res2 <- convert_ivregress(list(variables = list(
    dependent = "y", exogenous = "w",
    endogenous = "x", instruments = "z"), options = list()), NULL)
  expect_match(res2$r_code, "y ~ w | x ~ z", fixed = TRUE)
  expect_silent(parse(text = res2$r_code))
})

test_that("Stata observation subscripting var[_n±k] converts to lag/lead", {
  # var[_n] is the current observation = the variable itself (vectorized mutate)
  expect_equal(convert_stata_expr("x[_n]"), "x")
  # var[_n-k] = k observations back = dplyr::lag(var, k)
  expect_equal(convert_stata_expr("y[_n-1]"), "dplyr::lag(y, 1)")
  expect_equal(convert_stata_expr("y[_n-2]"), "dplyr::lag(y, 2)")
  # var[_n+k] = k observations forward = dplyr::lead(var, k)
  expect_equal(convert_stata_expr("z[_n+1]"), "dplyr::lead(z, 1)")
  # The load-bearing case: first-difference `selic[_n]-selic[_n-1]`.
  # Regression for the bug where `_n` -> row_number() first turned this into
  # selic[row_number()]-selic[row_number()-1] (whole-column minus 0-indexed
  # recycling ~= 0), collapsing the difference. Broke VAR/first-difference
  # reproduction (analise_stata d_selic).
  expect_equal(convert_stata_expr("selic[_n]-selic[_n-1]"),
               "selic-dplyr::lag(selic, 1)")
  # mixed with other terms + spacing
  expect_equal(convert_stata_expr("a[_n] + b[_n-1] - c"),
               "a + dplyr::lag(b, 1) - c")
  # bare _n / _N (no subscript) must still map to row_number()/n()
  expect_equal(convert_stata_expr("_n"), "row_number()")
  expect_equal(convert_stata_expr("_N"), "n()")
})

test_that("juxtaposed name fragments glue into one name, as Stata's expression lexer does", {
  # 2026-08-05 rejection re-audit (2Rmarkdown docs/FINDINGS_2026-08-05_reopened_
  # rejections_audit.md §1): real Stata 19 EXECUTES `gen cd_ed_c_1 = (cd_ed_ con _1 -1)/6`
  # — inside an expression whitespace is insignificant and adjacent name-character
  # runs concatenate into ONE token before lookup (`(zz_ qq _1 -1)/6` errors with
  # the GLUED name "zz_qq_1 not found"; `(pri ce)` == price; `(x 2)` == x2;
  # independent of `set varabbrev`). b34jg lines 395-396 rendered as parse errors
  # for 71 days under a wrong "source typo" ruling because this rule was
  # unimplemented. Test written RED-first against the unfixed converter.
  expect_equal(convert_stata_expr("(cd_ed_ con _1 -1)/6"), "(cd_ed_con_1 -1)/6")
  expect_equal(convert_stata_expr("(cd_ed_ con _2 -1)/6"), "(cd_ed_con_2 -1)/6")
  expect_equal(convert_stata_expr("(x 2)"), "(x2)")            # digit runs glue too
  expect_equal(convert_stata_expr("price + weight"), "price + weight")  # never across operators
  # Never inside string literals:
  expect_equal(convert_stata_expr('q1079 == "Associate degree in college (2-year)"'),
               'q1079 == "Associate degree in college (2-year)"')
  # End-to-end: the mutate() emitted for the b34jg line must be parseable R.
  parsed <- list(variables = list(target = "cd_ed_c_1",
                                  expression = "(cd_ed_ con _1 -1)/6"),
                 raw = "gen cd_ed_c_1 = (cd_ed_ con _1 -1)/6")
  out <- convert_gen(parsed, NULL)
  expect_silent(parse(text = out$r_code))
})

test_that("fragment gluing is scoped to parenthesized RHS position only (2nd-auditor narrowing)", {
  # Independent 2nd triple pass + own reproduction (2026-08-05): Stata does NOT
  # glue at expression top level (`gen t = ab c_def` -> invalid 'c_def' r(198))
  # and does NOT glue inside `if` qualifiers (`replace y = 9 if cd_ed_ con _1
  # == 3` -> invalid 'con' r(198), reproduced in real Stata 19 this session).
  # Gluing is identifier scanning inside parenthesized subexpressions in
  # RHS/expression position. A blanket strip would silently compute where
  # Stata errors. Written RED-first against the over-broad first fix.
  expect_equal(convert_stata_expr("ab c_def"), "ab c_def")       # depth 0: no glue
  expect_equal(convert_stata_expr("(ab c_def)"), "(abc_def)")    # depth >0: glue
  expect_equal(convert_if_qualifier("cd_ed_ con _1 == 3"),
               "cd_ed_ con _1 == 3")                              # qualifier: never glue
  expect_equal(convert_if_qualifier("(cd_ed_ con _1) == 3"),
               "(cd_ed_ con _1) == 3")                            # qualifier even in parens
  # The b34jg lines stay fixed (parenthesized RHS):
  expect_equal(convert_stata_expr("(cd_ed_ con _1 -1)/6"), "(cd_ed_con_1 -1)/6")
})
