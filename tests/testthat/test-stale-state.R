# A later command must never work with what an earlier one, or an earlier
# conversion, left behind: saved results r() and e(), the fitted model, the data
# emptied by `clear` or `drop _all`, the panel setting. Expected values follow
# the Stata manuals ([R] Stored results, [D] count, [D] clear, [D] append,
# [D] drop, [P] preserve).

conv <- function(..., dta_info = NULL) {
  f <- tempfile(fileext = ".do"); on.exit(unlink(f))
  writeLines(c(...), f)
  convert_all_commands(parse_do(f), dta_info)
}
open_of <- function(x) {
  out <- unlist(lapply(x, function(r) vapply(r$directives, function(e) if (e$status == "not_converted") e$text else NA_character_, "")))
  out[!is.na(out)]
}
last <- function(x) x[[length(x)]]
code_of <- function(x) paste(x$r_code, collapse = "\n")
run_conv <- function(x, data = NULL) {
  env <- new.env(parent = asNamespace("dplyr")); env$data <- data
  out <- capture.output(for (r in x) eval(parse(text = code_of(r)), env))
  list(env = env, data = env$data, out = out)
}
ten <- data.frame(id = 1:10, g = rep(1:2, 5), y = c(1:8, NA, NA), z = 101:110)
given <- list(data = data.frame(id = 1:2))

test_that("count sets r(N), which replaces every value of an earlier summarize", {
  x <- run_conv(conv("summarize y", "count", "display r(N)", "gen n = r(N)"), ten)
  expect_match(last(x$out), "^10")
  expect_identical(unique(x$data$n), 10L)
  x <- run_conv(conv("summarize y", "count if g == 1", "display r(N)"), ten)
  expect_identical(grep("Count: 5", x$out, fixed = TRUE), length(x$out) - 1L)
  expect_match(last(x$out), "^5")
  x <- run_conv(conv("count in 1/3", "display r(N)"), ten)
  expect_match(last(x$out), "^3")
  # the condition itself still reads the values of the command before
  x <- run_conv(conv("summarize y", "count if y > r(mean)", "display r(N)"), ten)
  # (a missing value is larger than any number: 4 numbers above 4.5 and 2 missing)
  expect_match(last(x$out), "^6")
  x <- conv("summarize y", "count", "gen m = y - r(mean)")
  expect_true("gen m = y - r(mean)" %in% open_of(x))
  expect_error(run_conv(x, ten), "r(mean) is not available", fixed = TRUE)
})

test_that("a command that sets r() in Stata leaves no older r() value to a later one", {
  setters <- c("tabulate g", "centile y", "_pctile y", "ttest y, by(g)", "ranksum y, by(g)", "correlate y z",
               "regress y z", "logit g y", "test z", "lincom z", "margins, dydx(*)", "tabstat y", "codebook y",
               "describe", "levelsof g", "inspect y", "heckman y z", "mean y", "my_program y",
               "clear all", "clear results", "xtset id g", "merge 1:1 id using \"b.dta\"", "collapse (mean) y",
               "duplicates drop", "do \"other.do\"", "simulate m=r(mean): prog", "by g: summarize y",
               "bysort g: count", "if r(N) > 3 {\n count\n}", "foreach v of varlist y* {\n count\n}")
  for (s in setters) {
    for (use in c("gen m = r(mean)", "replace z = r(N)", "keep if y < r(max)", "display r(N)",
                  "regress y z if y > r(min)", "drop if y > r(sd)", "count if y > r(mean)")) {
      if (s == "clear all" && grepl("^count", use)) next   # nothing is left to count: 0, whatever the condition
      x <- conv("summarize y", strsplit(s, "\n")[[1]], use)
      expect_true(use %in% open_of(x), info = paste(s, "->", use))
      expect_error(eval(parse(text = code_of(last(x))), list2env(list(data = ten, .r_mean = 1, .r_N = 1))),
                   "is not available", info = paste(s, "->", use))
    }
  }
})

test_that("commands that leave r() alone keep the value usable", {
  for (k in c("gen a = 1", "replace z = 2", "sort y", "rename z zz", "local i 3", "global G x",
              "format y %9.0g", "label variable y \"Y\"", "preserve", "set more off", "display 3", "return list",
              "expand 2", "assert id > 0", "set seed 1", "tempvar t", "scalar s = 1", "quietly gen b = 1")) {
    x <- conv("summarize y", k, "gen m = r(mean)")
    expect_false("gen m = r(mean)" %in% open_of(x), info = k)
  }
  # text in quotes is no use of a saved result
  x <- conv("count", "label variable y \"see r(mean)\"", "replace y = 1 if g == 2")
  expect_length(open_of(x), 0L)
})

# What Stata 19 does, found by running each command after `regress` and
# `summarize` and comparing r() and e() before and after.
keeps_r <- c("la var z \"Z\"", "lab var z \"Z\"", "label define l 1 \"a\"", "label values g l", "label drop l", "gsort -y", "loc i 3",
             "gl G x", "mat A = (1,2)", "matrix A = (1,2)", "matrix list A", "graph export \"a.png\", replace", "gr export \"a.png\"",
             "graph close", "ge a = 1", "ren z zz", "so y", "order y", "di 3", "sa \"b.dta\", replace", "notes: text", "char y[a] b",
             "est store m1", "estimates store m1", "estimates title: a", "predict yh", "return clear", "clear mata", "clear _all",
             "encode s, gen(t)", "mark a", "putexcel A1=1", "file close _all", "timer on 1", "export delimited \"a.csv\"",
             "outsheet using \"a.csv\"", "version 14", "tokenize a b", "mata: x = 1", "frame create f", "contract g", "fillin g id")
ends_r <- c("label list", "la li l", "label dir", "label language", "log close", "log using \"a.log\", replace", "cap log close",
            "append using \"b.dta\"", "recode g (1=0)", "egen m2 = mean(z)", "drop z", "keep id g y", "drop if id > 3", "estimates table",
            "estimates stats", "estimates dir", "est tab m1", "est restore m1", "matrix accum A = y z", "graph save \"a.gph\"", "scatter y z",
            "destring z, replace", "reshape wide y, i(id) j(g)", "tsset id", "su z if g == 9 & nosuch", "ta g", "margins")

test_that("r() stays or goes as in Stata, also for a command in its short form", {
  for (k in keeps_r) {
    x <- conv("summarize y", k, "gen m = r(mean)")
    expect_false("gen m = r(mean)" %in% open_of(x), info = k)
  }
  for (k in setdiff(ends_r, "su z if g == 9 & nosuch")) {
    expect_true("gen m = r(max)" %in% open_of(conv("summarize y", k, "gen m = r(max)")), info = k)
  }
  # the rows are dropped, so a later model does not run on all of them
  x <- run_conv(conv("summarize z", "la var z \"Z\"", "gsort -z", "drop if z > r(mean)"), ten)
  expect_identical(nrow(x$data), 5L)
})

test_that("drop and keep leave r() alone only below version 15.1", {
  for (k in c("drop z", "keep id g y", "drop if id > 9")) {
    gone <- function(...) "gen m = r(mean)" %in% open_of(conv(..., "gen m = r(mean)"))
    for (v in c("version 15.1", "version 16", "version 19.5")) expect_true(gone(v, "summarize y", k), info = paste(v, k))
    for (v in c("version 15", "version 14.2", "version 9", "vers 12", "version 8.0")) expect_false(gone(v, "summarize y", k), info = paste(v, k))
    expect_false(gone("version 17", "summarize y", paste("version 14:", k)), info = k)
  }
  x <- conv("summarize y", "drop if z > 105", "gen m = r(mean)")
  expect_match(code_of(last(x)), "15.1", fixed = TRUE)
})

test_that("a model in a block, a loop or behind a prefix ends the one before it", {
  ends_e <- list(c("quietly {", "regress y id", "}"), c("capture noisily {", "regress y id", "}"), c("foreach v of varlist x* {", "regress `v' z", "}"),
                 c("foreach v of varlist x* {", "quietly {", "regr `v' z", "}", "}"), c("foreach v of varlist x* {", "my_program `v'", "}"),
                 c("forvalues i = 1/`n' {", "regress y z", "}"), c("while `i' < 3 {", "regress y z", "}"), c("if 1 {", "regress y id", "}"), "if 1 regress y id", c("quietly {", "if 1 regress y id", "}"),
                 c("if 1 {", "display 1", "}", "else {", "regress y id", "}"),
                 "version 14: regress y id", "regr y id", "regre y id", "logi g z", "prob g z", "olog g z", "mlog g z", "tob y z, ll(0)",
                 "didregress (y) (g), group(id) time(z)", "xtdidregress (y) (g), group(id) time(z)", "margins, dydx(*) post",
                 "nlcom _b[z], post", "my_program y", "stepwise, pr(.2): regress y z", "mean y", "proportion g",
                 "ereturn clear", "ereturn post b V", "clear matrix", "clear results", "discard", "suest a b", "statsby: regress y z")
  for (e in ends_e) for (use in c("predict yh", "test z", "eststo m3")) {
    x <- conv("regress y z", e, use)
    expect_true(use %in% open_of(x), info = paste(c(e, use), collapse = " / "))
  }
  keeps_e <- list(c("quietly {", "summarize y", "gen a = 1", "}"), c("foreach v of varlist x* {", "summarize `v'", "label var `v' \"a\"", "}"),
                  "log close", "gsort -y", "drop z", "label list", "scatter y z", "margins, dydx(*)", "nlcom _b[z]", "estimates table",
                  "clear _all", "return clear", "my_list: 1" , "outreg2 using a", "esttab", "ta g", "version 14: summarize y")
  for (k in setdiff(keeps_e, "my_list: 1")) {
    expect_false("predict yh" %in% open_of(conv("regress y z", k, "predict yh")), info = paste(k, collapse = " / "))
  }
})

test_that("a program written in the .do file counts as what its commands do", {
  prog <- function(head, ...) c(paste("program define", head), ..., "end")
  sets <- function(p, k, use) use %in% open_of(conv("summarize y", "regress y z", "summarize z", p, k, use))
  show <- prog("show_reg", "args f", "matrix b = e(b)", "foreach v of local names {", "local c = b[1,`i']", "display `c'", "}",
               "if `i' == 1 local r = 2")
  expect_false(sets(show, "show_reg \"a.csv\"", "margins, dydx(*)"))
  expect_false(sets(prog("lab", "label var y \"`1'\""), "lab z", "gen m = r(mean)"))
  expect_false(sets(prog("lab", "label var y \"`1'\""), "quietly {\n lab z\n}", "margins"))
  expect_true(sets(prog("lab, rclass", "label var y \"`1'\""), "lab z", "gen m = r(mean)"))
  expect_true(sets(prog("s", "summarize y"), "s", "gen m = r(mean)"))
  # a program that fits a model, or may do so, ends the one before it
  for (b in c("regress y id", "quietly regr y id", "`0'", "`1' y id", "capture `cmd' y id", "other_program y", "if `1' == 1 regress y id",
              "if `1' == 1 `cmd' y id", "foreach v of varlist x* {\n regress y `v'\n}", "ereturn post b V")) {
    expect_true(sets(prog("f", strsplit(b, "\n")[[1]]), "f", "predict yh"), info = b)
  }
  expect_true(sets(c(prog("f", "regress y id"), prog("g2", "f")), "g2", "predict yh"))
  # the last definition counts, and the definition itself runs nothing
  expect_true(sets(c(prog("f", "display 1"), "program drop f", prog("f", "regress y id")), "f", "predict yh"))
  expect_false(sets(prog("f", "regress y id"), "display 1", "predict yh"))
})

test_that("count gives the number Stata gives, with missing values", {
  d <- data.frame(y = c(1:8, NA, NA), z = c(101, 102, NA, 4, 105, 106, NA, 8, NA, 110), g = rep(1:2, 5), s = rep(c("a", ""), 5))
  # each number is the one Stata 19 gives for these data
  stata <- c("if y > 4.5" = 6, "if y < 4.5" = 4, "if y >= 8" = 3, "if y <= 8" = 8, "if y == 8" = 1, "if y != 8" = 9, "if !(y > 4)" = 4,
             "if !(y < 4)" = 7, "if y > z" = 1, "if y < z" = 6, "if y >= z" = 4, "if y <= z" = 9, "if y == z" = 3, "if y != z" = 7,
             "if y == ." = 2, "if y != ." = 8, "if y < ." = 8, "if y >= ." = 2, "if y > ." = 0, "if y <= ." = 10, "if missing(y)" = 2,
             "if mi(y)" = 2, "if !mi(y)" = 8, "if y > 4 & z > 103" = 5, "if y > 4 | z > 103" = 7, "if y > 4 & y < ." = 4, "if g" = 10,
             "if !g" = 0, "if y + z > 110" = 5, "if -y > -5" = 6, "if (y > 4) == 1" = 6, "if s == \"a\"" = 5, "if inlist(y, 1, 2, .)" = 4,
             "if inrange(y, 2, 5)" = 4, "if !inrange(y, 2, 5)" = 6, "if y > r(mean) + r(sd)" = 4, "if y/z > 0.04" = 8, "if 4.5 < y" = 6,
             "if y > 3 in 2/9" = 6, "in 3/6" = 4, "in f/4" = 4, "in 4/l" = 7, "in 5" = 1, "in -3/l" = 3, "in l" = 1, "in -3" = 1,
             "if y > 3 in 9" = 1)
  for (q in names(stata)) {
    x <- run_conv(conv("summarize y", paste("count", q), "gen n = r(N)"), d)
    expect_equal(unique(x$data$n), unname(stata[q]), info = q)
  }
})

test_that("a count whose condition has no R code leaves no r(N)", {
  for (q in c("count if y ==== 3", "count if (y > 3", "count in 1/`k'x", "count in 5/3", "count in 0")) {
    x <- conv("summarize y", q, "display r(N)")
    expect_true("display r(N)" %in% open_of(x), info = q)
    expect_true(q %in% open_of(x), info = q)
  }
})

test_that("xtreg does not use the panel setting of data that are gone", {
  for (k in list("use \"b.dta\"", "drop _all", "clear", "xtset, clear")) {
    x <- conv("use \"a.dta\"", "xtset id", k, "xtreg y z, fe")
    expect_true("xtreg y z, fe" %in% open_of(x), info = k)
  }
  # controls: the setting is that of these data
  for (k in list("gen a = 1", c("use \"b.dta\"", "xtset id"), "xtset")) {
    expect_false("xtreg y z, fe" %in% open_of(conv("use \"a.dta\"", "xtset id", k, "xtreg y z, fe")), info = paste(k, collapse = " / "))
  }
})

test_that("a value Stata does not save is not invented", {
  for (u in c("r(p50)", "r(skewness)", "r(mu_1)")) {
    use <- paste("gen m =", u)
    expect_true(use %in% open_of(conv("summarize y", use)), info = u)
  }
  expect_true("gen m = r(sd)" %in% open_of(conv("summarize y, meanonly", "gen m = r(sd)")))
  expect_false("gen m = r(mean)" %in% open_of(conv("summarize y, meanonly", "gen m = r(mean)")))
  expect_true("gen m = r(mean)" %in% open_of(conv("gen a = 1", "gen m = r(mean)")))
})

test_that("summarize with several, all or wildcard variables saves the last one", {
  for (v in c("summarize y z", "summarize", "summarize _all", "summarize y* z*")) {
    x <- run_conv(conv("summarize y", v, "gen m = r(mean)"), ten)
    expect_identical(unique(x$data$m), mean(ten$z), info = v)
  }
})

test_that("e(), _b[] and _se[] in a command that is otherwise converted are reported", {
  for (u in c("gen s = 1 if e(sample)", "gen b = _b[z]", "replace y = y - _b[_cons]", "keep if e(sample)",
              "gen n = e(N)", "test _b[z] = 1", "lincom _b[z] * 2", "summarize y if e(sample)", "count if e(sample)", "gen t = _b[z] / _se[z]")) {
    x <- conv("regress y z", u)
    expect_true(u %in% open_of(x), info = u)
    expect_error(eval(parse(text = code_of(last(x))), list2env(list(data = ten))), "is not available", info = u)
  }
})

test_that("a model that was not fitted is not replaced by the one before it", {
  est <- c("heckman y z", "qreg y z", "svy: regress y z", "bootstrap, reps(5): regress y z", "glm y z",
           "eststo: regress y z", "eststo m2: regress y z", "anova y g", "mi estimate: regress y z", "capture xtlogit y z",
           "csdid y z, ivar(id)", "var y z", "est restore m1", "estimates restore m1", "clear all", "stcox z", "regr y z",
           "xtivreg y (z=g), fe", "mmoulton y z, cluster(g)", "do \"other.do\"")
  for (e in est) {
    for (use in c("predict yh", "predict r1, resid", "margins, dydx(*)", "test z", "lincom z", "coefplot", "eststo m3")) {
      x <- conv("regress y z", e, use)
      expect_true(use %in% open_of(x), info = paste(e, "->", use))
      expect_error(eval(parse(text = code_of(last(x))), list2env(list(data = ten, model = 1, models = list()))),
                   "is not available", info = paste(e, "->", use))
    }
  }
  for (k in c("summarize y", "gen a = 1", "levelsof g", "estimates store m1", "test z", "logit g z",
              "estimates store m1\nestimates restore m1", "est store m1\nheckman y z\nest restore m1")) {
    expect_false("predict yh" %in% open_of(conv("regress y z", strsplit(k, "\n")[[1]], "predict yh")), info = k)
  }
  # the restored model is an older one than the R code has
  expect_true("predict yh" %in% open_of(conv("regress y z", "est store m1", "logit g z", "est restore m1", "predict yh")))
  # the command behind `eststo name:` is not run, so nothing older may be stored under its name
  x <- conv("regress y z", "eststo m2: logit g z")
  expect_error(eval(parse(text = code_of(last(x))), list2env(list(model = 1, models = list()))), "is not available")
})

test_that("oneway leaves the fitted model in place, as in Stata", {
  x <- run_conv(conv("regress y z", "oneway y g", "predict yh", "summarize yh"), ten)
  expect_s3_class(x$env$model, "fixest")
})

test_that("clear is reported when the data came from the user", {
  for (after in c("summarize id", "merge 1:1 id using \"b.dta\"", "gen x = 1", "joinby id using \"b.dta\"",
                  "import delimited \"b.csv\"", "drawnorm x, n(5)")) {
    expect_true("clear" %in% open_of(conv("clear", after, dta_info = given)), info = after)
    # control: there was nothing to clear
    expect_false("clear" %in% open_of(conv("clear", after)), info = after)
    expect_false("clear" %in% open_of(conv("set more off", "clear", after)), info = after)
  }
  for (after in c("use \"b.dta\"", "append using \"b.dta\"", "set obs 5", "set more off")) {
    expect_false("clear" %in% open_of(conv("clear", after, dta_info = given)), info = after)
  }
})

test_that("append on empty memory loads the file, and set obs then keeps it", {
  dir <- tempfile("s2r-app-"); dir.create(dir); on.exit(unlink(dir, recursive = TRUE))
  haven::write_dta(data.frame(id = 1:3, w = 4:6), file.path(dir, "b.dta"))
  env_run <- function(x, data) {
    env <- new.env(parent = globalenv()); env$data <- data; env$resolve_dta <- function(p) haven::read_dta(file.path(dir, p))
    env$bind_rows <- dplyr::bind_rows
    capture.output(for (r in x) eval(parse(text = code_of(r)), env)); env$data
  }
  for (e in c("clear", "drop _all", "clear all")) {
    d <- env_run(conv(e, "append using \"b.dta\"", "set obs 10", dta_info = given), data.frame(id = 1:2))
    expect_identical(dim(d), c(10L, 2L), info = e)
    expect_equal(as.numeric(d$w), c(4:6, rep(NA, 7)), info = e)
  }
  expect_identical(nrow(env_run(conv("append using \"b.dta\""), NULL)), 3L)
  # with data in memory the rows are added, as before
  expect_identical(nrow(env_run(conv("append using \"b.dta\"", dta_info = given), data.frame(id = 1:2))), 5L)
  # a file that cannot be read leaves no old rows
  d <- env_run(conv("clear", "append using \"gone.dta\"", dta_info = given), data.frame(id = 1:2))
  expect_identical(NROW(d), 0L)
})

test_that("set obs starts anew only when nothing has touched the data since clear", {
  new <- "the data were cleared before"
  for (k in c("append using \"b.dta\"", "merge 1:1 id using \"b.dta\"", "joinby id using \"b.dta\"", "cross using \"b.dta\"",
              "drawnorm x, n(5)", "simulate m=r(mean), reps(5): prog", "insobs 3", "odbc load, table(\"t\")", "xmluse \"b\"",
              "fdause \"b\"", "import excel \"b.xlsx\"", "svmat A", "snapshot restore 1", "frame change x", "my_loader b",
              "gen x = .", "do \"other.do\"")) {
    expect_no_match(code_of(last(conv("clear", k, "set obs 10", dta_info = given))), new, info = k)
  }
  for (k in c("set more off", "local n 3", "set seed 1", "scalar a = 1", "count", "describe")) {
    expect_match(code_of(last(conv("clear", k, "set obs 10", dta_info = given))), new, info = k)
  }
})

test_that("drop _all empties the data", {
  for (d in c("drop _all", "quietly drop _all", "drop *")) {
    x <- run_conv(conv(d, "count", dta_info = given), data.frame(id = 1:2))
    expect_identical(dim(x$data), c(0L, 0L), info = d)
    expect_match(last(x$out), "Count: 0", fixed = TRUE)
    x <- conv(d, "set obs 100", "gen a = 1", dta_info = given)
    expect_length(open_of(x), 0L)
    expect_identical(dim(run_conv(x, data.frame(id = 1:2))$data), c(100L, 1L), info = d)
  }
  # other uses of _all name every variable
  expect_identical(run_conv(conv("keep _all"), ten)$data, ten)
  # drop with a condition or a list is as before
  expect_identical(names(run_conv(conv("drop y z"), ten)$data), c("id", "g"))
})

test_that("restore brings back the panel setting of the preserved data", {
  idx <- function(x) code_of(last(x))
  x <- conv("use \"a.dta\"", "xtset id", "preserve", "use \"b.dta\"", "xtset firm", "restore", "xtreg y z, fe")
  expect_match(idx(x), "index = \"id\"", fixed = TRUE)
  x <- conv("use \"a.dta\"", "xtset id", "preserve", "drop _all", "restore", "xtreg y z, fe")
  expect_match(idx(x), "index = \"id\"", fixed = TRUE)
  x <- conv("use \"a.dta\"", "xtset id", "preserve", "xtset firm", "restore, not", "xtreg y z, fe")
  expect_match(idx(x), "index = \"firm\"", fixed = TRUE)
  x <- conv("use \"a.dta\"", "xtset id", "drop _all", "xtreg y z, fe")
  expect_match(idx(x), "the panel setting is not available", fixed = TRUE)
  x <- conv("use \"a.dta\"", "preserve", "xtset firm", "restore", "xtreg y z, fe")
  expect_match(idx(x), "the panel setting is not available", fixed = TRUE)
})

test_that("restore, not keeps the data as they are", {
  x <- run_conv(conv("preserve", "drop z", "restore, not"), ten)
  expect_identical(names(x$data), c("id", "g", "y"))
  x <- run_conv(conv("preserve", "drop z", "restore"), ten)
  expect_identical(x$data, ten)
})

test_that("nothing passes from one report into the next, or out of a failed chunk", {
  skip_if_not_installed("rmarkdown"); skip_if_not(rmarkdown::pandoc_available(), "pandoc not available")
  tmp <- tempfile("s2r-state-"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE))
  haven::write_dta(ten, file.path(tmp, "a.dta"))
  before <- ls(globalenv(), all.names = TRUE)
  run <- function(name, ..., dta = file.path(tmp, "a.dta")) {
    f <- file.path(tmp, paste0(name, ".do")); writeLines(c(...), f)
    res <- suppressWarnings(suppressMessages(convert_do_to_rmd(f, dta_path = dta, output_dir = tmp, render_html = TRUE)))
    list(res = res, html = paste(readLines(file.path(tmp, paste0(name, ".html")), warn = FALSE), collapse = "\n"))
  }
  a <- run("a", "use \"a.dta\"", "summarize y", "gen m = r(mean)", "count", "display r(N)", "regress y z", "eststo", "predict yh",
           "preserve", "summarize m")
  expect_identical(a$res$status, "complete")
  expect_identical(setdiff(ls(globalenv(), all.names = TRUE), c(before, ".Random.seed")), character(0))
  # a session that already holds such objects, as after an older version
  left <- list(.r_mean = 4711, .r_N = 4711, model = stats::lm(y ~ z, ten), data_preserved = ten)
  list2env(left, globalenv()); on.exit(rm(list = names(left), envir = globalenv()), add = TRUE)
  for (cmds in list(c("summarize nosuch", "gen m = r(mean)", "summarize m"),
                    c("predict yh", "summarize yh"), c("restore", "count"), c("eststo", "esttab"),
                    c("summarize y", "summarize nosuch", "gen m = r(mean)", "summarize m"),
                    c("summarize y", "count if nosuch == 1", "display r(N)"),
                    c("regress y z", "regress y nosuch", "predict yh", "summarize yh"),
                    c("regress y z", "regress y nosuch", "predict e, resid", "summarize e"),
                    c("regress y z", "regress y nosuch", "predict e, rstandard", "summarize e"),
                    c("regress y z", "regress y nosuch", "eststo", "esttab"))) {
    b <- run("b", "use \"a.dta\"", cmds)
    expect_false(b$res$ok, info = paste(cmds, collapse = "; "))
    expect_no_match(b$html, "4711", info = paste(cmds, collapse = "; "))
    expect_match(b$html, "is not available", info = paste(cmds, collapse = "; "))
  }
  # a skipped summarize leaves no value either
  b <- run("skip", "use \"a.dta\"", "summarize y", "drop if id > 0", "summarize y", "display r(mean)")
  expect_no_match(b$html, "## 4\\.5", info = "skipped")
  expect_false(b$res$ok)
  # the emptied data give a count of 0, and a simulation starts from there
  b <- run("drop", "use \"a.dta\"", "drop _all", "count", "set obs 100", "gen x = 1", "count")
  expect_match(b$html, "Count: 0", fixed = TRUE); expect_match(b$html, "Count: 100", fixed = TRUE)
  expect_identical(b$res$status, "complete")
})

test_that("the reports of the app and the worker are rendered apart from the session", {
  root <- test_path("..", "..", "..", "..")
  files <- file.path(root, c("app.R", "api/worker_plumber.R"))
  skip_if_not(all(file.exists(files)), "not in the repository")
  for (f in files) {
    txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
    calls <- lengths(regmatches(txt, gregexpr("<- rmarkdown::render(", txt, fixed = TRUE)))
    expect_identical(lengths(regmatches(txt, gregexpr("envir = new.env(parent = globalenv())", txt, fixed = TRUE))), calls, info = f)
  }
})
