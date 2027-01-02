# Commands the converter used to leave out without saying so. `set obs 4` on two
# rows then `count` printed 2 while the status read "all directives converted".
# Expected values follow the Stata manual: [D] obs (added rows hold missing
# values, "" for text; the number cannot be made smaller).

convert_lines <- function(...) {
  f <- tempfile(fileext = ".do"); on.exit(unlink(f))
  writeLines(c(...), f)
  convert_all_commands(parse_do(f))
}
status_of_lines <- function(...) {
  res <- conversion_result(build_conversion_ledger(convert_lines(...)), rendered = TRUE,
                           chunk_errors = 0L, knit_notes = 0L)
  open <- result_to_list(res)$not_converted
  list(status = res$status, ok = res$ok, open = vapply(open, function(e) e$directive, character(1)))
}
# Runs the code written for the commands on `data`, returns the data and what was printed.
run_lines <- function(data, ...) {
  env <- new.env(parent = globalenv()); env$data <- data
  out <- capture.output(for (x in convert_lines(...)) eval(parse(text = paste(x$r_code, collapse = "\n")), env))
  list(data = env$data, out = out)
}

test_that("set obs adds rows, count sees them, and the command is in the ledger", {
  r <- run_lines(data.frame(id = 1:2), "set obs 4", "count")
  expect_identical(r$data$id, c(1L, 2L, NA, NA))
  expect_match(r$out, "Count: 4", fixed = TRUE)
  led <- build_conversion_ledger(convert_lines("set obs 4"))
  expect_identical(vapply(led$entries, function(e) e$directive, character(1)), c(c1 = "set obs 4"))
  expect_identical(led$entries[[1]]$status, "converted")
})

test_that("set obs: same size, smaller size, repeated, prefixed, computed from _N", {
  two <- data.frame(id = 1:2)
  expect_identical(run_lines(two, "set obs 2")$data, two)
  expect_error(run_lines(two, "set obs 1"), "2 observations")
  expect_identical(nrow(run_lines(two, "set obs 3", "set obs 5")$data), 5L)
  expect_identical(nrow(run_lines(two, "quietly set obs 4")$data), 4L)
  expect_identical(nrow(run_lines(two, "set obs `=_N+1'")$data), 3L)
  expect_identical(nrow(run_lines(two, "local n 6", "set obs `n'")$data), 6L)
})

test_that("set obs keeps types, value labels, variable labels and the class of the table", {
  d <- dplyr::tibble(
    n = c(1.5, 2), s = c("a", "b"), l = haven::labelled(c(1, 2), c(no = 1, yes = 2), label = "Answer"),
    f = factor(c("u", "v")), d = as.Date(c("2020-01-01", "2020-01-02")))
  attr(d$n, "label") <- "Income"
  for (x in list(d, as.data.frame(d))) {
    r <- run_lines(x, "set obs 3")$data
    expect_identical(class(r), class(x))
    expect_identical(lapply(r, attributes), lapply(x, attributes))
    expect_identical(as.data.frame(r[1:2, ])$s, c("a", "b"))
    expect_identical(r$s[3], "")
    expect_true(all(is.na(r$n[3]), is.na(r$l[3]), is.na(r$f[3]), is.na(r$d[3])))
    expect_identical(as.numeric(r$n), c(1.5, 2, NA))
  }
})

test_that("set obs on empty data", {
  expect_identical(dim(run_lines(NULL, "set obs 3")$data), c(3L, 0L))
  expect_identical(dim(run_lines(data.frame(), "set obs 3")$data), c(3L, 0L))
  expect_identical(run_lines(data.frame(x = numeric(0)), "set obs 2")$data$x, c(NA_real_, NA_real_))
  # after clear the old rows are gone, as in Stata
  expect_identical(dim(run_lines(data.frame(id = 1:2), "clear", "set seed 1", "set obs 3")$data), c(3L, 0L))
  x <- convert_lines("use \"a.dta\"", "drop _all", "set obs 3")[[3]]
  env <- new.env(); env$data <- data.frame(id = 1:2)
  eval(parse(text = x$r_code), env)
  expect_identical(dim(env$data), c(3L, 0L))
  # a data file that could not be loaded does not become an invented dataset
  x <- convert_lines("use \"gone.dta\", clear", "set obs 3")[[2]]
  env <- new.env(); env$data <- NULL
  expect_error(eval(parse(text = x$r_code), env), "no data")
})

test_that("a set obs that cannot be read is reported", {
  for (cmd in c("set obs", "set obs `k'", "set obs 2.5", "set obs -1", "set obs x")) {
    x <- status_of_lines(cmd)
    expect_false(x$ok, info = cmd)
    expect_length(x$open, 1L)
  }
})

test_that("a set command is left out of the ledger only when it is known to be harmless", {
  for (cmd in c("set type double", "set level 90", "set emptycells drop", "set rng kiss32", "set maxiter 5",
                "set seed 1", "set ob 4", "set nosuchsetting 1", "set",
                "set dp comma", "set output error", "set sortmethod qsort", "set fvbase off")) {
    x <- status_of_lines("summarize y", cmd)
    expect_false(identical(x$status, "complete"), info = cmd)
    expect_true(cmd %in% x$open, info = cmd)
  }
  for (cmd in c("set more off", "set matsize 800", "set maxvar 5000", "set mem 500m", "set memory 1g", "set linesize 200",
                "set scheme s1mono", "set graphics off", "set trace on",
                # shown by the manual entry [R] set to change the display, or whether a command stops, and no more
                "set varabbrev off", "set cformat %9.2f", "set pformat %5.3f", "set sformat %8.2f",
                "set showbaselevels on", "set showemptycells off", "set showomitted off", "set fvlabel off",
                "set fvwrap 2", "set lstretch off", "set iterlog off", "set dots off", "set maxdb 50")) {
    x <- status_of_lines("summarize y", cmd)
    expect_length(x$open, 0L)
  }
})

test_that("clear is reported when later commands would still run on the old data", {
  lost <- status_of_lines("use \"a.dta\"", "summarize y", "clear", "summarize y")
  expect_true("clear" %in% lost$open)
  for (src in list(c("clear all", "use \"a.dta\"", "summarize y"),
                   c("use \"a.dta\"", "clear", "set more off", "use \"b.dta\"", "summarize y"),
                   c("use \"a.dta\"", "clear", "set obs 5", "count"),
                   c("use \"a.dta\"", "clear matrix", "summarize y"),
                   c("use \"a.dta\"", "summarize y", "clear all"))) {
    expect_false(any(grepl("^clear", status_of_lines(src)$open)), info = paste(src, collapse = "; "))
  }
})

test_that("a loader counts as replacing the data only when its R code loads something", {
  x <- convert_lines("use \"a.dta\", clear", "sysuse auto", "summarize price")
  d <- x[[2]]$directives[[1]]
  expect_identical(d$status, "not_converted")
  expect_match(d$detail, "still work on the data loaded before", fixed = TRUE)
  for (src in c("sysuse auto", "webuse auto", "import delimited \"b.csv\"", "insheet using \"b.csv\"", "input x")) {
    expect_true("clear" %in% status_of_lines("use \"a.dta\"", "clear", src, "summarize price")$open, info = src)
  }
  # control: nothing was loaded before, so no old data can be meant
  expect_false(grepl("loaded before", convert_lines("sysuse auto")[[1]]$directives[[1]]$detail))
})

test_that("version with a command, display of a value and a macro increment are reported", {
  for (cmd in c("version 8: regress y x", "display \"N = \" r(N)", "display _b[x]", "di \"mean `r(mean)'\"",
                "local ++i", "local i--")) {
    x <- status_of_lines("summarize y", cmd)
    expect_true(cmd %in% x$open, info = cmd)
  }
  for (cmd in c("version 17", "version 14.2", "display \"all done\"", "di as text \"Table 1\" _newline",
                "display \"a\" _col(20) \"b\"", "display")) {
    expect_length(status_of_lines("summarize y", cmd)$open, 0L)
  }
})

test_that("the rendered report carries out set obs, also without a data file", {
  skip_if_not_installed("rmarkdown"); skip_if_not(rmarkdown::pandoc_available(), "pandoc not available")
  tmp <- tempfile("s2r-obs-"); dir.create(tmp); on.exit(unlink(tmp, recursive = TRUE))
  haven::write_dta(data.frame(id = c(1, 2)), file.path(tmp, "d.dta"))
  run <- function(name, lines) {
    f <- file.path(tmp, paste0(name, ".do")); writeLines(lines, f)
    res <- suppressWarnings(suppressMessages(convert_do_to_rmd(
      f, dta_path = if (name == "file") file.path(tmp, "d.dta"), output_dir = tmp, render_html = TRUE)))
    list(res = res, html = paste(readLines(file.path(tmp, paste0(name, ".html")), warn = FALSE), collapse = "\n"))
  }
  a <- run("file", c("use \"d.dta\", clear", "set obs 4", "count"))
  expect_match(a$html, "Count: 4", fixed = TRUE)
  expect_identical(a$res$status, "complete")
  b <- run("sim", c("clear", "set obs 5", "gen x = 1", "count"))
  expect_match(b$html, "Count: 5", fixed = TRUE)
  expect_identical(b$res$status, "complete")
  small <- run("small", c("set obs 5", "set obs 3", "count"))
  expect_false(small$res$ok)
  # no data file: the commands run in the order of the .do file
  counts <- function(x) as.integer(regmatches(x$html, gregexpr("(?<=Count: )[0-9]+", x$html, perl = TRUE))[[1]])
  ord <- run("order", c("set obs 2", "count", "set obs 4", "count"))
  expect_identical(counts(ord), c(2L, 4L))
  expect_identical(ord$res$status, "complete")
  twice <- run("twice", c("clear", "set obs 10", "gen x = 7001", "count", "display x + 1", "clear", "set obs 5",
                          "gen x = 8001", "count", "display x + 1"))
  expect_identical(counts(twice), c(10L, 5L))
  expect_match(twice$html, "## 7002", fixed = TRUE)
  expect_match(twice$html, "## 8002", fixed = TRUE)
  expect_identical(twice$res$status, "complete")
  # the same before the first data file
  pre <- run("pre", c("set obs 2", "count", "set obs 4", "count", "use \"d.dta\", clear", "count"))
  expect_identical(counts(pre)[1:2], c(2L, 4L))
})

test_that("files without set obs keep their layout, and a moved command stays reported", {
  x <- status_of_lines("summarize y", "keep if g == 1", "summarize y")
  expect_true("order of the commands in the .do file" %in% x$open)
  # sysuse loads nothing here, so the report does move the commands after it
  x <- status_of_lines("sysuse auto", "summarize y", "keep if g == 1", "summarize y")
  expect_true("order of the commands in the .do file" %in% x$open)
  x <- status_of_lines("set obs 2", "count", "set obs 4", "count")
  expect_length(x$open, 0L)
})

# Commands between `clear` and the next dataset.
test_that("clear before a `set obs` that has no R code is reported", {
  for (n in c("`=50*100'", "1e4", "`=r(N)'")) {
    expect_true("clear" %in% status_of_lines("use \"a.dta\"", "clear", paste("set obs", n), "count")$open, info = n)
  }
})

test_that("clear is not reported when only commands that leave the data alone stand before the next `use`", {
  for (cmd in c("estimates clear", "est drop _all", "label define yn 0 \"no\" 1 \"yes\"", "label drop _all",
                "graph drop _all", "matrix drop _all", "matrix A = (1,2)")) {
    expect_false("clear" %in% status_of_lines("use \"a.dta\"", "clear", cmd, "use \"b.dta\"")$open, info = cmd)
  }
  # controls: these work on the data in memory
  for (cmd in c("matrix accum A = x y", "label variable x \"a\"", "summarize y")) {
    expect_true("clear" %in% status_of_lines("use \"a.dta\"", "clear", cmd, "use \"b.dta\"")$open, info = cmd)
  }
})

test_that("a report that starts its data with set obs does not say that no data were loaded", {
  rmd <- function(...) {
    f <- tempfile(fileext = ".do"); d <- tempfile(); dir.create(d); on.exit(unlink(c(f, d), recursive = TRUE))
    writeLines(c(...), f)
    suppressWarnings(suppressMessages(convert_do_to_rmd(f, output_dir = d, render_html = FALSE)))
    readLines(list.files(d, "[.]Rmd$", full.names = TRUE)[1], encoding = "UTF-8", warn = FALSE)
  }
  expect_false(any(grepl("Data not loaded", rmd("clear", "set obs 5", "gen x = 1", "count"))))
  expect_false(any(grepl("No data file is loaded", rmd("set obs 5", "count"))))
  # controls
  expect_true(any(grepl("Data not loaded", rmd("summarize y"))))
  expect_true(any(grepl("Data not loaded", rmd("use \"gone.dta\"", "set obs 5", "count"))))
})

# Counts calls instead of seconds: each command is read once per question, however
# long the file is. Reading all commands again for every command took minutes.
test_that("the data state reads each command once, not once per command", {
  f <- tempfile(fileext = ".do"); on.exit(unlink(f))
  writeLines(c("use \"a.dta\"", rep(c("gen x = 1", "summarize x"), 20), "clear", "set obs 3"), f)
  p <- parse_do(f)
  calls <- 0L
  real <- .s2r_empties_data
  testthat::local_mocked_bindings(.s2r_empties_data = function(cmd) { calls <<- calls + 1L; real(cmd) })
  x <- convert_all_commands(p)
  expect_length(x, length(p))
  expect_identical(calls, length(p))
})
