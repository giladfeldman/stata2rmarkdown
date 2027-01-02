# Missing values in conditions: Stata treats a missing value as larger than every number, R's filter() leaves the
# row out. Every number here was given by Stata 19 on the same ten rows (2027-01-02).

ten_rows <- function() {
  i <- 0:9
  data.frame(id = i + 1, y = c(1:8, NA, NA), z = c(101, 102, NA, 4, 105, 106, NA, 8, NA, 110), g = 1 + i %% 2,
             g1 = i %% 2, s = ifelse(i %% 2 == 0, "a", ""), w = (i * i) %% 7 + 1)
}

run_do <- function(cmds, data = ten_rows()) {
  f <- tempfile(fileext = ".do")
  on.exit(unlink(f))
  writeLines(cmds, f)
  p <- parse_do(f)
  x <- suppressWarnings(convert_all_commands(p))
  exported <- mget(getNamespaceExports("dplyr"), envir = asNamespace("dplyr"), inherits = TRUE)
  e <- new.env(parent = list2env(exported, parent = globalenv()))     # as after library(dplyr)
  e$data <- data
  e$out <- utils::capture.output(suppressWarnings(suppressMessages(
    for (one in x) eval(parse(text = paste(one$r_code, collapse = "\n")), e))))
  d <- x[[length(x)]]$directives
  e$status <- vapply(d, function(one) one$status, "")
  e$detail <- paste(unlist(lapply(d, function(one) one$detail)), collapse = " ")
  e$last <- p[[length(p)]]
  e
}

# What the Stata run wrote down: rows, values that are not missing, their sum, their sum weighted by id;
# for summarize, regress and correlate the number of rows used.
outcome <- function(cmd) {
  e <- run_do(c("summarize y", cmd))         # r(mean) and r(sd) are those of y
  if (any(e$status != "converted")) return(paste("reported as", paste(e$status, collapse = " ")))
  word <- sub(" .*", "", cmd)
  used <- switch(word, summarize = e$.r_N, regress = stats::nobs(e$model),
                 correlate = sum(stats::complete.cases(eval(parse(text = .analysis_data_expr(e$last)), e)[, c("w", "id")])))
  if (!is.null(used)) return(as.character(used))
  x <- as.numeric(e$data[[switch(word, replace = "w", gen = "q", "id")]])
  paste(nrow(e$data), sum(!is.na(x)), sum(x, na.rm = TRUE), sum(x * e$data$id, na.rm = TRUE))
}

test_that("a condition selects the rows Stata selects, in every command that takes one", {
  skip_on_cran()                             # about 675 conversions
  truth <- utils::read.csv(test_path("stata19-if-conditions.csv"), colClasses = "character")
  expect_gt(nrow(truth), 600)
  got <- vapply(truth$command, function(cmd) tryCatch(outcome(cmd), error = function(err) paste("error:", conditionMessage(err))), "")
  want <- trimws(paste(truth$n, truth$values, truth$sum, truth$sum_by_id))
  bad <- got != want
  expect_identical(paste(truth$command, "| R", got, "| Stata", want)[bad], character())
})

test_that("missing() and mi() count an empty text, also in rows that `set obs` added", {
  two <- data.frame(id = 1:2, s = c("a", "b"))       # the example of the GitHub audit of 2027-01-02
  for (cmd in c("count if missing(s)", "count if mi(s)", "count if missing(s, id)", "count if s == \"\"")) {
    e <- run_do(c("set obs 4", cmd, "gen n = r(N)"), two)
    expect_equal(unique(e$data$n), 2, info = cmd)
  }
  expect_equal(run_do(c("set obs 4", "drop if missing(s)"), two)$data$id, 1:2)
})

test_that("missing() works on labelled, date and factor columns", {
  d <- data.frame(id = 1:3)
  d$date <- as.Date("2020-01-01") + c(0, NA, 2)
  d$time <- as.POSIXct(d$date)
  d$f <- factor(c("u", NA, "v"))
  if (requireNamespace("haven", quietly = TRUE)) {
    d$num <- haven::labelled(c(1, NA, 2), c(a = 1, b = 2))
    d$txt <- haven::labelled(c("a", "", "b"), c(A = "a"))
  }
  for (v in names(d)[-1]) expect_equal(run_do(sprintf("keep if missing(%s)", v), d)$data$id, 2L, info = v)
})

test_that("egen reads a comparison with a missing value as Stata does", {
  # the sum of q * id in Stata 19: over all rows, and with `bysort g:`
  stata <- list("total(y > 5)" = c(275, 140), "total(missing(y))" = c(110, 55), "total(y == z)" = c(165, 85),
                "total(inrange(y, 2, 5))" = c(220, 110), "mean(y > 5)" = c(27.5, 28), "total(s == \"\")" = c(275, 150),
                "total(!missing(y, s))" = c(220, 100), "total((y > 4) * w)" = c(990, 505), "count(y > 5)" = c(550, 275),
                "total(y < .)" = c(440, 220), "total(cond(y > 5, w, 0))" = c(825, 430), "mean(cond(missing(y), ., w))" = c(151.25, 151.25))
  for (q in names(stata)) {
    for (k in 1:2) {
      e <- run_do(paste0(c("", "bysort g: ")[k], "egen q = ", q))
      expect_equal(sum(e$data$q * e$data$id), stata[[q]][k], tolerance = 1e-6, info = paste(q, k))
    }
  }
})

test_that("text results follow the condition", {
  # the ten values in Stata 19
  stata <- c("replace s = \"m\" if missing(s)" = "a,m,a,m,a,m,a,m,a,m", "replace s = \"x\" if s == \"a\" & y > 4" = "a,,a,,x,,x,,x,",
             "gen s2 = cond(s == \"\", \"none\", s)" = "a,none,a,none,a,none,a,none,a,none")
  for (q in names(stata)) {
    d <- run_do(q)$data
    expect_identical(paste(d[[ncol(d) - startsWith(q, "replace")]], collapse = ","), stata[[q]], info = q)
  }
})

test_that("expand makes the copies Stata makes, and puts them last", {
  # the ids in Stata 19, after the ten original rows. A count under 1 or missing leaves the row once.
  stata <- list("expand w" = c(2, 3, 3, 3, 3, 4, 4, 5, 5, 6, 6, 6, 6, 7, 9, 10, 10, 10, 10), "expand w if y > 4" = c(5, 5, 6, 6, 6, 6, 7, 9, 10, 10, 10, 10),
                "expand w - 3" = c(3, 6, 10), "expand =w-3" = c(3, 6, 10), "expand z/40" = c(1, 1, 2, 2, 5, 5, 6, 6, 10, 10),
                "expand 2.5" = rep(1:10, each = 2), "expand 2.4" = 1:10, "expand 0" = NULL, "expand -1" = NULL, "expand y > 5" = NULL,
                "expand _n if y < 5" = c(2, 3, 3, 4, 4, 4))
  for (q in names(stata)) {
    e <- run_do(q)
    expect_equal(e$data$id, c(1:10, stata[[q]]), info = q)
    expect_identical(unique(e$status), "converted", info = q)
  }
})

# Found by the cross-model review of 2027-01-02 (Sonnet), each number from Stata 19
test_that("`if` and `in` together select the rows that meet both", {
  for (q in list(list("summarize w if missing(y) | y == 1 in 2/9", 1), list("summarize w if y > 5 in 1/9", 4),
                 list("correlate w id if y > 5 in 1/9", 4), list("summarize w if y != 3 in 1/8", 7))) {
    e <- run_do(q[[1]])
    used <- if (startsWith(q[[1]], "summ")) e$.r_N else nrow(eval(parse(text = .analysis_data_expr(e$last)), e))
    expect_equal(used, q[[2]], info = q[[1]])
  }
})

test_that("a condition on one observation holds for every row", {
  d <- ten_rows()
  d$T <- d$g1                 # columns with the name of something in R
  d$pi <- d$g1
  stata <- c("replace w = w*2 if y[1] == 1" = 58, "replace w = w*2 if y[_N] == 1" = 29,
             "replace w = 9 if T == 1" = 58, "replace w = 9 if pi == 1" = 58, "gen w2 = cond(y[1] == 1, w, 0)" = 29)
  for (q in names(stata)) {
    e <- run_do(q, d)
    expect_equal(sum(e$data[[if (startsWith(q, "gen")) "w2" else "w"]]), stata[[q]], info = q)
    expect_equal(nrow(e$data), 10, info = q)
  }
})

test_that("a missing value is read without a space before it", {
  for (q in list(list("keep if y<.", 8), list("keep if y>=.", 2), list("drop if y>.", 10), list("keep if y<.&z<.", 6), list("keep if y!=.", 8))) {
    expect_equal(nrow(run_do(q[[1]])$data), q[[2]], info = q[[1]])
  }
  expect_match(convert_if_qualifier("y<.5"), "y < ?\\.5|y<0?\\.5")
})

test_that("text from `generate ... if` is empty, not missing, in the other rows", {
  e <- run_do(c('gen a = "x" if y > 5', 'gen b = cond(y > 5, "x", "")', "count if a != b"))
  expect_equal(e$.r_N, 0)
  expect_identical(e$data$a, e$data$b)
})

test_that("r() in the condition of a Stata command that replaces it first is reported", {
  for (q in c("regress w id if y < r(mean)", "mixed w id if y > r(mean) || g:")) {
    f <- tempfile(fileext = ".do")
    writeLines(c("summarize y", q), f)
    d <- suppressWarnings(convert_all_commands(parse_do(f)))[[2]]$directives
    expect_true("approximated" %in% vapply(d, function(one) one$status, ""), info = q)
    expect_match(paste(unlist(lapply(d, function(one) one$detail)), collapse = " "), "replaces r() before", fixed = TRUE, info = q)
    unlink(f)
  }
  for (q in c("regress w id if y < 4", "replace w = 1 if y < r(mean)", "summarize w if y < r(mean)")) {
    expect_identical(unique(run_do(c("summarize y", q))$status), "converted", info = q)
  }
})

# Second review of 2027-01-02 (Sonnet), each number from Stata 19
test_that("!, inlist() and text functions select the rows Stata selects", {
  d <- data.frame(id = 1:10, y = c(1:8, NA, NA), z = c(101, 102, NA, 4, 105, 106, NA, 8, NA, 110), g = rep(1:2, 5), w = rep(1:2, 5),
                  s = c("a", "", "b", "a", "", "c", "a", "", "b", "c"), d = c(0, 1, NA, 0, 1, NA, 0, 1, NA, 0))
  stata <- c("!d == 1" = 4, "!d == 0" = 6, "!(d == 1)" = 7, "!d" = 4, "!d & y > 5" = 2, "-d == -1" = 3, "!y > 5" = 0, "~d == 1" = 4, "~missing(y)" = 8,
             "inlist(1, w, g)" = 5, "inlist(y, z, w)" = 5, "inlist(y, 1, 2, .)" = 4, "inlist(s, \"a\", \"\")" = 6, "!inlist(y, 1, 2)" = 8,
             "inlist(d, 0, 1)" = 7, "strlen(s2) > 0" = 4, "s2 != \"a\"" = 9, "upper(s2) == \"A\"" = 1)
  for (q in names(stata)) {
    expect_equal(nrow(run_do(c("gen s2 = s if id > 5", paste("keep if", q)), d)$data), stata[[q]], info = q)
    expect_equal(sum(run_do(c("gen s2 = s if id > 5", paste("gen k =", q)), d)$data$k), stata[[q]], info = paste("gen", q))
  }
})

test_that("a range that counts from the last row selects those rows", {
  for (q in list(list("summarize id in -3/l", 3), list("summarize id in -5/-2", 4), list("summarize id if y > 5 in -4/l", 4), list("summarize id in f/3", 3))) {
    expect_equal(run_do(q[[1]])$.r_N, q[[2]], info = q[[1]])
  }
})

test_that("egen tag() gives 0 to a missing value", {
  expect_equal(sum(run_do("egen t = tag(y)")$data$t), 8)
  expect_equal(run_do("egen t = tag(s)", data.frame(y = c(1:4, NA), s = c("a", "", "b", "a", "")))$data$t * 1, c(1, 0, 1, 0, 0))
  expect_equal(sum(run_do("egen t = tag(y g)")$data$t), 8)
})

test_that("a replace that reads its own earlier rows is reported", {
  for (q in c("replace y = y[_n-1] if missing(y)", "bysort g: replace y = y[_n-1] + 1 if _n > 1", "replace y = y - y[1]")) {
    expect_true("approximated" %in% run_do(q)$status, info = q)
  }
  for (q in c("replace y = z[_n-1] if missing(y)", "replace y = y[_n+1] if missing(y)", "replace y = y[_N] + 1", "gen k = y[_n-1]")) {
    expect_false("approximated" %in% run_do(q)$status, info = q)
  }
})

test_that("a condition the converter cannot read is not turned into another one", {
  x <- convert_if_qualifier("y ==== 3")
  expect_identical(x, convert_stata_expr("y ==== 3", glue_fragments = FALSE))
  expect_null(.s2r_condition("(y > 3"))
})
