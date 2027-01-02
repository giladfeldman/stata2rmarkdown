# expression_converter.R
# Convert Stata expressions to R expressions

#' Translate Stata date-literal functions to their numeric SIF integer
#'
#' Stata date functions like \code{tm(1999m6)} take a *date literal* whose
#' internal format (e.g. \code{1999m6}) is not valid R syntax, so passing them
#' through verbatim produces \code{Error in parse(text=...): unexpected symbol}.
#' Because the argument is always a compile-time constant, we resolve it to the
#' Stata Statistical-Internal-Format (SIF) integer at conversion time. Stata
#' stores the *display* format (\code{%tm} etc.) separately from the underlying
#' integer, so a variable created via \code{mofd()} / \code{qofd()} holds exactly
#' this integer and the comparison \code{data < 473} reproduces Stata's filter.
#'
#' Handled literal forms (offsets from the 1960 epoch Stata uses):
#' \itemize{
#'   \item \code{tm(YYYYmM)}  monthly   -> (Y-1960)*12 + (M-1)
#'   \item \code{tq(YYYYqQ)}  quarterly -> (Y-1960)*4  + (Q-1)
#'   \item \code{th(YYYYhH)}  half-year -> (Y-1960)*2  + (H-1)
#'   \item \code{tw(YYYYwW)}  weekly    -> (Y-1960)*52 + (W-1)
#'   \item \code{ty(YYYY)}    yearly    -> Y           (calendar year as-is)
#'   \item \code{td(DDmonYYYY)} daily   -> days since 1960-01-01
#' }
#' Two-argument constructor forms \code{tm(Y, M)} / \code{tq(Y, Q)} etc. are also
#' handled. Non-literal arguments (a variable or expression) are left untouched
#' here and translated to runtime helpers (\code{mofd}, \code{dofm}, ...) which
#' the generated Rmd's setup chunk defines.
#'
#' @param expr Character string (already string-literal-protected).
#' @return Character string with date literals replaced by integer constants.
#' @noRd
convert_stata_date_literals <- function(expr) {
  if (is.null(expr) || !nzchar(expr)) return(expr)

  # -- single-token literal forms: tm(1999m6), tq(1999q2), th(1999h2), tw(1999w6)
  period_specs <- list(
    list(fn = "tm", sep = "m", per = 12L),
    list(fn = "tq", sep = "q", per = 4L),
    list(fn = "th", sep = "h", per = 2L),
    list(fn = "tw", sep = "w", per = 52L)
  )
  for (s in period_specs) {
    pat <- sprintf("\\b%s\\(\\s*([0-9]{4})\\s*%s\\s*([0-9]+)\\s*\\)",
                   s$fn, s$sep)
    repeat {
      m <- regexec(pat, expr, perl = TRUE)
      g <- regmatches(expr, m)[[1]]
      if (length(g) == 0) break
      yr <- as.integer(g[2]); pp <- as.integer(g[3])
      val <- (yr - 1960L) * s$per + (pp - 1L)
      expr <- sub(pat, as.character(val), expr, perl = TRUE)
    }
  }

  # -- two-argument constructor forms: tm(1999, 6), tq(1999, 2), ...
  ctor_specs <- list(
    list(fn = "tm", per = 12L), list(fn = "tq", per = 4L),
    list(fn = "th", per = 2L),  list(fn = "tw", per = 52L)
  )
  for (s in ctor_specs) {
    pat <- sprintf("\\b%s\\(\\s*([0-9]{4})\\s*,\\s*([0-9]+)\\s*\\)", s$fn)
    repeat {
      m <- regexec(pat, expr, perl = TRUE)
      g <- regmatches(expr, m)[[1]]
      if (length(g) == 0) break
      yr <- as.integer(g[2]); pp <- as.integer(g[3])
      val <- (yr - 1960L) * s$per + (pp - 1L)
      expr <- sub(pat, as.character(val), expr, perl = TRUE)
    }
  }

  # -- yearly literal: ty(1999) -> 1999 (Stata yearly date == the calendar year)
  expr <- gsub("\\bty\\(\\s*([0-9]{4})\\s*\\)", "\\1", expr, perl = TRUE)

  # -- daily literal: td(01jan1999) / td(1jan1999) -> days since 1960-01-01
  td_pat <- "\\btd\\(\\s*([0-9]{1,2})([A-Za-z]{3})([0-9]{4})\\s*\\)"
  repeat {
    m <- regexec(td_pat, expr, perl = TRUE)
    g <- regmatches(expr, m)[[1]]
    if (length(g) == 0) break
    d <- as.integer(g[2]); mon <- tolower(g[3]); yr <- as.integer(g[4])
    mon_map <- c(jan=1, feb=2, mar=3, apr=4, may=5, jun=6,
                 jul=7, aug=8, sep=9, oct=10, nov=11, dec=12)
    mnum <- mon_map[[mon]]
    val <- tryCatch(
      as.integer(as.Date(sprintf("%04d-%02d-%02d", yr, mnum, d)) -
                   as.Date("1960-01-01")),
      error = function(e) NA_integer_)
    repl <- if (is.na(val)) g[1] else as.character(val)
    expr <- sub(td_pat, repl, expr, perl = TRUE)
  }

  expr
}

#' Glue juxtaposed name fragments inside parenthesized subexpressions
#'
#' Applies Stata's identifier-scanning rule (see the call site in
#' convert_stata_expr): within paren depth >= 1, adjacent name-character runs
#' separated by spaces/tabs are one token. Matches never cross a paren (parens
#' are not name characters), so segment-wise application is exact.
#' @noRd
glue_paren_name_fragments <- function(expr) {
  if (is.null(expr) || !nzchar(expr) || !grepl("(", expr, fixed = TRUE)) return(expr)
  glue_rx <- "([A-Za-z_][A-Za-z0-9_]*)[ \t]+([A-Za-z0-9_]+)"
  chars <- strsplit(expr, "", fixed = TRUE)[[1]]
  out <- character(0)
  buf <- character(0)
  depth <- 0L
  flush_seg <- function(buf, depth) {
    seg <- paste0(buf, collapse = "")
    if (depth > 0L && nzchar(seg)) {
      repeat {
        glued <- gsub(glue_rx, "\\1\\2", seg, perl = TRUE)
        if (identical(glued, seg)) break
        seg <- glued
      }
    }
    seg
  }
  for (ch in chars) {
    if (ch == "(") {
      out <- c(out, flush_seg(buf, depth), "("); buf <- character(0)
      depth <- depth + 1L
    } else if (ch == ")") {
      out <- c(out, flush_seg(buf, depth), ")"); buf <- character(0)
      depth <- max(depth - 1L, 0L)
    } else {
      buf <- c(buf, ch)
    }
  }
  out <- c(out, flush_seg(buf, depth))
  paste0(out, collapse = "")
}

#' Convert a Stata expression to an R expression
#'
#' Translates Stata operators, functions, special variables, and common
#' patterns into their R equivalents. Used internally by gen, replace,
#' if-qualifiers, egen, and other command converters.
#'
#' @param expr Character string containing a Stata expression.
#' @param glue_fragments Apply Stata's expression-lexer rule that joins
#'   whitespace-separated name fragments inside parenthesized subexpressions
#'   (default TRUE). If-qualifier conversion passes FALSE because real Stata
#'   does not glue there.
#' @return Character string containing the equivalent R expression.
#' @examples
#' convert_stata_expr("ln(income)")
#' convert_stata_expr("x == 1 & y ~= 0")
#' convert_stata_expr("missing(age)")
#' convert_stata_expr("inlist(region, 1, 2, 3)")
#' @export
convert_stata_expr <- function(expr, glue_fragments = TRUE) {
  if (is.null(expr) || nchar(trimws(expr)) == 0) return("")

  expr <- trimws(expr)

  # --- Protect string literals from transformation ---
  strings <- list()
  string_counter <- 0
  # Extract double-quoted strings and replace with placeholders
  str_pattern <- '"([^"]*)"'
  while (grepl(str_pattern, expr, perl = TRUE)) {
    m <- regexec(str_pattern, expr, perl = TRUE)
    match_str <- regmatches(expr, m)[[1]][1]
    string_counter <- string_counter + 1
    key <- paste0("__STR", string_counter, "__")
    strings[[key]] <- match_str
    expr <- sub(str_pattern, key, expr, perl = TRUE)
  }

  # --- Juxtaposed name fragments glue into ONE name inside parens (Stata) ---
  # Stata's expression scanner concatenates adjacent name-character runs into a
  # single token before lookup, but ONLY inside parenthesized subexpressions in
  # RHS/expression position: `(cd_ed_ con _1 -1)/6` IS `(cd_ed_con_1 -1)/6`
  # (rc=0; the error for `(zz_ qq _1 -1)/6` names the GLUED token "zz_qq_1 not
  # found"; digit runs glue too, `(x 2)` == x2; independent of `set varabbrev`;
  # verified real Stata 19 + 14). It does NOT glue at expression top level
  # (`gen t = ab c_def` -> invalid 'c_def' r(198)), in `if` qualifiers
  # (`... if cd_ed_ con _1 == 3` -> invalid 'con' r(198)), varlists, factor/TS
  # operands, or the LHS — so gluing here is depth-aware and the if-qualifier
  # path opts out via glue_fragments=FALSE. A blanket whitespace-strip would
  # silently COMPUTE where Stata errors (and, applied to varlists, would drop a
  # regressor from `regress y x1 x2`). Runs after string protection (never
  # inside literals), before every other pass. Evidence: 2026-08-05 rejection
  # re-audit, 2Rmarkdown docs/FINDINGS_2026-08-05_reopened_rejections_audit.md
  # §1 incl. the second auditor's context table.
  if (isTRUE(glue_fragments)) expr <- glue_paren_name_fragments(expr)

  # --- Stata saved results r(...) -> module-level captured scalars ---
  # A preceding `summarize`/`sum` leaves scalars in r() (r(mean), r(N), r(sd),
  # r(min), r(max), r(sum), r(Var), ...). Stata code then references them, e.g.
  # `gen rc_black = r(mean)` right after `sum y if x==1`. The converter has no
  # r() object, so `r(mean)` was emitted verbatim and errored ("could not find
  # function 'r'" / mutate failure), which — because it is `data <- data %>%
  # mutate(...)` — nulled the frame and cascaded into every later analysis
  # (round-3 CSI PR computation). convert_summarize() now captures these into
  # `.r_<name>` scalars; translate the references here. Runs FIRST so the tokens
  # never reach the function/operator passes below. `.r_Var` preserves Stata's
  # capitalised r(Var). Unknown r(<x>) falls through to `.r_<x>` too.
  expr <- gsub("\\br\\(\\s*([A-Za-z_][A-Za-z0-9_]*)\\s*\\)", ".r_\\1", expr, perl = TRUE)

  # --- Stata observation subscripting: var[_n], var[_n-k], var[_n+k] ---
  # MUST run before the bare `_n` -> row_number() pass below, otherwise
  # `selic[_n]-selic[_n-1]` becomes `selic[row_number()]-selic[row_number()-1]`,
  # where `selic[row_number()]` is the WHOLE column and `selic[row_number()-1]`
  # indexes from 0 (recycling garbage) -> the diff collapses to ~0. Stata's
  # `x[_n]` = the current observation (= x itself in a vectorized mutate),
  # `x[_n-k]` = k observations back = dplyr::lag(x, k), `x[_n+k]` = dplyr::lead.
  # e.g. `generate d = selic[_n]-selic[_n-1]` -> `selic - dplyr::lag(selic, 1)`.
  # \w+ captures a bareword variable name immediately preceding the `[`.
  expr <- gsub("(\\b[A-Za-z][A-Za-z0-9_]*)\\s*\\[\\s*_n\\s*-\\s*(\\d+)\\s*\\]",
               "dplyr::lag(\\1, \\2)", expr, perl = TRUE)
  expr <- gsub("(\\b[A-Za-z][A-Za-z0-9_]*)\\s*\\[\\s*_n\\s*\\+\\s*(\\d+)\\s*\\]",
               "dplyr::lead(\\1, \\2)", expr, perl = TRUE)
  expr <- gsub("(\\b[A-Za-z][A-Za-z0-9_]*)\\s*\\[\\s*_n\\s*\\]",
               "\\1", expr, perl = TRUE)

  # --- Special Stata variables ---
  expr <- gsub("\\b_n\\b", "row_number()", expr, perl = TRUE)
  expr <- gsub("\\b_N\\b", "n()", expr, perl = TRUE)
  expr <- gsub("\\b_pi\\b", "pi", expr, perl = TRUE)

  # --- Stata date *literals* -> numeric SIF constants ---
  # Must run before the operator pass (the `m`/`q`/`w`/`h` separators and the
  # date tokens would otherwise survive into invalid R and break parse()).
  expr <- convert_stata_date_literals(expr)

  # --- Stata functions -> R functions ---
  # Math functions
  expr <- gsub("\\bln\\(", "log(", expr, perl = TRUE)
  expr <- gsub("\\blog\\(", "log(", expr, perl = TRUE)  # Stata log() = natural log
  expr <- gsub("\\blog10\\(", "log10(", expr, perl = TRUE)
  expr <- gsub("\\bexp\\(", "exp(", expr, perl = TRUE)
  expr <- gsub("\\babs\\(", "abs(", expr, perl = TRUE)
  expr <- gsub("\\bsqrt\\(", "sqrt(", expr, perl = TRUE)
  expr <- gsub("\\bround\\(", "round(", expr, perl = TRUE)
  expr <- gsub("\\bceil\\(", "ceiling(", expr, perl = TRUE)
  expr <- gsub("\\bfloor\\(", "floor(", expr, perl = TRUE)
  expr <- gsub("\\bint\\(", "as.integer(", expr, perl = TRUE)
  expr <- gsub("\\bmod\\(([^,]+),\\s*([^)]+)\\)", "(\\1 %% \\2)", expr, perl = TRUE)
  expr <- gsub("\\bmax\\(", "pmax(", expr, perl = TRUE)
  expr <- gsub("\\bmin\\(", "pmin(", expr, perl = TRUE)
  expr <- gsub("\\bsign\\(", "sign(", expr, perl = TRUE)
  expr <- gsub("\\bsum\\(", "sum(", expr, perl = TRUE)

  # String functions
  expr <- gsub("\\bstrlen\\(", "nchar(", expr, perl = TRUE)
  expr <- gsub("\\bstrtrim\\(", "trimws(", expr, perl = TRUE)
  expr <- gsub("\\bstrlower\\(", "tolower(", expr, perl = TRUE)
  expr <- gsub("\\blower\\(", "tolower(", expr, perl = TRUE)
  expr <- gsub("\\bstrupper\\(", "toupper(", expr, perl = TRUE)
  expr <- gsub("\\bupper\\(", "toupper(", expr, perl = TRUE)
  expr <- gsub("\\bstrproper\\(", "tools::toTitleCase(", expr, perl = TRUE)
  expr <- gsub("\\bproper\\(", "tools::toTitleCase(", expr, perl = TRUE)
  expr <- gsub("\\bsubstr\\(", "substr(", expr, perl = TRUE)
  expr <- gsub("\\bsubinstr\\(([^,]+),\\s*([^,]+),\\s*([^,]+),\\s*([^)]+)\\)",
               "sub(\\2, \\3, \\1)", expr, perl = TRUE)
  expr <- gsub("\\bword\\(([^,]+),\\s*([^)]+)\\)",
               "stringr::word(\\1, \\2)", expr, perl = TRUE)
  expr <- gsub("\\bstring\\(", "as.character(", expr, perl = TRUE)
  expr <- gsub("\\breal\\(", "as.numeric(", expr, perl = TRUE)
  expr <- gsub("\\bstrofreal\\(", "as.character(", expr, perl = TRUE)

  # Type checking / missing
  expr <- gsub("\\bmissing\\(([^)]+)\\)", "is.na(\\1)", expr, perl = TRUE)
  # Stata missing-value COMPARISONS must become is.na(), NOT `== NA`. In Stata
  # `var == .` tests "var is missing" and `var != .` tests "not missing"; naively
  # turning `.` into NA yields `var == NA`, which is ALWAYS NA in R — so e.g.
  # `drop if rateravg==.` (-> filter(!(rateravg == NA))) silently drops EVERY row,
  # emptying the dataset and cascading "no data" into all downstream analyses
  # (round-3 "CSI data Reanalysis"). Rewrite the comparison BEFORE the generic
  # `.`→NA step. LHS = a variable, indexed var, or parenthesised expression.
  # Tolerant of single `=` (Stata legacy) or `==`; the generic `=`→`==` step
  # runs later, so match one-or-two `=` here.
  .miss_lhs <- "([A-Za-z_][A-Za-z0-9_.]*(?:\\[[^\\]]*\\])?|\\([^()]*\\))"
  expr <- gsub(paste0(.miss_lhs, "\\s*={1,2}\\s*\\.(?![0-9A-Za-z_])"), "is.na(\\1)", expr, perl = TRUE)
  expr <- gsub(paste0(.miss_lhs, "\\s*(?:!=|~=)\\s*\\.(?![0-9A-Za-z_])"), "!is.na(\\1)", expr, perl = TRUE)
  # Stata . = NA — only match standalone dot (not inside function names like is.na)
  # Match . preceded by space/operator/paren/start and followed by space/operator/paren/end
  expr <- gsub("(?<=[\\s,=(<>])\\.$|(?<=[\\s,=(<>])\\.(?=[\\s,)&|!<>+\\-*/])", "NA", expr, perl = TRUE)
  # Also handle . at the very start or as the entire expression
  if (trimws(expr) == ".") expr <- "NA"

  # Conditional
  expr <- gsub("\\bcond\\(([^,]+),\\s*([^,]+),\\s*([^)]+)\\)",
               "ifelse(\\1, \\2, \\3)", expr, perl = TRUE)

  # inlist / inrange
  # R's gsub doesn't support function replacement, use regmatches approach
  inlist_pattern <- "\\binlist\\(([^,]+),\\s*(.+?)\\)"
  while (grepl(inlist_pattern, expr, perl = TRUE)) {
    m <- regexec(inlist_pattern, expr, perl = TRUE)
    match_info <- regmatches(expr, m)[[1]]
    var_part <- trimws(match_info[2])
    vals <- trimws(strsplit(match_info[3], ",")[[1]])
    replacement <- paste0(var_part, " %in% c(", paste(vals, collapse = ", "), ")")
    expr <- sub(inlist_pattern, replacement, expr, perl = TRUE)
  }

  expr <- gsub("\\binrange\\(([^,]+),\\s*([^,]+),\\s*([^)]+)\\)",
               "(\\1 >= \\2 & \\1 <= \\3)", expr, perl = TRUE)

  # --- Operators ---
  # Must be careful with order: ~= before = replacement
  expr <- gsub("~=", "!=", expr, fixed = TRUE)
  expr <- gsub("~", "!", expr, fixed = TRUE)            # the other sign for "not"
  # Single = to == (but not inside already == or <=, >=, !=)
  expr <- gsub("(?<![<>=!])=(?!=)", "==", expr, perl = TRUE)
  # Logical operators (case-insensitive)
  expr <- gsub("\\s*&\\s*", " & ", expr)
  expr <- gsub("\\s*\\|\\s*", " | ", expr)
  expr <- gsub("(?i)\\b_and_\\b", "&", expr, perl = TRUE)  # Stata alternative
  expr <- gsub("(?i)\\b_or_\\b", "|", expr, perl = TRUE)
  expr <- gsub("(?i)\\bnot\\s*\\(", "!(", expr, perl = TRUE)
  expr <- gsub("!(?!=)", "!", expr, perl = TRUE)

  # Stata's ^ for power (same in R, no change needed)
  # Stata's + - * / same as R

  # --- Restore string literals ---
  for (key in names(strings)) {
    expr <- gsub(key, strings[[key]], expr, fixed = TRUE)
  }

  expr
}

#' Convert a Stata if-qualifier expression to an R condition
#'
#' In Stata a missing value is larger than every number, two missing values are
#' equal, and a condition is always true or false. The R condition selects the
#' same rows.
#' @param if_expr The condition after 'if' in Stata (without the 'if' keyword)
#' @param strict FALSE where R treats NA as "not selected" (`filter()`, `subset`):
#'   `y == 1` is then left as it is. TRUE where NA would do harm (inside `!`, as
#'   the test of `ifelse()`): the R condition is never NA.
#' @param each_row TRUE where the condition must have one value per row (`ifelse()`).
#' @return The R condition as text. A condition that cannot be read as R is
#'   returned as converted, without these rules.
#' @noRd
convert_if_qualifier <- function(if_expr, strict = FALSE, each_row = strict) {
  if (is.null(if_expr) || nchar(trimws(if_expr)) == 0) return(NULL)
  # glue_fragments=FALSE: Stata does NOT glue name fragments in `if`
  # qualifiers (`... if cd_ed_ con _1 == 3` -> invalid 'con', r(198); verified
  # real Stata 19, 2026-08-05). Gluing here would compute where Stata errors.
  .s2r_condition(if_expr, strict, each_row) %||% convert_stata_expr(if_expr, glue_fragments = FALSE)
}

#' The same, or NULL when the condition cannot be read
#' @noRd
.s2r_condition <- function(if_expr, strict = FALSE, each_row = FALSE) {
  .s2r_stata_logic(if_expr, if (strict) "strict" else "filter", glue_fragments = FALSE, each_row = each_row)
}

#' Convert a Stata expression that gives a value (`generate`, `replace`, `display`)
#'
#' A comparison has the value 1 or 0 in Stata, also when a variable is missing.
#' @noRd
convert_stata_value <- function(expr) {
  .s2r_stata_logic(expr, "value") %||% convert_stata_expr(expr)
}

#' Convert an expression and give its comparisons Stata's treatment of missing values
#'
#' Extended missing values (.a to .z) are not told apart.
#' @param as "filter" (NA counts as false), "strict" (never NA) or "value".
#' @return R code, or NULL when the converted text is not valid R.
#' @noRd
.s2r_stata_logic <- function(txt, as, glue_fragments = TRUE, each_row = FALSE) {
  # These functions are kept as calls until the whole expression has been read.
  not_in_text <- '"[^"]*"(*SKIP)(*F)|(?<![A-Za-z0-9_.])'
  txt2 <- gsub(paste0(not_in_text, "(?:missing|mi)\\s*\\("), "S2R_missing(", txt, perl = TRUE)
  txt2 <- gsub(paste0(not_in_text, "inrange\\s*\\("), "S2R_inrange(", txt2, perl = TRUE)
  txt2 <- gsub(paste0(not_in_text, "inlist\\s*\\("), "S2R_inlist(", txt2, perl = TRUE)
  txt2 <- gsub(paste0(not_in_text, "cond\\s*\\("), "S2R_cond(", txt2, perl = TRUE)
  code <- convert_stata_expr(txt2, glue_fragments = glue_fragments)
  ex <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
  if (length(ex) != 1L) return(NULL)
  ex <- ex[[1]]
  read <- .s2r_not_first(ex)
  out <- if (as == "value") .s2r_as_number(read) else .s2r_truth(read, strict = as == "strict")
  if (each_row) out <- .s2r_each_row(.s2r_unparen(out))
  if (identical(out, ex)) return(code)             # nothing to add: keep the text as it was
  out <- .s2r_unparen(out)
  paste(trimws(deparse(out, width.cutoff = 500L)), collapse = " ")
}

.s2r_fun <- function(e) if (is.call(e) && is.symbol(e[[1]])) as.character(e[[1]]) else ""
.s2r_unparen <- function(e) { while (.s2r_fun(e) == "(") e <- e[[2]]; e }
.s2r_paren <- function(e) if (is.call(e) && .s2r_fun(e) %in% c("&", "|", "<", "<=", ">", ">=", "==", "!=", "%in%")) call("(", e) else e
.s2r_or <- function(x, y) if (isTRUE(x) || isTRUE(y)) TRUE else if (isFALSE(x)) y else if (isFALSE(y)) x else call("|", x, y)
.s2r_and <- function(x, y) if (isFALSE(x) || isFALSE(y)) FALSE else if (isTRUE(x)) y else if (isTRUE(y)) x else call("&", x, y)
.s2r_not <- function(x) if (is.logical(x)) !x else call("!", .s2r_paren(x))
.S2R_COMPARE <- c("<", "<=", ">", ">=", "==", "!=")
.S2R_TRUE_FALSE <- c(.S2R_COMPARE, "&", "|", "!", "is.na", "%in%", "S2R_missing", "S2R_inrange", "S2R_inlist")

#' Stata applies `!` before every other operator, R after the comparisons:
#' `!d == 1` is `(!d) == 1` in Stata and `!(d == 1)` in R.
#' @noRd
.s2r_not_first <- function(e) {
  if (!is.call(e)) return(e)
  for (k in seq_along(e)[-1L]) if (!identical(e[[k]], quote(expr = ))) e[[k]] <- .s2r_not_first(e[[k]])
  x <- if (.s2r_fun(e) == "!") e[[2]]
  if (length(x) == 3L && .s2r_fun(x) %in% c(.S2R_COMPARE, "+", "-", "*", "/", "^")) {
    first <- .s2r_not_first(call("!", x[[2]]))
    x[[2]] <- if (.s2r_fun(first) == "!") call("(", first) else first
    return(x)
  }
  e
}

#' Is this value missing? TRUE, FALSE or an R condition
#' @noRd
.s2r_is_na <- function(e) {
  e <- .s2r_unparen(e)
  if (length(e) == 1L && is.atomic(e)) return(is.na(e))
  if (.s2r_fun(e) %in% c("row_number", "n", .S2R_TRUE_FALSE)) return(FALSE)
  if (is.call(e) && identical(e[[1]], quote(dplyr::coalesce))) return(FALSE)
  call("is.na", e)
}

#' A value: each comparison inside it gives TRUE or FALSE, never NA
#' @noRd
.s2r_value <- function(e) {
  f <- .s2r_fun(e)
  if (!is.call(e)) return(e)
  if (f == "S2R_cond") return(.s2r_cond(e))
  if (f %in% .S2R_TRUE_FALSE) return(.s2r_truth(e, strict = TRUE))
  if (f == "(") return(call("(", .s2r_unparen(.s2r_value(e[[2]]))))
  for (k in seq_along(e)[-1L]) if (!identical(e[[k]], quote(expr = ))) {
    e[[k]] <- .s2r_value(e[[k]])
  }
  # a missing text is the empty text, of length 0
  if (f == "nchar" && length(e) == 2L) return(as.call(list(quote(dplyr::coalesce), call("nchar", call("as.character", e[[2]])), 0L)))
  e
}

#' Stata's cond(x, a, b) and cond(x, a, b, c), where c is the value for a missing x
#' @noRd
.s2r_cond <- function(e) {
  if (!length(e) %in% 4:5) { e[[1]] <- as.symbol("cond"); return(e) }
  value <- lapply(as.list(e)[-(1:2)], .s2r_as_number)
  out <- call("ifelse", .s2r_each_row(.s2r_unparen(.s2r_truth(e[[2]], strict = TRUE))), value[[1]], value[[2]])
  if (length(value) == 2L) return(out)
  na <- .s2r_is_na(.s2r_value(e[[2]]))
  if (isFALSE(na)) out else if (isTRUE(na)) value[[3]] else call("ifelse", na, value[[3]], out)
}

#' `ifelse()` gives as many values as its condition has, so a condition that can
#' be one value for the whole data (`_N > 5`, `r(N) > 5`, `1`, `y[1] == 2`) is
#' repeated per row. `rep_len()` leaves a condition that has one per row as it is.
#' @noRd
.s2r_each_row <- function(cond) {
  if (.s2r_one_value(cond) || "[" %in% all.names(cond)) call("rep_len", cond, quote(dplyr::n())) else cond
}

#' Is this R expression (text) a literal text, or an ifelse() of two of them?
#' @noRd
.s2r_is_text <- function(code) {
  ex <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) NULL)
  is_text <- function(e) {
    e <- .s2r_unparen(e)
    is.character(e) || .s2r_fun(e) == "ifelse" && length(e) == 4L && is_text(e[[3]]) && is_text(e[[4]])
  }
  length(ex) == 1L && is_text(ex[[1]])
}

.s2r_one_value <- function(cond) {
  columns <- setdiff(grep("^\\.r_", all.vars(cond), value = TRUE, invert = TRUE), c("pi", "T", "F"))
  length(columns) == 0L && !"row_number" %in% all.names(cond)
}

#' Does this R condition (text) need a dplyr verb to be evaluated?
#' @noRd
.s2r_needs_filter <- function(r_if) {
  ex <- tryCatch(parse(text = r_if, keep.source = FALSE), error = function(e) NULL)
  length(ex) == 1L && (.s2r_one_value(ex[[1]]) || any(c("row_number", "n") %in% all.names(ex[[1]])) ||
                         any(grepl("^\\.r_", all.vars(ex[[1]]))))
}

#' A value where a comparison must become the number 1 or 0
#' @noRd
.s2r_as_number <- function(e) {
  if (.s2r_fun(.s2r_unparen(e)) %in% .S2R_TRUE_FALSE) return(call("as.numeric", .s2r_unparen(.s2r_truth(.s2r_unparen(e), strict = TRUE))))
  .s2r_value(e)
}

#' A condition, as Stata decides it
#' @noRd
.s2r_truth <- function(e, strict) {
  f <- .s2r_fun(e)
  if (f == "(") return(call("(", .s2r_unparen(.s2r_truth(e[[2]], strict))))
  if (f %in% c("&", "|")) {
    a <- .s2r_truth(e[[2]], strict); b <- .s2r_truth(e[[3]], strict)
    if (!identical(a, e[[2]])) a <- .s2r_paren(a)
    if (!identical(b, e[[3]])) b <- .s2r_paren(b)
    return(call(f, a, b))
  }
  if (f == "!") {
    a <- .s2r_truth(e[[2]], strict = TRUE)
    return(call("!", if (identical(a, e[[2]])) a else .s2r_paren(a)))
  }
  if (f == "is.na") return(e)
  if (f == "S2R_missing") {       # an empty text is missing too
    each <- lapply(as.list(e)[-1L], function(x) {
      x <- .s2r_value(x)
      if (is.symbol(x)) call("|", call("is.na", x), call("%in%", x, "")) else .s2r_is_na(x)
    })
    return(Reduce(.s2r_or, each))
  }
  if (f == "S2R_inrange" && length(e) == 4L) {   # a missing bound is no bound
    x <- .s2r_value(e[[2]]); lo <- .s2r_value(e[[3]]); hi <- .s2r_value(e[[4]])
    side <- function(op, bound) {
      na <- .s2r_is_na(bound)
      if (isTRUE(na)) TRUE else if (isFALSE(na)) call(op, x, bound) else call("(", .s2r_or(call(op, x, bound), na))
    }
    both <- .s2r_and(side(">=", lo), side("<=", hi))
    simple <- isFALSE(.s2r_is_na(lo)) && isFALSE(.s2r_is_na(hi))
    return(if (strict || !simple) .s2r_and(both, .s2r_not(.s2r_is_na(x))) else both)
  }
  if (f == "S2R_inlist") {        # true where the value equals one of the others, in the same row
    if (length(e) < 3L) { e[[1]] <- as.symbol("inlist"); return(e) }
    others <- as.list(e)[-(1:2)]
    if (length(all.vars(as.call(c(quote(c), others)))) || !length(all.vars(e[[2]]))) {
      return(call("(", Reduce(.s2r_or, lapply(others, function(v) .s2r_truth(call("==", e[[2]], v), strict)))))
    }
    return(.s2r_truth(call("%in%", .s2r_value(e[[2]]), as.call(c(quote(c), others))), strict))
  }
  if (f == "%in%") {
    if (.s2r_fun(e[[3]]) == "c" && any(vapply(as.list(e[[3]])[-1L], identical, NA, ""))) return(.s2r_or(e, .s2r_is_na(e[[2]])))
    return(e)
  }
  if (!f %in% .S2R_COMPARE) {     # a number is true unless it is 0; missing is true
    if (is.logical(e) && !is.na(e)) return(e)
    x <- .s2r_value(e); na <- .s2r_is_na(x)
    return(if (isTRUE(na)) TRUE else call("(", .s2r_or(call("!=", x, 0), na)))
  }
  a <- .s2r_value(e[[2]]); b <- .s2r_value(e[[3]])
  if (is.character(a) || is.character(b)) {      # in text, missing is the empty text
    other <- if (is.character(b)) a else b
    na <- .s2r_is_na(other)
    if (is.character(other)) return(call(f, a, b))
    at_na <- eval(call(f, if (is.character(a)) a else "", if (is.character(b)) b else ""))
    return(if (at_na) .s2r_or(call(f, a, b), na) else if (strict) .s2r_and(call(f, a, b), .s2r_not(na)) else call(f, a, b))
  }
  a_na <- .s2r_is_na(a); b_na <- .s2r_is_na(b)
  # When only one side can be missing and that makes the comparison true, the
  # `| is.na()` below already settles it; otherwise NA must become FALSE.
  settled <- isFALSE(b_na) && f %in% c(">", ">=", "!=") || isFALSE(a_na) && f %in% c("<", "<=", "!=")
  known <- if (isTRUE(a_na) || isTRUE(b_na)) FALSE else if (!strict || settled) call(f, a, b) else
    Reduce(.s2r_and, list(call(f, a, b), .s2r_not(a_na), .s2r_not(b_na)))
  .s2r_or(known, switch(f,
    "==" = .s2r_and(a_na, b_na),
    "!=" = .s2r_or(.s2r_and(a_na, .s2r_not(b_na)), .s2r_and(.s2r_not(a_na), b_na)),
    ">"  = .s2r_and(a_na, .s2r_not(b_na)),
    "<"  = .s2r_and(.s2r_not(a_na), b_na),
    ">=" = a_na,
    "<=" = b_na))
}

#' Convert Stata in-qualifier to R row subsetting
#'
#' @param in_expr The range after 'in' (e.g., "1/100", "50/l")
#' @return R expression string for row subsetting
#' @noRd
convert_in_qualifier <- function(in_expr) {
  if (is.null(in_expr) || nchar(trimws(in_expr)) == 0) return(NULL)

  in_expr <- trimws(in_expr)

  # Stata: in 1/100, in 50/l (l = last), in f/100 (f = first)
  parts <- strsplit(in_expr, "/")[[1]]
  if (length(parts) != 2) return(NULL)

  # f or F = 1, l or L = nrow(data); -1 is the last row, -2 the one before it
  row <- function(x) {
    x <- trimws(x)
    if (tolower(x) == "f") return("1")
    if (tolower(x) == "l") return("nrow(data)")
    if (grepl("^-[0-9]+$", x)) return(paste0("(nrow(data) - ", as.integer(substring(x, 2L)) - 1L, ")"))
    x
  }
  paste0(row(parts[1]), ":", row(parts[2]))
}

#' Convert a Stata varlist string to a character vector of variable names
#'
#' @param varlist_str Space-separated variable list (may include wildcards)
#' @return Character vector of variable names
#' @noRd
parse_varlist <- function(varlist_str) {
  if (is.null(varlist_str) || nchar(trimws(varlist_str)) == 0) return(character())
  vars <- strsplit(trimws(varlist_str), "\\s+")[[1]]
  vars <- vars[nchar(vars) > 0]
  # Expand Stata numbered varlist RANGES: `pos_2-pos_5` -> pos_2 pos_3 pos_4 pos_5
  # (also `x1-x4`). Stata variable names can't contain `-`, so a hyphen joining
  # two `<stem><digits>` tokens with the SAME stem is always a range operator.
  # Needed for e.g. `logit y ... pos_2-pos_5 c_2-c_4` (round-3 CSI §3.3); without
  # expansion the token survives into the formula as subtraction (`pos_2 - pos_5`).
  vars <- unlist(lapply(vars, expand_varlist_range), use.names = FALSE)
  vars
}

#' Expand a single Stata numbered-varlist-range token (e.g. "pos_2-pos_5").
#' Returns the token unchanged when it is not a same-stem numeric range.
#' @noRd
expand_varlist_range <- function(tok) {
  m <- regexec("^([A-Za-z_][A-Za-z0-9_]*?)([0-9]+)-([A-Za-z_][A-Za-z0-9_]*?)([0-9]+)$", tok, perl = TRUE)
  g <- regmatches(tok, m)[[1]]
  if (length(g) != 5) return(tok)
  stem1 <- g[2]; lo <- as.integer(g[3]); stem2 <- g[4]; hi <- as.integer(g[5])
  # Only a range when both stems match and lo <= hi.
  if (!identical(stem1, stem2) || is.na(lo) || is.na(hi) || lo > hi) return(tok)
  paste0(stem1, lo:hi)
}

#' Build a formula string from dependent and independent variables
#'
#' @param depvar Dependent variable name
#' @param indvars Character vector of independent variable names
#' @return Formula string like "y ~ x1 + x2 + x3"
#' @noRd
build_formula_str <- function(depvar, indvars) {
  if (length(indvars) == 0) return(paste0(depvar, " ~ 1"))
  # Convert Stata factor variable notation to R formula syntax
  r_vars <- sapply(indvars, convert_factor_var)
  paste0(depvar, " ~ ", paste(r_vars, collapse = " + "))
}

#' Convert Stata factor variable notation to R formula syntax
#'
#' Stata:  i.var      → R: factor(var)
#' Stata:  c.var      → R: var (continuous, no change)
#' Stata:  i.var##i.var2  → R: factor(var)*factor(var2)
#' Stata:  i.var#i.var2   → R: factor(var):factor(var2)
#' Stata:  c.var##c.var2  → R: var*var2
#' Stata:  i.var##c.var   → R: factor(var)*var
#'
#' @param var Variable string (possibly with factor notation)
#' @return R formula term
#' @noRd
convert_factor_var <- function(var) {
  var <- trimws(var)

  # Handle ## (full interaction: main effects + interaction)
  if (grepl("##", var, fixed = TRUE)) {
    parts <- strsplit(var, "##", fixed = TRUE)[[1]]
    r_parts <- sapply(parts, convert_single_factor_term)
    return(paste(r_parts, collapse = "*"))
  }

  # Handle # (interaction only, no main effects)
  if (grepl("#", var, fixed = TRUE)) {
    parts <- strsplit(var, "#", fixed = TRUE)[[1]]
    r_parts <- sapply(parts, convert_single_factor_term)
    return(paste(r_parts, collapse = ":"))
  }

  # Single term
  convert_single_factor_term(var)
}

#' Convert a single Stata factor term (i.var or c.var) to R
#' @noRd
convert_single_factor_term <- function(term) {
  term <- trimws(term)

  # i.varname → factor(varname)
  if (grepl("^i\\.", term)) {
    varname <- sub("^i\\.", "", term)
    return(paste0("factor(", varname, ")"))
  }

  # c.varname → varname (continuous, no change)
  if (grepl("^c\\.", term)) {
    return(sub("^c\\.", "", term))
  }

  # ibn.varname → factor(varname) with no base
  if (grepl("^ibn\\.", term)) {
    varname <- sub("^ibn\\.", "", term)
    return(paste0("factor(", varname, ")"))
  }

  # No prefix — return as-is
  term
}
