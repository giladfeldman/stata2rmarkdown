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

#' Convert a Stata expression to an R expression
#'
#' Translates Stata operators, functions, special variables, and common
#' patterns into their R equivalents. Used internally by gen, replace,
#' if-qualifiers, egen, and other command converters.
#'
#' @param expr Character string containing a Stata expression.
#' @return Character string containing the equivalent R expression.
#' @examples
#' convert_stata_expr("ln(income)")
#' convert_stata_expr("x == 1 & y ~= 0")
#' convert_stata_expr("missing(age)")
#' convert_stata_expr("inlist(region, 1, 2, 3)")
#' @export
convert_stata_expr <- function(expr) {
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
  expr <- gsub("(?<=[\\s,=(])\\.$|(?<=[\\s,=(])\\.(?=[\\s,)&|!<>+\\-*/])", "NA", expr, perl = TRUE)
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

#' Convert a Stata if-qualifier expression to an R filter expression
#'
#' @param if_expr The condition after 'if' in Stata (without the 'if' keyword)
#' @return R expression string suitable for dplyr::filter() or subsetting
#' @noRd
convert_if_qualifier <- function(if_expr) {
  if (is.null(if_expr) || nchar(trimws(if_expr)) == 0) return(NULL)
  convert_stata_expr(if_expr)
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

  start <- trimws(parts[1])
  end <- trimws(parts[2])

  # f or F = 1, l or L = nrow(data)
  if (tolower(start) == "f") start <- "1"
  if (tolower(end) == "l") end <- "nrow(data)"

  paste0(start, ":", end)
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
