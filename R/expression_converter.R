# expression_converter.R
# Convert Stata expressions to R expressions

#' Convert a Stata expression to an R expression
#'
#' Translates Stata operators, functions, special variables, and common
#' patterns into their R equivalents. Used internally by gen, replace,
#' if-qualifiers, egen, and other command converters.
#'
#' @param expr Character string containing a Stata expression.
#' @return Character string containing the equivalent R expression.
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

  # --- Special Stata variables ---
  expr <- gsub("\\b_n\\b", "row_number()", expr, perl = TRUE)
  expr <- gsub("\\b_N\\b", "n()", expr, perl = TRUE)
  expr <- gsub("\\b_pi\\b", "pi", expr, perl = TRUE)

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
  vars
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
