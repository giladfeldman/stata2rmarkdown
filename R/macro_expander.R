# macro_expander.R
# Expand Stata macros (local, global, foreach, forvalues) before parsing
#
# Handles:
#   - local name "value"   / local name = expression
#   - global name "value"  / global name = expression
#   - foreach var in list { ... }
#   - foreach var of varlist vars { ... }
#   - forvalues i = 1/10 { ... }
#   - forvalues i = 1(1)10 { ... }
#
# Dynamic macros (value depends on data) get a TODO comment.

#' Expand Stata macros in source lines
#'
#' Processes local/global macro definitions and expands foreach/forvalues
#' loops by substituting macro references with their resolved values.
#'
#' @param lines Character vector of cleaned source lines (comments removed,
#'   continuations joined).
#' @return Character vector with macros expanded.
#' @examples
#' lines <- c(
#'   'local controls "age gender income"',
#'   "regress y `controls'"
#' )
#' expand_macros(lines)
#' @export
expand_macros <- function(lines) {
  env <- list(locals = list(), globals = list())
  result <- character()
  i <- 1

  while (i <= length(lines)) {
    line <- lines[i]
    trimmed <- trimws(line)

    # Skip empty lines
    if (nchar(trimmed) == 0) {
      result <- c(result, line)
      i <- i + 1
      next
    }

    # --- local definition ---
    local_def <- parse_local_def(trimmed)
    if (!is.null(local_def)) {
      env$locals[[local_def$name]] <- local_def$value
      # Don't emit the local definition line -- it's consumed
      i <- i + 1
      next
    }

    # --- global definition ---
    global_def <- parse_global_def(trimmed)
    if (!is.null(global_def)) {
      # Expand any macros already in the value so NESTED globals resolve, e.g.
      #   global workingdirectory "/Users/foo/."
      #   global data "$workingdirectory/data"
      #   use "$data/x.dta"
      # Without this, `$data` stored the literal "$workingdirectory/data", so
      # `use "$data/x.dta"` produced a ref still containing `$workingdirectory`
      # -> the data file never resolved (basename lookup saw a `$`-corrupted
      # name) -> knit_exit, zero output. Found via numeric audit of
      # round-3-stata Incentives_DescriptiveAnalysis / replication_do_file.
      env$globals[[global_def$name]] <- substitute_macros(global_def$value, env)
      i <- i + 1
      next
    }

    # --- foreach block ---
    foreach_match <- parse_foreach_header(trimmed)
    if (!is.null(foreach_match)) {
      block_result <- collect_brace_block(lines, i)
      if (!is.null(block_result)) {
        expanded <- expand_foreach(foreach_match, block_result$body, env)
        result <- c(result, expanded)
        i <- block_result$next_i
        next
      }
    }

    # --- forvalues block ---
    forval_match <- parse_forvalues_header(trimmed)
    if (!is.null(forval_match)) {
      block_result <- collect_brace_block(lines, i)
      if (!is.null(block_result)) {
        expanded <- expand_forvalues(forval_match, block_result$body, env)
        result <- c(result, expanded)
        i <- block_result$next_i
        next
      }
    }

    # --- Substitute known macros in current line ---
    line <- substitute_macros(line, env)
    result <- c(result, line)
    i <- i + 1
  }

  result
}

# ==============================================================================
# MACRO DEFINITION PARSING
# ==============================================================================

#' Parse a local macro definition
#'
#' Patterns:
#'   local name "string value"
#'   local name string value (unquoted)
#'   local name = expression
#'   local name : extended macro function
#'   local ++name / local --name / local name++ / local name--
#'
#' @return list(name, value) or NULL
#' @noRd
parse_local_def <- function(line) {
  # local name "value"
  m <- regexec('^local\\s+(\\w+)\\s+"([^"]*)"', line, ignore.case = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    return(list(name = parts[2], value = parts[3]))
  }

  # local name = expression (dynamic -- can't resolve without data)
  m <- regexec('^local\\s+(\\w+)\\s*=\\s*(.+)', line, ignore.case = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    value <- trimws(parts[3])
    # If the value is a simple literal (number or quoted string), use it
    if (grepl('^[0-9.]+$', value) || grepl('^"[^"]*"$', value)) {
      return(list(name = parts[2], value = gsub('"', '', value)))
    }
    # Dynamic value -- store as-is but flag it
    return(list(name = parts[2], value = paste0("__DYNAMIC__:", value)))
  }

  # local name value (unquoted, space-separated list)
  m <- regexec('^local\\s+(\\w+)\\s+(.+)', line, ignore.case = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    value <- trimws(parts[3])
    # Don't match if it looks like a command (local install 1 is a definition)
    return(list(name = parts[2], value = value))
  }

  # Bare local (no value) -- empty macro
  m <- regexec('^local\\s+(\\w+)\\s*$', line, ignore.case = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    return(list(name = parts[2], value = ""))
  }

  NULL
}

#' Parse a global macro definition
#' @noRd
parse_global_def <- function(line) {
  # global name "value"
  m <- regexec('^global\\s+(\\w+)\\s+"([^"]*)"', line, ignore.case = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    return(list(name = parts[2], value = parts[3]))
  }

  # global name value (unquoted)
  m <- regexec('^global\\s+(\\w+)\\s+(.+)', line, ignore.case = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    return(list(name = parts[2], value = trimws(parts[3])))
  }

  NULL
}

# ==============================================================================
# LOOP PARSING
# ==============================================================================

#' Parse a foreach header line
#'
#' @return list(macro_name, values) or NULL
#' @noRd
parse_foreach_header <- function(line) {
  # foreach var in list {
  m <- regexec('^foreach\\s+(\\w+)\\s+in\\s+(.+?)\\s*\\{?\\s*$', line, ignore.case = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    values <- trimws(strsplit(trimws(parts[3]), "\\s+")[[1]])
    return(list(macro_name = parts[2], values = values))
  }

  # foreach var of local macroname {
  m <- regexec('^foreach\\s+(\\w+)\\s+of\\s+local\\s+(\\w+)\\s*\\{?\\s*$', line, ignore.case = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    return(list(macro_name = parts[2], from_local = parts[3], values = NULL))
  }

  # foreach var of varlist vars {
  m <- regexec('^foreach\\s+(\\w+)\\s+of\\s+(varlist|newlist|numlist)\\s+(.+?)\\s*\\{?\\s*$', line, ignore.case = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    varlist_spec <- trimws(parts[4])
    # Wildcard varlists (`*`, `var*`, `?`) can't be resolved without runtime
    # data context — `foreach var of varlist *` substitutes `*` literally for
    # every `\`var'` reference in the body, producing invalid R like
    # `mutate(* = as.numeric(*))`. Return values=NULL so expand_foreach
    # emits a TODO comment instead.
    if (grepl("[*?]", varlist_spec)) {
      return(list(macro_name = parts[2], values = NULL))
    }
    values <- trimws(strsplit(varlist_spec, "\\s+")[[1]])
    return(list(macro_name = parts[2], values = values))
  }

  NULL
}

#' Parse a forvalues header line
#'
#' @return list(macro_name, values) or NULL
#' @noRd
parse_forvalues_header <- function(line) {
  # forvalues var = start/end {
  m <- regexec('^forval(?:ue)?(?:s)?\\s+(\\w+)\\s*=\\s*(-?[0-9]+)\\s*/\\s*(-?[0-9]+)\\s*\\{?\\s*$',
               line, ignore.case = TRUE, perl = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    start <- as.integer(parts[3])
    end <- as.integer(parts[4])
    values <- as.character(seq(start, end))
    return(list(macro_name = parts[2], values = values))
  }

  # forvalues var = start(step)end {
  m <- regexec('^forval(?:ue)?(?:s)?\\s+(\\w+)\\s*=\\s*(-?[0-9]+)\\s*\\(\\s*(-?[0-9]+)\\s*\\)\\s*(-?[0-9]+)\\s*\\{?\\s*$',
               line, ignore.case = TRUE, perl = TRUE)
  if (m[[1]][1] > 0) {
    parts <- regmatches(line, m)[[1]]
    start <- as.integer(parts[3])
    step <- as.integer(parts[4])
    end <- as.integer(parts[5])
    values <- as.character(seq(start, end, by = step))
    return(list(macro_name = parts[2], values = values))
  }

  NULL
}

# ==============================================================================
# BRACE BLOCK COLLECTION
# ==============================================================================

#' Collect lines inside a { ... } brace block starting at line i
#'
#' The opening { may be on the header line or the next line.
#' Returns the body lines (inside braces) and the next line index after }.
#'
#' @param lines All source lines
#' @param start_i Index of the header line
#' @return list(body = character vector, next_i = integer) or NULL
#' @noRd
collect_brace_block <- function(lines, start_i) {
  # Check if opening brace is on the header line
  header <- lines[start_i]
  has_open <- grepl("\\{", header)

  depth <- 0
  body <- character()
  i <- start_i

  # Count braces on header line
  if (has_open) {
    depth <- depth + nchar(gsub("[^{]", "", header)) - nchar(gsub("[^}]", "", header))
    i <- i + 1
  } else {
    # Look for { on the next line
    i <- i + 1
    if (i > length(lines)) return(NULL)
    next_line <- trimws(lines[i])
    if (next_line == "{") {
      depth <- 1
      i <- i + 1
    } else {
      return(NULL)
    }
  }

  # Collect body until depth returns to 0
  while (i <= length(lines) && depth > 0) {
    line <- lines[i]
    trimmed <- trimws(line)

    opens <- nchar(gsub("[^{]", "", trimmed))
    closes <- nchar(gsub("[^}]", "", trimmed))
    depth <- depth + opens - closes

    if (depth > 0) {
      body <- c(body, line)
    } else if (depth == 0) {
      # This line has the closing } -- include content before it if any
      before_close <- sub("\\}.*$", "", trimmed)
      if (nchar(trimws(before_close)) > 0) {
        body <- c(body, before_close)
      }
    }

    i <- i + 1
  }

  list(body = body, next_i = i)
}

# ==============================================================================
# LOOP EXPANSION
# ==============================================================================

#' Expand a foreach loop body for each value
#'
#' @param foreach_info Parsed foreach header (macro_name, values)
#' @param body Character vector of loop body lines
#' @param env Current macro environment
#' @return Character vector of expanded lines
#' @noRd
expand_foreach <- function(foreach_info, body, env) {
  macro_name <- foreach_info$macro_name
  values <- foreach_info$values

  # If values come from a local macro, look it up
  if (is.null(values) && !is.null(foreach_info$from_local)) {
    local_val <- env$locals[[foreach_info$from_local]]
    if (!is.null(local_val) && !grepl("^__DYNAMIC__:", local_val)) {
      values <- trimws(strsplit(local_val, "\\s+")[[1]])
    }
  }

  if (is.null(values) || length(values) == 0) {
    # Can't resolve -- emit as TODO comment that says what later commands cannot use
    effect <- .s2r_effect(c("{", body, "}"))
    return(paste0("// TODO [STATA MACRO]: foreach ", macro_name,
                  " -- cannot resolve loop values at parse time",
                  if (effect[["r"]]) "; the loop saves results in r()", if (effect[["e"]]) "; the loop fits a model"))
  }

  # Expand: for each value, substitute `macro_name' with the value
  expanded <- character()
  for (val in values) {
    for (bline in body) {
      # Substitute `macro_name' (backtick-quote Stata macro syntax)
      expanded_line <- gsub(paste0("`", macro_name, "'"), val, bline, fixed = TRUE)
      # Also substitute ${macro_name} and $macro_name patterns
      expanded_line <- gsub(paste0("\\$\\{", macro_name, "\\}"), val, expanded_line)
      expanded_line <- gsub(paste0("\\$", macro_name, "\\b"), val, expanded_line, perl = TRUE)
      expanded <- c(expanded, expanded_line)
    }
  }

  # Also substitute other known macros
  expanded <- sapply(expanded, function(l) substitute_macros(l, env), USE.NAMES = FALSE)

  expanded
}

#' Expand a forvalues loop body for each numeric value
#'
#' @param forval_info Parsed forvalues header (macro_name, values)
#' @param body Character vector of loop body lines
#' @param env Current macro environment
#' @return Character vector of expanded lines
#' @noRd
expand_forvalues <- function(forval_info, body, env) {
  # Reuse foreach expansion -- same substitution logic
  expand_foreach(forval_info, body, env)
}

# ==============================================================================
# MACRO SUBSTITUTION
# ==============================================================================

#' Substitute known macros in a line
#'
#' Replaces:
#'   `localname'  -> value
#'   $globalname  -> value
#'   ${globalname} -> value
#'
#' @param line Source line
#' @param env Macro environment (list with $locals and $globals)
#' @return Line with substitutions applied
#' @noRd
substitute_macros <- function(line, env) {
  # Substitute locals: `name'
  for (name in names(env$locals)) {
    val <- env$locals[[name]]
    if (grepl("^__DYNAMIC__:", val)) {
      # Dynamic macro -- leave a trace but don't substitute
      # (the parser will handle it as-is)
      next
    }
    pattern <- paste0("`", name, "'")
    line <- gsub(pattern, val, line, fixed = TRUE)
  }

  # Substitute globals: ${name} and $name
  for (name in names(env$globals)) {
    val <- env$globals[[name]]
    # ${name} form
    line <- gsub(paste0("\\$\\{", name, "\\}"), val, line)
    # $name form (word boundary)
    line <- gsub(paste0("\\$", name, "(?=[^a-zA-Z0-9_]|$)"), val, line, perl = TRUE)
  }

  line
}
