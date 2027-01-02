# parse_do.R
# Parse Stata .do files into structured command lists

# ==============================================================================
# MAIN ENTRY POINT
# ==============================================================================

#' Parse a Stata .do file into structured command objects
#'
#' Reads a .do file, removes comments, joins continuation lines, expands macros,
#' splits into individual commands, and parses each one.
#'
#' @param do_path Path to the .do file.
#' @return A list of parsed command objects, each containing \code{command_type},
#'   \code{body}, \code{variables}, \code{options}, \code{if_qualifier},
#'   \code{in_qualifier}, \code{using}, and \code{prefix}.
#' @examples
#' \dontrun{
#' # Parse a Stata .do file
#' parsed <- parse_do("analysis.do")
#' length(parsed)
#' parsed[[1]]$command_type
#' parsed[[1]]$raw
#' }
#' @export
parse_do <- function(do_path) {
  raw <- readLines(do_path, warn = FALSE, encoding = "UTF-8")

  # Step 1: Remove comments
  cleaned <- remove_stata_comments(raw)

  # Step 2: Join continuation lines (///)
  cleaned <- join_continuations(cleaned)

  # Step 3: Expand macros (local, global, foreach, forvalues)
  cleaned <- expand_macros(cleaned)

  # Step 4: Handle #delimit and split into commands
  commands <- split_stata_commands(cleaned)

  # Step 4: Parse each command
  parsed <- lapply(commands, function(cmd_text) {
    tryCatch(
      parse_single_stata_command(cmd_text),
      error = function(e) {
        list(
          raw = cmd_text,
          command_type = "UNKNOWN",
          body = cmd_text,
          variables = list(),
          options = list(),
          if_qualifier = NULL,
          in_qualifier = NULL,
          using = NULL,
          prefix = NULL,
          parse_error = e$message
        )
      }
    )
  })

  # Filter out empty/NULL commands
  # vapply, not sapply: on a file with no command sapply() returns list() and
  # the subscript failed ("invalid subscript type 'list'").
  parsed <- parsed[!vapply(parsed, is.null, logical(1))]
  parsed <- parsed[vapply(parsed, function(x) nchar(trimws(x$raw)) > 0, logical(1))]

  parsed
}

# ==============================================================================
# COMMENT REMOVAL
# ==============================================================================

#' Remove Stata comments from source lines
#'
#' Stata has three comment styles:
#' - // end-of-line comments
#' - /* ... */ block comments (can span lines)
#' - * line comments (only when * starts the line, not after other code)
#'
#' @param lines Character vector of source lines
#' @return Character vector with comments removed
#' @noRd
remove_stata_comments <- function(lines) {
  result <- character()
  in_block_comment <- FALSE

  for (line in lines) {
    if (in_block_comment) {
      # Look for closing */
      close_pos <- regexpr("\\*/", line)
      if (close_pos > 0) {
        # Remove everything up to and including */
        line <- substr(line, close_pos + 2, nchar(line))
        in_block_comment <- FALSE
      } else {
        # Entire line is inside block comment
        result <- c(result, "")
        next
      }
    }

    # Remove block comments /* ... */ within a single line (possibly multiple)
    repeat {
      open_pos <- regexpr("/\\*", line)
      if (open_pos < 0) break
      # A `//` comment that starts before this `/*` hides it: `//*****` is a
      # comment line, not the start of a block comment. (Before 0.3.0 it opened
      # one, and every command up to the next `*/` was lost without a word.)
      # The same holds after `///`, whose own marker is kept: it joins the
      # next line to this one.
      eol <- find_eol_comment(line)
      if (eol$start > 0 && open_pos > eol$start) {
        line <- substr(line, 1, if (eol$continues) eol$start + 2 else eol$start - 1)
        break
      }

      close_pos <- regexpr("\\*/", substr(line, open_pos + 2, nchar(line)))
      if (close_pos > 0) {
        # Block comment fully within this line.
        # close_pos is the substring index of '*' in '*/'; absolute index of
        # the character AFTER '*/' is open_pos + 2 + close_pos + 1.
        close_abs <- open_pos + 2 + close_pos + 1
        line <- paste0(
          substr(line, 1, open_pos - 1),
          substr(line, close_abs, nchar(line))
        )
      } else {
        # Block comment starts here but doesn't close on this line
        line <- substr(line, 1, open_pos - 1)
        in_block_comment <- TRUE
        break
      }
    }

    # Remove // end-of-line comments (but not inside strings and not ///)
    # Must not remove /// (continuation marker, handled separately)
    line <- remove_eol_comment(line)

    # Check if this is a * line comment (must be first non-whitespace char)
    trimmed <- trimws(line)
    if (nchar(trimmed) > 0 && substr(trimmed, 1, 1) == "*") {
      result <- c(result, "")
      next
    }

    result <- c(result, line)
  }

  result
}

#' Find the first `//` or `///` of a line that is not inside a string
#'
#' @param line A single line of Stata code
#' @return list(start = position of the first slash or 0, continues = is it `///`)
#' @noRd
find_eol_comment <- function(line) {
  chars <- strsplit(line, "")[[1]]
  n <- length(chars)
  in_dquote <- FALSE
  for (i in seq_len(n)) {
    if (chars[i] == '"') in_dquote <- !in_dquote
    if (!in_dquote && chars[i] == "/" && i < n && chars[i + 1] == "/") {
      return(list(start = i, continues = i + 2 <= n && chars[i + 2] == "/"))
    }
  }
  list(start = 0L, continues = FALSE)
}

#' Remove // end-of-line comment, respecting strings and ///
#'
#' @param line A single line of Stata code
#' @return Line with // comment removed
#' @noRd
remove_eol_comment <- function(line) {
  # Find // that's not inside a string and not ///
  in_dquote <- FALSE
  in_compound <- FALSE  # `" "' compound quotes
  i <- 1
  chars <- strsplit(line, "")[[1]]
  n <- length(chars)

  while (i <= n) {
    ch <- chars[i]

    # Track string state (simplified: just double quotes)
    if (ch == '"' && !in_compound) {
      in_dquote <- !in_dquote
    }

    # Check for // (but not ///)
    if (!in_dquote && ch == "/" && i < n && chars[i + 1] == "/") {
      # Check it's not /// (continuation)
      if (i + 2 <= n && chars[i + 2] == "/") {
        # This is ///, not a comment — skip it
        i <- i + 3
        next
      }
      # This is a // comment — remove from here to end
      return(substr(line, 1, i - 1))
    }

    i <- i + 1
  }

  line
}

#' Find the position of the first whitespace-bounded `word` in `line` that
#' lies outside double-quoted strings.
#'
#' Used by Stata-syntax parsers that need to split on a keyword (if / in /
#' using / etc.) without being fooled by the same letters appearing inside a
#' string literal, e.g. `if q1079 == "Associate degree in college (2-year)"`.
#'
#' @param line A single line of Stata-syntax (after end-of-line comment removal)
#' @param word The keyword to search for (literal string, no regex metacharacters)
#' @return Integer 1-based position of the match's first character, or 0 if none.
#' @noRd
find_unquoted_word <- function(line, word) {
  if (is.null(line) || length(line) != 1 || is.na(line)) return(0L)
  wn <- nchar(word)
  n <- nchar(line)
  if (n < wn) return(0L)

  chars <- strsplit(line, "")[[1]]
  in_dquote <- FALSE
  i <- 1
  while (i <= n - wn + 1) {
    ch <- chars[i]
    if (ch == '"') {
      in_dquote <- !in_dquote
      i <- i + 1
      next
    }
    if (in_dquote) {
      i <- i + 1
      next
    }
    left_ok <- (i == 1) || grepl("\\s", chars[i - 1])
    if (!left_ok) {
      i <- i + 1
      next
    }
    if (substr(line, i, i + wn - 1) != word) {
      i <- i + 1
      next
    }
    right_pos <- i + wn
    right_ok <- (right_pos > n) || grepl("\\s", chars[right_pos])
    if (right_ok) return(i)
    i <- i + 1
  }
  0L
}

# ==============================================================================
# LINE CONTINUATION
# ==============================================================================

#' Join lines that use /// continuation
#'
#' In Stata, /// at end of line means "continue on next line"
#'
#' @param lines Character vector of source lines
#' @return Character vector with continuations joined
#' @noRd
join_continuations <- function(lines) {
  result <- character()
  buffer <- ""

  for (line in lines) {
    trimmed <- trimws(line)

    if (grepl("///\\s*$", trimmed)) {
      # Remove /// and accumulate
      cleaned <- sub("///\\s*$", "", trimmed)
      buffer <- paste0(buffer, cleaned, " ")
    } else {
      if (nchar(buffer) > 0) {
        buffer <- paste0(buffer, trimmed)
        result <- c(result, buffer)
        buffer <- ""
      } else {
        result <- c(result, line)
      }
    }
  }

  # Flush any remaining buffer
  if (nchar(buffer) > 0) {
    result <- c(result, buffer)
  }

  result
}

# ==============================================================================
# COMMAND SPLITTING
# ==============================================================================

#' Split source lines into individual commands
#'
#' Handles #delimit ; mode and brace-delimited blocks.
#'
#' @param lines Character vector of cleaned source lines
#' @return Character vector of individual command strings
#' @noRd
split_stata_commands <- function(lines) {
  commands <- character()
  delimit_mode <- "cr"  # "cr" (default, newline) or "semicolon"
  brace_depth <- 0
  block_buffer <- ""
  in_program <- FALSE  # Track program define...end blocks
  in_mata <- FALSE     # Track mata...end blocks

  for (line in lines) {
    trimmed <- trimws(line)
    if (nchar(trimmed) == 0) next

    # Skip bare slash lines (remnants from block comment removal or visual separators)
    if (grepl("^/+$", trimmed)) next

    # Check for #delimit command
    if (grepl("^#delimit\\b", trimmed, ignore.case = TRUE)) {
      rest <- trimws(sub("^#delimit\\s*", "", trimmed, ignore.case = TRUE))
      if (grepl("^;", rest)) {
        delimit_mode <- "semicolon"
      } else if (grepl("^cr", rest, ignore.case = TRUE)) {
        delimit_mode <- "cr"
      }
      next
    }

    # --- Handle program define...end blocks ---
    if (grepl("^program\\s+(define\\s+)?\\w+", trimmed, ignore.case = TRUE) && !grepl("^program\\s+drop", trimmed, ignore.case = TRUE)) {
      in_program <- TRUE
      block_buffer <- trimmed
      next
    }
    if (in_program) {
      if (grepl("^end\\s*$", trimmed, ignore.case = TRUE)) {
        block_buffer <- paste0(block_buffer, "\n", trimmed)
        commands <- c(commands, block_buffer)
        block_buffer <- ""
        in_program <- FALSE
      } else {
        block_buffer <- paste0(block_buffer, "\n", trimmed)
      }
      next
    }

    # --- Handle mata...end blocks ---
    if (grepl("^mata\\s*:", trimmed, ignore.case = TRUE) || grepl("^mata\\s*$", trimmed, ignore.case = TRUE)) {
      in_mata <- TRUE
      block_buffer <- trimmed
      next
    }
    if (in_mata) {
      if (grepl("^end\\s*$", trimmed, ignore.case = TRUE)) {
        block_buffer <- paste0(block_buffer, "\n", trimmed)
        commands <- c(commands, block_buffer)
        block_buffer <- ""
        in_mata <- FALSE
      } else {
        block_buffer <- paste0(block_buffer, "\n", trimmed)
      }
      next
    }

    # Track brace depth for block constructs (foreach, forvalues, etc.)
    open_braces <- nchar(gsub("[^{]", "", trimmed))
    close_braces <- nchar(gsub("[^}]", "", trimmed))

    if (brace_depth > 0 || open_braces > 0) {
      brace_depth <- brace_depth + open_braces - close_braces
      block_buffer <- paste0(block_buffer, if (nchar(block_buffer) > 0) "\n" else "", trimmed)

      if (brace_depth <= 0) {
        brace_depth <- 0
        commands <- c(commands, block_buffer)
        block_buffer <- ""
      }
      next
    }

    if (delimit_mode == "semicolon") {
      # In semicolon mode, split on ;
      block_buffer <- paste0(block_buffer, " ", trimmed)
      while (grepl(";", block_buffer)) {
        semi_pos <- regexpr(";", block_buffer)
        cmd <- trimws(substr(block_buffer, 1, semi_pos - 1))
        block_buffer <- trimws(substr(block_buffer, semi_pos + 1, nchar(block_buffer)))
        if (nchar(cmd) > 0) commands <- c(commands, cmd)
      }
    } else {
      # In CR mode, each non-empty line is a command
      if (nchar(trimmed) > 0) {
        commands <- c(commands, trimmed)
      }
    }
  }

  # Flush remaining buffer
  if (nchar(trimws(block_buffer)) > 0) {
    commands <- c(commands, trimws(block_buffer))
  }

  commands
}

# ==============================================================================
# COMMAND PARSING
# ==============================================================================

# Stata command prefixes (stripped before identifying the command)
STATA_PREFIXES <- c(
  "quietly", "qui", "q",
  "noisily", "noi",
  "capture", "cap",
  "timer on", "timer off",
  "set more off", "set more on"
)

# Commands that are metadata / setup and should be silently skipped
SKIP_COMMANDS <- c(
  "set", "set more", "set seed", "set matsize", "set maxvar",
  "clear", "cls", "display", "di", "pause", "sleep", "exit",
  "version", "about", "pwd", "mkdir", "copy", "erase", "rm",
  "type", "which", "ssc", "net", "update", "ado", "help", "search",
  "log", "cmdlog", "notes", "char", "assert", "confirm",
  "label data", "label drop", "label dir", "label list", "label",
  "lab da", "lab drop", "lab dir", "lab li", "lab",
  "compress", "recast",
  "format", "order", "aorder", "describe", "desc", "lookfor",
  "save", "saveold", "export", "import", "insheet", "outsheet",
  "infile", "infix", "input", "file", "mata", "end",
  "timer", "query", "return", "creturn",
  "graph export", "graph save", "graph close", "graph drop",
  # R1a: removed "eststo" — it's now wired through convert_eststo so esttab
  # has populated `models` list. "est"/"estimates" stay skipped since they're
  # built-in metadata commands rather than the community-contributed eststo.
  "window", "snapshot", "estimates", "est",
  "sysuse", "webuse",
  "tempfile", "tempvar", "tempname",
  "scalar", "matrix_function",
  "syntax", "syntax,",
  "args",
  "program", "program define", "program drop",
  "capture", "noisily", "quietly",
  "fvset", "constraint",
  "postfile", "postclose", "post",
  "cross", "joinby", "fillin",
  "numlist", "tokenize",
  "unzipfile",
  "simulate", "simulate,",
  "permute",
  "macro", "macro drop",
  "list",
  "adopath", "sysdir",
  "cumul", "drawnorm",
  "grstyle", "grstyle init", "grstyle set"
)

# Commands that modify data and must execute before analyses
DATA_COMMANDS <- c(
  "use", "gen", "generate", "replace", "drop", "keep",
  "rename", "label", "encode", "decode",
  "destring", "tostring", "sort", "gsort",
  "recode", "egen", "merge", "append",
  "collapse", "reshape", "xtset", "tsset",
  "svyset", "duplicates", "fillin",
  "expand", "contract", "xfill", "set obs",
  "mvencode", "mvdecode", "split",
  "preserve", "restore",
  # Q2b: cd is now an emitted chunk (knit_exit guard) rather than a silent
  # skip; it must render BEFORE any analysis chunks so the guard can fire.
  "cd"
)

# Stata command recognition patterns
# Ordered longest-first for correct matching
COMMAND_PATTERNS <- c(
  # Multi-word commands (must come first)
  "graph twoway"    = "graph twoway",
  "graph bar"       = "graph bar",
  "graph box"       = "graph box",
  "graph pie"       = "graph pie",
  "graph hbar"      = "graph hbar",
  "graph dot"       = "graph dot",
  "graph matrix"    = "graph matrix",
  "graph combine"   = "graph combine",
  "scatter"         = "scatter",
  "label variable"  = "label variable",
  "label values"    = "label values",
  "label define"    = "label define",
  "label data"      = "label data",
  "label drop"      = "label drop",
  "label list"      = "label list",
  "label dir"       = "label dir",
  "label"           = "label",
  "lab var"          = "label variable",
  "lab val"          = "label values",
  "lab def"          = "label define",
  "lab da"           = "label data",
  "lab drop"         = "label drop",
  "lab li"           = "label list",
  "lab dir"          = "label dir",
  "lab"              = "label",
  "set more"        = "set more",
  "set obs"         = "set obs",
  "set seed"        = "set seed",
  "set matsize"     = "set matsize",
  "set maxvar"      = "set maxvar",
  "graph export"    = "graph export",
  "graph save"      = "graph save",
  "graph close"     = "graph close",

  # Estimation commands
  "reghdfe"         = "reghdfe",
  "ivregress"       = "ivregress",
  "ivreg2"          = "ivreg2",
  "regress"         = "regress",
  "reg"             = "regress",
  "areg"            = "areg",
  "xtreg"           = "xtreg",
  "xtlogit"         = "xtlogit",
  "xtprobit"        = "xtprobit",
  "xtpoisson"       = "xtpoisson",
  "xtnbreg"         = "xtnbreg",
  "logistic"        = "logistic",
  "logit"           = "logit",
  "probit"          = "probit",
  "ologit"          = "ologit",
  "oprobit"         = "oprobit",
  "mlogit"          = "mlogit",
  "tobit"           = "tobit",
  "truncreg"        = "truncreg",
  "poisson"         = "poisson",
  "nbreg"           = "nbreg",
  "zinb"            = "zinb",
  "zip"             = "zip",
  "heckman"         = "heckman",
  "sureg"           = "sureg",
  "nl"              = "nl",
  "cnreg"           = "cnreg",
  "qreg"            = "qreg",
  "rreg"            = "rreg",
  "mixed"           = "mixed",
  "melogit"         = "melogit",
  "meprobit"        = "meprobit",

  # Graph styling (cosmetic, skipped)
  "grstyle init"    = "grstyle",
  "grstyle set"     = "grstyle",
  "grstyle"         = "grstyle",

  # SSC packages (common in economics)
  "winsor"          = "winsor",
  "winsor2"         = "winsor2",
  "binscatter"      = "binscatter",
  "reclink"         = "reclink",
  "ivreg"           = "ivreg",
  "xtivreg"         = "xtivreg",
  "xtivreg2"        = "xtivreg2",
  "tsfilter"        = "tsfilter",
  "tssmooth"        = "tssmooth",
  "lowess"          = "lowess",
  "svmat"           = "svmat",
  "estout"          = "estout",
  "estadd"          = "estadd",
  "csdid"           = "csdid",
  "dfuller"         = "dfuller",
  "varsoc"          = "varsoc",
  "pperron"         = "pperron",
  "var"             = "var",
  "irf"             = "irf",
  "regsave"         = "regsave",
  "carryforward"    = "carryforward",
  "mmoulton"        = "mmoulton",
  "whitetst"        = "whitetst",

  # Causal inference / specialized
  "rdrobust"        = "rdrobust",
  "synth"           = "synth",
  "diff"            = "diff",
  "didregress"      = "didregress",
  "xtdidregress"    = "xtdidregress",

  # Post-estimation
  "predict"         = "predict",
  "margins"         = "margins",
  "marginsplot"     = "marginsplot",
  "contrast"        = "contrast",
  "pwcompare"       = "pwcompare",
  "lincom"          = "lincom",
  "nlcom"           = "nlcom",
  "test"            = "test",
  "testparm"        = "testparm",
  "hausman"         = "hausman",
  "estat"           = "estat",

  # Table / output commands
  "outreg2"         = "outreg2",
  "estout"          = "estout",
  "esttab"          = "esttab",
  "eststo"          = "eststo",
  "estadd"          = "estadd",
  "coefplot"        = "coefplot",
  "tabstat"         = "tabstat",
  "tabulate"        = "tabulate",
  "tab"             = "tabulate",
  "table"           = "table",
  "fre"             = "fre",

  # Descriptive / summary
  "summarize"       = "summarize",
  "sum"             = "summarize",
  "summ"            = "summarize",
  "su"              = "summarize",
  "describe"        = "describe",
  "desc"            = "describe",
  "des"             = "describe",
  "codebook"        = "codebook",
  "inspect"         = "inspect",
  "list"            = "list",

  # Correlations / tests
  "correlate"       = "correlate",
  "corr"            = "correlate",
  "pwcorr"          = "pwcorr",
  "spearman"        = "spearman",
  "ttest"           = "ttest",
  "ranksum"         = "ranksum",
  "signrank"        = "signrank",
  "kwallis"         = "kwallis",
  "ksmirnov"        = "ksmirnov",
  "oneway"          = "oneway",
  "anova"           = "anova",
  "manova"          = "manova",

  # Data manipulation
  "generate"        = "gen",
  "gen"             = "gen",
  "g"               = "gen",
  "replace"         = "replace",
  "drop"            = "drop",
  "keep"            = "keep",
  "rename"          = "rename",
  "ren"             = "rename",
  "recode"          = "recode",
  "egen"            = "egen",
  "encode"          = "encode",
  "decode"          = "decode",
  "destring"        = "destring",
  "tostring"        = "tostring",
  "sort"            = "sort",
  "gsort"           = "gsort",
  "merge"           = "merge",
  "append"          = "append",
  "collapse"        = "collapse",
  "reshape"         = "reshape",
  "use"             = "use",
  "duplicates"      = "duplicates",
  "fillin"          = "fillin",
  "expand"          = "expand",
  "contract"        = "contract",
  "clonevar"        = "clonevar",
  # `split strvar, parse(P)` splits a string variable into strvar1..strvarN on
  # delimiter P. The `^split(\s|$|,)` anchor in identify_command() prevents it
  # from shadowing longer words (e.g. a hypothetical `splitsample`); it is only
  # matched as a standalone command keyword.
  "split"           = "split",
  "xtile"           = "xtile",
  "pctile"          = "pctile",
  "count"           = "count_cmd",

  # Panel / time series setup
  "xtset"           = "xtset",
  "tsset"           = "tsset",
  "svyset"          = "svyset",

  # Graphics
  "histogram"       = "histogram",
  "hist"            = "histogram",
  "kdensity"        = "kdensity",
  "scatter"         = "scatter",
  "twoway"          = "graph twoway",
  "graph"           = "graph",

  # Control flow (handled as blocks)
  "foreach"         = "foreach",
  "forvalues"       = "forvalues",
  "while"           = "while",
  "if"              = "if_block",
  "else"            = "else_block",
  "program"         = "program",

  # Macro definitions
  "local"           = "local",
  "global"          = "global",
  "scalar"          = "scalar",
  "matrix"          = "matrix",
  "tempvar"         = "tempvar",
  "tempfile"        = "tempfile",
  "tempname"        = "tempname",

  # Matrix / output
  "matrix"          = "matrix",
  "putexcel"        = "putexcel",

  # Execute sub-scripts
  "do"              = "do",
  "run"             = "run",
  "include"         = "include",

  # Shell / external
  "shell"           = "shell",

  # Percentile / distribution
  "_pctile"         = "_pctile",
  "centile"         = "centile",

  # Mata
  "void"            = "mata_function",
  "mata"            = "mata",
  "real"            = "mata_function",
  "string"          = "mata_function",
  "transmorphic"    = "mata_function",

  # Misc
  "preserve"        = "preserve",
  "restore"         = "restore",
  "capture"         = "capture",
  "quietly"         = "quietly",
  "noisily"         = "noisily",
  "sysuse"          = "sysuse",
  "webuse"          = "webuse",
  "save"            = "save",
  "saveold"         = "saveold",
  "set"             = "set",
  "clear"           = "clear",
  "log"             = "log",
  "display"         = "display",
  "di"              = "display",
  "exit"            = "exit",
  "version"         = "version"
)

#' Parse a single Stata command into structured components
#'
#' Decomposes a raw Stata command string following the standard Stata
#' command anatomy: \code{[prefix:] command [varlist] [=exp] [if exp]
#' [in range] [using filename] [, options]}.
#'
#' @param cmd_text Character string containing a single raw Stata command.
#' @return A list with \code{command_type}, \code{raw}, \code{body},
#'   \code{variables}, \code{options}, \code{if_qualifier},
#'   \code{in_qualifier}, \code{using}, and \code{prefix}.
#' @examples
#' cmd <- parse_single_stata_command("regress y x1 x2, robust")
#' cmd$command_type
#' cmd$variables
#' cmd$options
#'
#' cmd2 <- parse_single_stata_command("gen newvar = oldvar + 1 if group == 1")
#' cmd2$command_type
#' cmd2$if_qualifier
#' @export
parse_single_stata_command <- function(cmd_text) {
  if (is.null(cmd_text) || nchar(trimws(cmd_text)) == 0) return(NULL)

  raw <- cmd_text
  cmd <- trimws(cmd_text)

  # --- Strip prefixes ---
  prefix <- NULL
  prefix_result <- strip_stata_prefixes(cmd)
  cmd <- prefix_result$cmd
  prefix <- prefix_result$prefix

  # --- Check for bysort/by prefix ---
  by_vars <- NULL
  sort_vars <- NULL
  by_match <- regexec("^(?:bysort|bys|by)\\s+([^:]+):\\s*(.*)", cmd, perl = TRUE)
  if (by_match[[1]][1] > 0) {
    parts <- regmatches(cmd, by_match)[[1]]
    by_spec <- trimws(parts[2])
    cmd <- trimws(parts[3])

    # bysort can have (sort_var) syntax: bysort group (sortvar): ...
    by_sort_match <- regexec("^([^(]+)\\(([^)]+)\\)", by_spec)
    if (by_sort_match[[1]][1] > 0) {
      by_parts <- regmatches(by_spec, by_sort_match)[[1]]
      by_vars <- parse_varlist(by_parts[2])
      sort_vars <- parse_varlist(by_parts[3])
    } else {
      by_vars <- parse_varlist(by_spec)
    }
    prefix <- c(prefix, paste0("bysort ", by_spec, ":"))
  }

  # --- Identify command type ---
  cmd_type <- identify_command(cmd)

  # --- Split body from options (at the comma) ---
  split <- split_body_options(cmd, cmd_type)
  body <- split$body
  options_str <- split$options

  # --- Extract if/in/using qualifiers from body ---
  qualifiers <- extract_qualifiers(body)
  body <- qualifiers$body
  if_qual <- qualifiers$if_qualifier
  in_qual <- qualifiers$in_qualifier
  using <- qualifiers$using

  # --- Parse options ---
  options <- parse_stata_options(options_str)

  # --- Extract variables from body (command-specific) ---
  variables <- extract_variables(cmd_type, body, options)

  list(
    raw = raw,
    command_type = cmd_type,
    body = body,
    variables = variables,
    options = options,
    options_str = options_str,
    if_qualifier = if_qual,
    in_qualifier = in_qual,
    weight = qualifiers$weight,
    using = using,
    prefix = prefix,
    by_vars = by_vars,
    sort_vars = sort_vars
  )
}

#' Strip Stata command prefixes
#'
#' @param cmd Command string
#' @return List with cleaned cmd and prefix vector
#' @noRd
strip_stata_prefixes <- function(cmd) {
  prefixes <- character()

  repeat {
    found <- FALSE
    # Check for colon-variant prefixes (qui:, quietly:, cap:, capture:, noi:, noisily:)
    for (pfx_colon in c("quietly:", "qui:", "capture:", "cap:", "noisily:", "noi:")) {
      if (grepl(paste0("^", pfx_colon, "\\s*"), cmd, ignore.case = TRUE)) {
        full_name <- switch(sub(":", "", pfx_colon),
          "qui" = "quietly", "quietly" = "quietly",
          "cap" = "capture", "capture" = "capture",
          "noi" = "noisily", "noisily" = "noisily"
        )
        prefixes <- c(prefixes, full_name)
        cmd <- trimws(sub(paste0("(?i)^", pfx_colon, "\\s*"), "", cmd))
        found <- TRUE
        break
      }
    }
    if (found) next

    # Check for quietly/capture/noisily prefix (space variant)
    for (pfx in c("quietly", "qui", "q", "noisily", "noi", "capture", "cap")) {
      pattern <- paste0("^", pfx, "\\s+")
      if (grepl(pattern, cmd, ignore.case = TRUE)) {
        # Map abbreviations to full names
        full_name <- switch(pfx,
          "qui" = "quietly", "q" = "quietly",
          "noi" = "noisily", "cap" = "capture",
          pfx
        )
        prefixes <- c(prefixes, full_name)
        cmd <- trimws(sub(pattern, "", cmd, ignore.case = TRUE))
        found <- TRUE
        break
      }
    }

    # Check for xi: prefix
    if (grepl("^xi:\\s*", cmd, ignore.case = TRUE)) {
      prefixes <- c(prefixes, "xi")
      cmd <- trimws(sub("^xi:\\s*", "", cmd, ignore.case = TRUE))
      found <- TRUE
    }

    if (!found) break
  }

  list(cmd = cmd, prefix = if (length(prefixes) > 0) prefixes else NULL)
}

#' Identify the Stata command type from the command string
#'
#' @param cmd Command string (prefixes already stripped)
#' @return Command type string
#' @noRd
identify_command <- function(cmd) {
  cmd_lower <- tolower(cmd)

  # Try matching against pattern dictionary (longest patterns first)
  pattern_names <- names(COMMAND_PATTERNS)
  # Sort by length descending for longest-first matching
  pattern_names <- pattern_names[order(nchar(pattern_names), decreasing = TRUE)]

  for (pat in pattern_names) {
    pat_regex <- paste0("^", pat, "(\\s|$|,)")
    if (grepl(pat_regex, cmd_lower, perl = TRUE)) {
      return(COMMAND_PATTERNS[[pat]])
    }
  }

  # If no match, take the first word
  first_word <- tolower(sub("\\s.*", "", cmd))
  first_word
}

#' Split command body from options at the comma boundary
#'
#' The comma in Stata separates the command body from options.
#' Must respect parentheses and quoted strings.
#'
#' @param cmd Full command string
#' @param cmd_type Command type (some commands need special handling)
#' @return List with body and options
#' @noRd
split_body_options <- function(cmd, cmd_type) {
  # Find the command keyword and remove it from the front
  cmd_lower <- tolower(cmd)

  # Find the option comma (not inside parens or quotes)
  paren_depth <- 0
  in_quote <- FALSE
  comma_pos <- -1

  chars <- strsplit(cmd, "")[[1]]
  for (i in seq_along(chars)) {
    ch <- chars[i]
    if (ch == '"') in_quote <- !in_quote
    if (!in_quote) {
      if (ch == '(') paren_depth <- paren_depth + 1
      if (ch == ')') paren_depth <- paren_depth - 1
      if (ch == ',' && paren_depth == 0) {
        comma_pos <- i
        break
      }
    }
  }

  if (comma_pos > 0) {
    body <- trimws(substr(cmd, 1, comma_pos - 1))
    options <- trimws(substr(cmd, comma_pos + 1, nchar(cmd)))
  } else {
    body <- trimws(cmd)
    options <- ""
  }

  list(body = body, options = options)
}

#' Extract if/in/using qualifiers from command body
#'
#' @param body Command body (after command keyword, before options)
#' @return List with cleaned body, if_qualifier, in_qualifier, using
#' @noRd
extract_qualifiers <- function(body) {
  if_qual <- NULL
  in_qual <- NULL
  using <- NULL

  # All three qualifier extractors below MUST be quote-aware. A Stata string
  # literal can contain the letters i/n/u/s/g (e.g. "Associate degree in
  # college (2-year)") that would otherwise match the qualifier keyword and
  # cause the body to be sliced inside the string, producing unclosed-string
  # parse errors downstream. find_unquoted_word() handles this.

  # Extract 'using "filename"' or 'using filename'
  using_pos <- find_unquoted_word(body, "using")
  if (using_pos > 0) {
    after <- substr(body, using_pos + 5L, nchar(body))
    qm <- regexec('^\\s*"([^"]+)"', after, perl = TRUE)
    if (qm[[1]][1] > 0) {
      using <- regmatches(after, qm)[[1]][2]
      consumed <- attr(qm[[1]], "match.length")[1]
    } else {
      um <- regexec('^\\s*(\\S+)', after, perl = TRUE)
      if (um[[1]][1] > 0) {
        using <- regmatches(after, um)[[1]][2]
        consumed <- attr(um[[1]], "match.length")[1]
      } else {
        consumed <- 0L
      }
    }
    body <- trimws(paste0(
      substr(body, 1, using_pos - 1L),
      substr(body, using_pos + 5L + consumed, nchar(body))
    ))
  }

  # Extract 'in range' (e.g., in 1/100) — the range pattern's required `/`
  # is what disambiguates a real `in` qualifier from a variable name token.
  in_pos <- find_unquoted_word(body, "in")
  if (in_pos > 0) {
    after <- substr(body, in_pos + 2L, nchar(body))
    rm <- regexec('^\\s*(\\S+/\\S+)', after, perl = TRUE)
    if (rm[[1]][1] > 0) {
      in_qual <- regmatches(after, rm)[[1]][2]
      consumed <- attr(rm[[1]], "match.length")[1]
      body <- trimws(paste0(
        substr(body, 1, in_pos - 1L),
        substr(body, in_pos + 2L + consumed, nchar(body))
      ))
    }
  }

  # Extract weight spec — Stata accepts both the short form (aw/pw/fw/iw)
  # and the full form (aweight/pweight/fweight/iweight). Leaving any of these
  # in the body lets `[pweight + = + weight]` leak into formula context and
  # break R parsing (the bracket cluster gets treated as additional varlist
  # tokens by the regression converter). Capture both before extract_variables.
  # The weight text is kept in `weight` (it used to be discarded here, so no
  # converter and no report could know the command was weighted).
  weight <- NULL
  # Every spelling Stata reads: [w]eight, [aw]eight, [fw]eight, [pw]eight,
  # [iw]eight, [freq]uency, [cell]size, each down to its shortest form. `==`
  # after the name is a comparison in a subscript, not a weight.
  weight_pattern <- paste0('\\s*\\[\\s*(?:[afpi]?w(?:e(?:i(?:g(?:h(?:t)?)?)?)?)?|',
                           'freq(?:u(?:e(?:n(?:c(?:y)?)?)?)?)?|cell(?:s(?:i(?:z(?:e)?)?)?)?)',
                           '\\s*=(?!=)\\s*[^]]+\\]')
  if (grepl(weight_pattern, body, ignore.case = TRUE, perl = TRUE)) {
    weight <- trimws(regmatches(body, regexpr(weight_pattern, body, ignore.case = TRUE, perl = TRUE)))
    body <- trimws(sub(weight_pattern, '', body, ignore.case = TRUE, perl = TRUE))
  }

  # Extract 'if condition' — quote-aware; if_qual extends from the `if`
  # keyword to end-of-body. `using` and `in` clauses have already been
  # stripped above, so EOL is the only correct terminator.
  if_pos <- find_unquoted_word(body, "if")
  if (if_pos > 0 && nchar(trimws(substr(body, 1, if_pos - 1L))) > 0) {
    if_qual <- trimws(substr(body, if_pos + 2L, nchar(body)))
    body <- trimws(substr(body, 1, if_pos - 1L))
  }

  list(body = body, if_qualifier = if_qual, in_qualifier = in_qual, using = using,
       weight = weight)
}

#' Parse Stata options string into a named list
#'
#' Options are space-separated, some with parenthesized arguments.
#' e.g., "robust cluster(firmid) level(95) noconstant"
#'
#' @param opts_str Options string
#' @return Named list of options
#' @noRd
parse_stata_options <- function(opts_str) {
  if (is.null(opts_str) || nchar(trimws(opts_str)) == 0) return(list())

  opts_str <- trimws(opts_str)
  result <- list()

  # Match option(arg) or standalone option. Stata tolerates whitespace between
  # the option keyword and its parenthesized argument (e.g. `gen (c_)` is the
  # same as `gen(c_)`), so allow `\s*` before the `(`. Without this, `tab country,
  # gen (c_)` parsed `gen`=TRUE with an orphaned `c_` token, so the dummy stub
  # name was lost (round-3 CSI §3.3 `c_2-c_4`). The `\s*\(` only attaches when a
  # `(` actually follows, so a bare option before an unrelated word is unaffected.
  pattern <- '(\\w+)(?:\\s*\\(([^)]*)\\))?'
  matches <- gregexpr(pattern, opts_str, perl = TRUE)
  tokens <- regmatches(opts_str, matches)[[1]]

  for (token in tokens) {
    m <- regexec('(\\w+)(?:\\s*\\(([^)]*)\\))?', token, perl = TRUE)
    parts <- regmatches(token, m)[[1]]
    opt_name <- tolower(parts[2])
    opt_val <- if (length(parts) >= 3 && nchar(parts[3]) > 0) parts[3] else TRUE
    result[[opt_name]] <- opt_val
  }

  result
}

#' Extract variables from command body based on command type
#'
#' @param cmd_type Command type
#' @param body Command body (command keyword already identified)
#' @return Named list of variable roles
#' @noRd
extract_variables <- function(cmd_type, body, options = list()) {
  # Remove the command keyword from the body first
  body_no_cmd <- remove_command_keyword(body, cmd_type)

  switch(cmd_type,
    "regress"    = extract_regression_vars(body_no_cmd),
    "reghdfe"    = extract_reghdfe_vars(body_no_cmd, options),
    "areg"       = extract_areg_vars(body_no_cmd, options),
    "xtreg"      = extract_regression_vars(body_no_cmd),
    "ivregress"  = extract_iv_vars(body_no_cmd),
    "ivreg2"     = extract_iv_vars(body_no_cmd),
    "logit"      = extract_regression_vars(body_no_cmd),
    "probit"     = extract_regression_vars(body_no_cmd),
    "ologit"     = extract_regression_vars(body_no_cmd),
    "oprobit"    = extract_regression_vars(body_no_cmd),
    "mlogit"     = extract_regression_vars(body_no_cmd),
    "tobit"      = extract_regression_vars(body_no_cmd),
    "poisson"    = extract_regression_vars(body_no_cmd),
    "nbreg"      = extract_regression_vars(body_no_cmd),
    "logistic"   = extract_regression_vars(body_no_cmd),
    "mixed"      = extract_mixed_vars(body_no_cmd),
    "melogit"    = extract_mixed_vars(body_no_cmd),
    "meprobit"   = extract_mixed_vars(body_no_cmd),
    "gen"        = extract_gen_vars(body_no_cmd),
    "replace"    = extract_gen_vars(body_no_cmd),
    "egen"       = extract_egen_vars(body_no_cmd),
    "drop"       = extract_drop_keep_vars(body_no_cmd),
    "keep"       = extract_drop_keep_vars(body_no_cmd),
    "rename"     = extract_rename_vars(body_no_cmd),
    "recode"     = extract_recode_vars(body_no_cmd),
    "merge"      = extract_merge_vars(body_no_cmd),
    "collapse"   = extract_collapse_vars(body_no_cmd),
    "reshape"    = extract_reshape_vars(body_no_cmd),
    "tabulate"   = extract_tabulate_vars(body_no_cmd),
    "summarize"  = extract_simple_varlist(body_no_cmd),
    "correlate"  = extract_simple_varlist(body_no_cmd),
    "pwcorr"     = extract_simple_varlist(body_no_cmd),
    "ttest"      = extract_ttest_vars(body_no_cmd),
    "sort"       = extract_simple_varlist(body_no_cmd),
    "gsort"      = extract_simple_varlist(body_no_cmd),
    "tabstat"    = extract_simple_varlist(body_no_cmd),
    "histogram"  = extract_simple_varlist(body_no_cmd),
    "kdensity"   = extract_simple_varlist(body_no_cmd),
    "predict"    = extract_predict_vars(body_no_cmd),
    "use"        = extract_use_vars(body_no_cmd),
    "destring"   = extract_simple_varlist(body_no_cmd),
    "tostring"   = extract_simple_varlist(body_no_cmd),
    "split"      = extract_simple_varlist(body_no_cmd),
    "encode"     = extract_simple_varlist(body_no_cmd),
    "decode"     = extract_simple_varlist(body_no_cmd),
    "xtset"      = extract_simple_varlist(body_no_cmd),
    "tsset"      = extract_simple_varlist(body_no_cmd),
    "label variable" = extract_label_var_vars(body_no_cmd),
    "label values"   = extract_label_val_vars(body_no_cmd),
    # Default: try to extract a simple varlist
    extract_simple_varlist(body_no_cmd)
  )
}

#' Remove the command keyword from the body to get the argument portion
#'
#' @param body Full command body
#' @param cmd_type Identified command type
#' @return Body with command keyword removed
#' @noRd
remove_command_keyword <- function(body, cmd_type) {
  # Map cmd_type back to possible keywords
  keywords <- switch(cmd_type,
    "regress"     = c("regress", "reg"),
    "gen"         = c("generate", "gen"),
    "summarize"   = c("summarize", "sum", "su"),
    "tabulate"    = c("tabulate", "tab"),
    "correlate"   = c("correlate", "corr"),
    "histogram"   = c("histogram", "hist"),
    "graph twoway" = c("graph twoway", "twoway"),
    "label variable" = c("label variable", "lab var"),
    "label values"   = c("label values", "lab val"),
    "label define"   = c("label define", "lab def"),
    "label"          = c("label", "lab"),
    "mixed"          = c("mixed"),
    "melogit"        = c("melogit"),
    "meprobit"       = c("meprobit"),
    cmd_type
  )

  body_lower <- tolower(trimws(body))
  for (kw in keywords) {
    # Use fixed-string matching to avoid regex issues with special chars
    kw_lower <- tolower(kw)
    if (startsWith(body_lower, kw_lower)) {
      rest <- substr(body_lower, nchar(kw_lower) + 1, nchar(body_lower))
      if (nchar(rest) == 0 || grepl("^\\s", rest)) {
        body <- trimws(substr(body, nchar(kw) + 1, nchar(body)))
        break
      }
    }
  }
  body
}

# ==============================================================================
# VARIABLE EXTRACTION HELPERS (per command type)
# ==============================================================================

extract_simple_varlist <- function(body) {
  vars <- parse_varlist(body)
  list(all = vars)
}

extract_mixed_vars <- function(body) {
  # mixed depvar indvars || group: [re_vars], options
  # Extract the fixed-effects part (before ||)
  fixed_part <- sub("\\|\\|.*$", "", body)
  vars <- parse_varlist(fixed_part)
  if (length(vars) == 0) return(list(dependent = NULL, independent = character()))
  list(
    dependent = vars[1],
    independent = vars[-1]
  )
}

extract_regression_vars <- function(body) {
  vars <- parse_varlist(body)
  if (length(vars) == 0) return(list(dependent = NULL, independent = character()))
  list(
    dependent = vars[1],
    independent = vars[-1]
  )
}

extract_reghdfe_vars <- function(body, options) {
  reg_vars <- extract_regression_vars(body)
  absorb_vars <- character()
  cluster_vars <- character()

  if (!is.null(options$absorb)) {
    absorb_vars <- parse_varlist(options$absorb)
  }
  if (!is.null(options$cluster) && is.character(options$cluster)) {
    cluster_vars <- parse_varlist(options$cluster)
  }
  if (!is.null(options$vce) && is.character(options$vce)) {
    # vce(cluster firmid)
    vce_match <- regexec("cluster\\s+(\\S+)", options$vce)
    if (vce_match[[1]][1] > 0) {
      cluster_vars <- c(cluster_vars, regmatches(options$vce, vce_match)[[1]][2])
    }
  }

  c(reg_vars, list(absorb = absorb_vars, cluster = cluster_vars))
}

extract_areg_vars <- function(body, options) {
  reg_vars <- extract_regression_vars(body)
  absorb_var <- NULL
  if (!is.null(options$absorb) && is.character(options$absorb)) {
    absorb_var <- trimws(options$absorb)
  }
  c(reg_vars, list(absorb = absorb_var))
}

extract_iv_vars <- function(body) {
  # ivregress 2sls y x1 x2 (endog = inst1 inst2)
  # ivreg2 y x1 x2 (endog = inst1 inst2)
  body <- trimws(body)

  # Remove estimation method (2sls, liml, gmm) if present
  body <- sub("^(2sls|liml|gmm)\\s+", "", body, ignore.case = TRUE)

  # Find parenthesized endogenous/instrument specification
  paren_match <- regexec("\\(([^)]+)\\)", body)
  endog_vars <- character()
  instrument_vars <- character()

  if (paren_match[[1]][1] > 0) {
    paren_content <- regmatches(body, paren_match)[[1]][2]
    # Split on =
    eq_parts <- strsplit(paren_content, "=")[[1]]
    if (length(eq_parts) == 2) {
      endog_vars <- parse_varlist(eq_parts[1])
      instrument_vars <- parse_varlist(eq_parts[2])
    }
    # Remove the parenthesized part from body
    body <- trimws(sub("\\([^)]+\\)", "", body))
  }

  other_vars <- parse_varlist(body)
  depvar <- if (length(other_vars) > 0) other_vars[1] else NULL
  exog_vars <- if (length(other_vars) > 1) other_vars[-1] else character()

  list(
    dependent = depvar,
    exogenous = exog_vars,
    endogenous = endog_vars,
    instruments = instrument_vars
  )
}

extract_gen_vars <- function(body) {
  # gen type newvar = expression
  # Possible type prefix: byte, int, long, float, double, str#
  body <- sub("^(byte|int|long|float|double|str[0-9]+)\\s+", "", body, ignore.case = TRUE)

  eq_pos <- regexpr("=", body)
  if (eq_pos > 0) {
    target <- trimws(substr(body, 1, eq_pos - 1))
    expression <- trimws(substr(body, eq_pos + 1, nchar(body)))
    list(target = target, expression = expression)
  } else {
    list(target = body, expression = "")
  }
}

extract_egen_vars <- function(body) {
  # egen type newvar = fcn(args), by(...)
  body <- sub("^(byte|int|long|float|double|str[0-9]+)\\s+", "", body, ignore.case = TRUE)

  eq_pos <- regexpr("=", body)
  if (eq_pos > 0) {
    target <- trimws(substr(body, 1, eq_pos - 1))
    rhs <- trimws(substr(body, eq_pos + 1, nchar(body)))

    # Parse function call: fcn(args)
    func_match <- regexec("^(\\w+)\\((.*)\\)$", rhs, perl = TRUE)
    if (func_match[[1]][1] > 0) {
      parts <- regmatches(rhs, func_match)[[1]]
      list(
        target = target,
        egen_func = parts[2],
        args = trimws(parts[3]),
        source_vars = parse_varlist(parts[3])
      )
    } else {
      list(target = target, egen_func = rhs, args = "", source_vars = character())
    }
  } else {
    list(target = "", egen_func = "", args = body, source_vars = parse_varlist(body))
  }
}

extract_drop_keep_vars <- function(body) {
  vars <- parse_varlist(body)
  list(all = vars)
}

extract_rename_vars <- function(body) {
  # rename old new  OR  rename (old1 old2) (new1 new2)
  paren_match <- regexec("\\(([^)]+)\\)\\s*\\(([^)]+)\\)", body)
  if (paren_match[[1]][1] > 0) {
    parts <- regmatches(body, paren_match)[[1]]
    old_vars <- parse_varlist(parts[2])
    new_vars <- parse_varlist(parts[3])
    list(old = old_vars, new = new_vars)
  } else {
    vars <- parse_varlist(body)
    if (length(vars) >= 2) {
      list(old = vars[1], new = vars[2])
    } else {
      list(old = vars, new = character())
    }
  }
}

extract_recode_vars <- function(body) {
  # recode var (rule1) (rule2) ...
  var_match <- regexec("^(\\S+)\\s+(.+)", body)
  if (var_match[[1]][1] > 0) {
    parts <- regmatches(body, var_match)[[1]]
    var <- parts[2]
    rules_str <- parts[3]
    # Extract parenthesized rules
    rules <- regmatches(rules_str, gregexpr("\\([^)]+\\)", rules_str))[[1]]
    list(variable = var, rules = rules)
  } else {
    list(variable = body, rules = list())
  }
}

extract_merge_vars <- function(body) {
  # merge 1:1 varlist using "filename"
  # merge m:1 varlist using filename
  merge_type_match <- regexec("^(1:1|m:1|1:m|m:m)\\s+(.+)", body, ignore.case = TRUE)
  if (merge_type_match[[1]][1] > 0) {
    parts <- regmatches(body, merge_type_match)[[1]]
    merge_type <- parts[2]
    rest <- parts[3]
    key_vars <- parse_varlist(rest)
    list(merge_type = merge_type, key_vars = key_vars)
  } else {
    list(merge_type = "1:1", key_vars = parse_varlist(body))
  }
}

extract_collapse_vars <- function(body) {
  # collapse (stat) varlist [, by(group)]
  stat_match <- regexec("\\(([^)]+)\\)\\s*(.*)", body)
  if (stat_match[[1]][1] > 0) {
    parts <- regmatches(body, stat_match)[[1]]
    stat <- trimws(parts[2])
    vars <- parse_varlist(parts[3])
    list(stat = stat, variables = vars)
  } else {
    list(stat = "mean", variables = parse_varlist(body))
  }
}

extract_reshape_vars <- function(body) {
  # reshape wide/long varlist, i(id) j(time)
  shape_match <- regexec("^(wide|long)\\s+(.*)", body, ignore.case = TRUE)
  if (shape_match[[1]][1] > 0) {
    parts <- regmatches(body, shape_match)[[1]]
    direction <- tolower(parts[2])
    stub_vars <- parse_varlist(parts[3])
    list(direction = direction, stubs = stub_vars)
  } else {
    list(direction = "", stubs = parse_varlist(body))
  }
}

extract_tabulate_vars <- function(body) {
  vars <- parse_varlist(body)
  if (length(vars) == 1) {
    list(row_var = vars[1], col_var = NULL)
  } else if (length(vars) >= 2) {
    list(row_var = vars[1], col_var = vars[2])
  } else {
    list(row_var = NULL, col_var = NULL)
  }
}

extract_ttest_vars <- function(body) {
  # ttest varname == value
  # ttest varname, by(groupvar)
  eq_match <- regexec("^(\\S+)\\s*==?\\s*(\\S+)", body)
  if (eq_match[[1]][1] > 0) {
    parts <- regmatches(body, eq_match)[[1]]
    list(variable = parts[2], test_value = parts[3], type = "one-sample")
  } else {
    vars <- parse_varlist(body)
    list(variable = if (length(vars) > 0) vars[1] else NULL, type = "two-sample")
  }
}

extract_predict_vars <- function(body) {
  vars <- parse_varlist(body)
  list(new_var = if (length(vars) > 0) vars[1] else "yhat")
}

extract_use_vars <- function(body) {
  # use "filename" [, clear]
  # use varlist using "filename"
  filename <- NULL
  file_match <- regexec('"([^"]+)"', body)
  if (file_match[[1]][1] > 0) {
    filename <- regmatches(body, file_match)[[1]][2]
  } else {
    # Unquoted filename
    filename <- trimws(body)
  }
  list(filename = filename)
}

extract_label_var_vars <- function(body) {
  # label variable varname "label text"
  parts <- regexec('^(\\S+)\\s+"([^"]*)"', body)
  if (parts[[1]][1] > 0) {
    m <- regmatches(body, parts)[[1]]
    list(variable = m[2], label_text = m[3])
  } else {
    list(variable = body, label_text = "")
  }
}

extract_label_val_vars <- function(body) {
  # label values varname labelname
  vars <- parse_varlist(body)
  list(variable = if (length(vars) > 0) vars[1] else NULL,
       label_name = if (length(vars) > 1) vars[2] else NULL)
}
