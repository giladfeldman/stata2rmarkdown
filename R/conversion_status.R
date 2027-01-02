# conversion_status.R
# Wires the conversion ledger of status.R into the command loop. Every command
# read from the .do file, and every weight, `if`, `in`, by-prefix and option
# on it, is examined here and ends as converted, approximated, not converted or
# failed. Nothing in this file changes the R code a converter writes: it only
# records what the converters did, so the report and the returned status can
# say it.
#
# How a dropped qualifier or option is found: the command is converted a second
# time with that one piece taken away. If the R code is the same with and
# without it, the piece had no effect on the code, so it was dropped. This
# needs no list of "which converter honours what" that could go stale.

# Commands that give no result and change no data. They are not directives and
# are not entered in the ledger, except in the forms .s2r_silent_reason() names
# (`set` with a setting not known to be harmless, `clear` with the old data
# still in use, `version #: command`, `display` of a value, `local ++i`). `local`/`global` definitions are here because
# their effect is in the commands they are expanded into; a macro reference
# that was NOT expanded is reported on the command that still carries it.
.S2R_NO_RESULT_COMMANDS <- c(
  "set", "set more", "set matsize", "set maxvar", "clear", "cls", "pause",
  "sleep", "version", "about", "pwd", "which", "ssc", "net", "update", "ado",
  "help", "search", "log", "cmdlog", "compress", "timer", "query", "window",
  "adopath", "sysdir", "graph close", "capture", "noisily", "quietly",
  "mkdir", "end", "display", "di", "local", "global", "preserve", "restore",
  "eststo", "cd"
)

# Settings of `set` that change limits, the screen or the layout of a table, or
# whether a command stops, and never data or a result. Each was read in Stata's
# manual entry "set" (stata.com/manuals/rset.pdf) or its help file; `memory`
# and its short forms are from before Stata 12 and no longer documented. Every
# other setting (`set type`, `set level`, `set emptycells`, ...) is reported.
.S2R_HARMLESS_SETTINGS <- c(
  "more", "matsize", "mat", "maxvar", "memory", "mem", "max_memory", "min_memory", "niceness",
  "segmentsize", "processors", "linesize", "pagesize", "scrollbufsize", "logtype", "trace",
  "tracedepth", "rmsg", "graphics", "scheme", "autotabgraphs", "printcolor", "copycolor",
  "varabbrev", "cformat", "pformat", "sformat", "showbaselevels", "showemptycells", "showomitted",
  "fvlabel", "fvwrap", "fvwrapon", "lstretch", "iterlog", "dots", "logmsg", "linegap",
  "traceexpand", "tracesep", "traceindent", "tracenumber", "tracehilite",
  "adosize", "max_preservemem", "maxdb", "maxbezierpath", "reventries", "searchdefault",
  "fastscroll", "doublebuffer", "dockable", "floatwindows", "locksplitters", "pinnable",
  "smoothfonts", "taskbargroups", "playsnd", "notifyuser", "revkeyboard", "varkeyboard", "doeditbackup"
)

#' Why a command that is normally left out of the ledger has to be in it
#'
#' @return A reason, or NULL when leaving the command out loses nothing.
#' @noRd
.s2r_silent_reason <- function(cmd, dta_info = NULL) {
  ct <- as.character(cmd$command_type %||% "")
  txt <- trimws(.s2r_strip_prefixes(paste(as.character(cmd$raw %||% ""), collapse = " ")))
  if (ct == "set" && !tolower(sub("^set\\s*([A-Za-z_]*).*$", "\\1", txt, ignore.case = TRUE)) %in% .S2R_HARMLESS_SETTINGS) {
    return("this setting is not carried out, and it may change the data or the results of later commands")
  }
  if (ct == "clear" && isTRUE(dta_info$data_state$clear_lost)) {
    return("the data are not cleared: the R code of the commands after it still works on the data loaded before")
  }
  if (ct == "version" && grepl("^version\\b[^:]*:\\s*\\S", txt, perl = TRUE)) {
    return("the command after `version ...:` is not run")
  }
  if (ct == "local" && grepl("^local\\s*(\\+\\+|--)|^local\\s+\\w+\\s*(\\+\\+|--)\\s*$", txt, perl = TRUE)) {
    return("the macro is not counted up or down: later commands use its old value")
  }
  if (ct == "display") {
    # What is left without quoted text, styles and positions is a value.
    rest <- gsub('"[^"]*"', " ", txt)
    rest <- sub("^(display|di)\\b", "", rest, perl = TRUE, ignore.case = TRUE)
    rest <- gsub("\\b(as|in)\\s+\\w+|\\b_(col|column|skip|dup|char|s|c)\\s*\\([^)]*\\)|\\b_(newline|n|continue|c|request)\\b(\\s*\\([^)]*\\))?|%[-0-9.,a-z]+",
                 " ", rest, perl = TRUE)
    if (grepl("[A-Za-z0-9]", rest) || grepl("`[^\"']", txt, perl = TRUE)) {
      return("the value shown by this command is not in the report")
    }
  }
  NULL
}

# Options that change neither a number nor a table.
.S2R_NO_RESULT_OPTIONS <- c("replace", "clear", "nolog", "noisily", "quietly")

# Options that ask for what the R code written for that command does with or
# without them. Taking such an option away leaves the code unchanged, yet the
# option is honoured: it is entered as converted. (`ll` only as `ll(0)`.)
.S2R_OPTION_IS_DEFAULT <- list(
  xtreg = "fe",        # the within model is what the converter writes by default
  tobit = "ll",        # left-censoring at 0 is what the converter writes by default
  destring = "force",  # as.numeric() always turns text that is no number into missing
  esttab = "se",       # the modelsummary table shows standard errors
  estout = "se",
  mixed = "reml"       # lme4::lmer() fits by REML
)

# Commands whose options are styling. They are not examined one by one.
.S2R_GRAPH_COMMANDS <- c(
  "scatter", "histogram", "kdensity", "graph", "graph twoway", "graph bar",
  "graph box", "graph pie", "graph hbar", "graph dot", "graph matrix",
  "graph combine", "twoway", "coefplot", "marginsplot", "binscatter", "lowess"
)

# Stata functions and idioms the converter writes R code for, where that R code
# does not compute what Stata computes. Each was measured on the generated code
# (audit 2026-12-22). A command that uses one is entered as approximated: the
# number in the report may differ from Stata's, and the report says so.
# `types`: command types the rule applies to (NULL = every command).
.S2R_INEXACT <- list(
  list(rx = "\\bround\\s*\\(", types = NULL,
       why = "round(): Stata rounds halves away from zero and reads a second argument as the unit to round to; the R code calls R's round(), which rounds halves to even and reads a second argument as a number of digits"),
  list(rx = "\\bsubstr\\s*\\(", types = NULL,
       why = "substr(): in Stata the third argument is a length; the R code passes it to R's substr(), where it is an end position"),
  list(rx = "\\bsubinstr\\s*\\(", types = NULL,
       why = "subinstr(): Stata replaces a literal text, as often as the fourth argument says; the R code treats the text as a pattern and may replace only the first match"),
  list(rx = "\\b(max|min)\\s*\\(", types = NULL,
       why = "max()/min(): Stata ignores missing arguments; the R code returns missing when any argument is missing"),
  list(rx = "\\bsum\\s*\\(", types = c("gen", "replace"),
       why = "sum() in generate/replace is a running sum in Stata; the R code computes one total for all rows"),
  list(rx = "(==|!=|~=|<=|>=|<|>)\\s*\\.[a-z](?![0-9A-Za-z_.(])", types = NULL,
       why = "extended missing value (.a to .z): R has one missing value; the comparison is not translated"),
  list(rx = "\\btd\\s*\\(", types = NULL,
       why = "td() date literal: it becomes Stata's day number (days since 1960); a date variable read from a .dta file is an R Date (days since 1970), so the comparison is with the wrong day"),
  list(rx = "^\\s*xtile\\b", types = NULL,
       why = "xtile: Stata keeps tied values in one group; the R code (ntile) splits ties to make groups of equal size"),
  list(rx = "^\\s*signrank\\s+[A-Za-z_][A-Za-z0-9_]*\\s*=\\s*[A-Za-z_]", types = NULL,
       why = "signrank against a second variable is a paired test in Stata; the R code tests the first variable against zero"),
  list(rx = "\\bc\\.([A-Za-z_][A-Za-z0-9_]*)##?c\\.\\1(?![A-Za-z0-9_])", types = NULL,
       why = "c.x#c.x: the square of a variable is written as x:x, of which R keeps only the linear term, so the squared term is lost"),
  list(rx = "^\\s*tobit\\b(?!.*\\bll\\s*\\()", types = NULL,
       why = "tobit without ll(): the R code censors from below at 0, which the command did not ask for"),
  list(rx = "^\\s*recode\\s+[A-Za-z_][A-Za-z0-9_]*\\s+[A-Za-z_][A-Za-z0-9_]*[^(]*\\(", types = NULL,
       why = "recode with several variables: only the first variable is recoded"),
  list(rx = "^\\s*su(m(m(a(r(i(z(e)?)?)?)?)?)?)?\\b[^,]*,(.*\\s)?d(e(t(a(i(l)?)?)?)?)?(\\s|$)", types = NULL,
       why = "summarize, detail: percentiles are computed with R's default definition, which differs from Stata's in small samples"),
  # Measured in Stata 19 (2027-01-02): `replace y = y[_n-1] if missing(y)` fills a run of missing values.
  list(rx = "\\breplace\\s+([A-Za-z_][A-Za-z0-9_]*)\\s*=.*(?<![A-Za-z0-9_.])\\1\\[\\s*(?!_n\\s*(\\+|\\])|_N\\s*\\])", types = "replace",
       why = "replace that reads an earlier row of the variable it changes: Stata works row by row and reads the new value there; the R code reads the old value, so a run of missing values is filled one step only"),
  # Measured in Stata 19 (2027-01-02): `regress y x if z < r(mean)` uses every row with a z.
  list(rx = "\\bif\\b.*(?<![A-Za-z0-9_.])r\\(",
       types = c("regress", "anova", "mixed", "glm"),
       why = "r() in the if condition: this Stata command replaces r() before it reads the condition, so Stata may compare with a missing value there; the R code uses the number. Check which rows your Stata output used"),
  # Added after the cross-model review of 2026-12-22 (read from the converters).
  list(rx = "\\blength\\s*\\(", types = NULL,
       why = "length(): Stata gives the number of characters of a text; the R code calls R's length(), which gives the number of values"),
  list(rx = "^\\s*egen\\b[^=]*=\\s*rank\\s*\\(", types = NULL,
       why = "egen rank(): Stata gives a missing rank to a missing value; the R code ranks missing values last"),
  list(rx = "^\\s*egen\\b[^=]*=\\s*(pctile|iqr)\\s*\\(", types = NULL,
       why = "egen pctile()/iqr(): percentiles are computed with R's default definition, which differs from Stata's in small samples"),
  list(rx = "^\\s*recode\\b.*[(\\s]-?[0-9]+\\s*/\\s*-?[0-9]+\\s*[=)\\s]", types = NULL,
       why = "recode with a range such as 1/5: Stata recodes every value in the range; the R code matches whole numbers only"),
  list(rx = "^\\s*tabstat\\b.*\\b(p(1|5|10|25|75|90|95|99)|iqr)\\b", types = NULL,
       why = "tabstat percentiles: computed with R's default definition, which differs from Stata's in small samples"),
  list(rx = "^\\s*(winsor2?|centile|_pctile|pctile)\\b", types = NULL,
       why = "percentiles are computed with R's default definition, which differs from Stata's in small samples"),
  list(rx = "^\\s*mixed\\b(?!.*\\breml\\b)", types = NULL,
       why = "mixed: Stata fits by maximum likelihood unless reml is given; the R code (lme4::lmer) fits by restricted maximum likelihood"),
  list(rx = "^\\s*(ranksum|signrank)\\b", types = NULL,
       why = "ranksum/signrank: R's wilcox.test gives an exact p-value in small samples without ties and a continuity-corrected one otherwise; Stata reports the normal approximation without that correction"),
  list(rx = "^\\s*(esttab|estout|outreg2)\\b", types = NULL,
       why = "estimates table: the R table (modelsummary) shows standard errors and stars at .1/.05/.01 whatever the command asks for; esttab by default shows t statistics and stars at .05/.01/.001"),
  list(rx = "^\\s*varsoc\\b", types = NULL,
       why = "varsoc: AIC, HQIC and SBIC differ from Stata's by a normalization constant (the selected lag agrees)"),
  list(rx = "^\\s*pperron\\b", types = NULL,
       why = "pperron: the test statistics differ slightly from Stata's (a different kernel)"),
  list(rx = "^\\s*var\\b", types = NULL,
       why = "var: standard errors, z and confidence intervals differ from Stata's by a degrees-of-freedom factor (the coefficients agree)"),
  list(rx = "^\\s*ttest\\b.*,.*\\bwelch\\b", types = NULL,
       why = "ttest, welch: Stata uses Welch's degrees of freedom; R's t.test uses Satterthwaite's"),
  list(rx = "^\\s*append\\s+using\\s+(\"\"|[^\\s,\"]+)\\s+[^\\s,]", types = NULL,
       why = "append with several files: only the first file is appended")
)

#' A command without its prefixes (quietly, capture, noisily, xi:, by ...:)
#'
#' The rules above that start at the command name must also see a command
#' written as `quietly xtile ...` or `bysort g: egen ...`.
#' @noRd
.s2r_strip_prefixes <- function(txt) {
  rx <- paste0("^\\s*(?:(?:quietly|qui|q|noisily|noi|capture|cap)(?:\\s*:\\s*|\\s+)|xi\\s*:\\s*|",
               "(?:bysort|bys|by)\\s+[^:]+:\\s*)")
  repeat {
    new <- sub(rx, "", txt, perl = TRUE, ignore.case = TRUE)
    if (identical(new, txt)) break
    txt <- new
  }
  txt
}

#' Reasons why the R code for this command is known not to match Stata
#' @noRd
.s2r_inexact_reasons <- function(cmd) {
  ct <- as.character(cmd$command_type %||% "")
  txt <- paste(as.character(cmd$raw %||% ""), collapse = " ")
  txt <- gsub('"[^"]*"', '""', txt)            # text inside quotes is data, not code
  txt <- .s2r_strip_prefixes(txt)
  hit <- vapply(.S2R_INEXACT, function(r) {
    (is.null(r$types) || ct %in% r$types) && grepl(r$rx, txt, perl = TRUE)
  }, logical(1))
  vapply(.S2R_INEXACT[hit], function(r) r$why, character(1))
}

#' Stop on an output file stem that is not a plain file name
#'
#' The stem is joined to the output directory for the .Rmd, .rds and .csv
#' files and written into the report's code. A path separator, a drive, a
#' dot-only name or a control character has no place in it.
#' @noRd
.s2r_check_base_name <- function(base_name) {
  ok <- is.character(base_name) && length(base_name) == 1L && !is.na(base_name) &&
    nzchar(trimws(base_name)) && !grepl("[/\\\\:*?\"<>|`[:cntrl:]]", base_name) &&
    !grepl("^\\.+$", trimws(base_name))
  if (!ok) {
    stop("`base_name` must be a plain file name without a path, drive, wildcard, quote, ",
         "backtick or control character.", call. = FALSE)
  }
  invisible(base_name)
}

#' The R code of a conversion result without comments and blank lines
#' @noRd
.s2r_code_only <- function(res) {
  code <- paste(as.character(res$r_code %||% ""), collapse = "\n")
  lines <- trimws(unlist(strsplit(code, "\r\n|[\r\n]", perl = TRUE)))
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  paste(lines, collapse = "\n")
}

#' One line of source text for the status table
#' @noRd
.s2r_short <- function(x, n = 160L) {
  x <- gsub("[[:space:]]+", " ", trimws(paste(as.character(x %||% ""), collapse = " ")))
  if (nchar(x) > n) paste0(substr(x, 1L, n - 3L), "...") else x
}

#' Was this piece of the command dropped?
#'
#' Converts `variant` (the command without the piece) and compares the code.
#' @return TRUE when the generated code is the same with and without the piece.
#' @noRd
.s2r_piece_dropped <- function(base_code, variant, dta_info) {
  alt <- tryCatch(convert_stata_to_r(variant, dta_info), error = function(e) NULL)
  if (is.null(alt)) return(FALSE)
  identical(base_code, .s2r_code_only(alt))
}

#' Examine one parsed command and what the converter made of it
#'
#' @param cmd A parsed command from parse_single_stata_command().
#' @param res The result of convert_stata_to_r(cmd, dta_info).
#' @param dta_info The state the command was converted with.
#' @return A list of entries, each a list with `key` (empty for the command
#'   itself), `text`, `status` and `detail`; an empty list when the command is
#'   not a directive.
#' @noRd
.s2r_examine_command <- function(cmd, res, dta_info = NULL) {
  ct <- as.character(cmd$command_type %||% "")
  raw <- .s2r_short(cmd$raw)
  at <- as.character(res$analysis_type %||% "")
  code <- .s2r_code_only(res)
  entry <- function(key, text, status, detail = NULL) {
    list(key = key, text = text, status = status, detail = detail)
  }

  failed <- !is.null(res$error) || grepl("^Error:", at)
  if (failed) {
    return(list(entry("", raw, "failed",
                      paste0("the converter stopped with an error on this command: ",
                             .s2r_short(res$error %||% at, 200L)))))
  }
  if (!is.null(cmd$parse_error)) {
    return(list(entry("", raw, "failed",
                      paste0("the command could not be read: ", .s2r_short(cmd$parse_error, 200L)))))
  }
  if (ct == "eststo" &&
      grepl("^eststo\\b[^:]*:\\s*\\S", .s2r_strip_prefixes(gsub('"[^"]*"', '""', raw)), perl = TRUE)) {
    return(list(entry("", raw, "not_converted",
                      "the command after `eststo ...:` is not run: the R code stores the model that was fitted before it")))
  }
  if (isTRUE(res$skip) || (ct %in% .S2R_NO_RESULT_COMMANDS && !nzchar(code))) {
    if (ct %in% .S2R_NO_RESULT_COMMANDS) {
      why <- .s2r_silent_reason(cmd, dta_info)
      return(if (is.null(why)) list() else list(entry("", raw, "not_converted", why)))
    }
    why <- "the converter writes no R code for this command, so it has no effect in this report"
    if (ct %in% .S2R_LOADERS && isTRUE(dta_info$data_state$has_data)) {
      why <- paste0(why, ": the commands after it still work on the data loaded before")
    }
    return(list(entry("", raw, "not_converted", why)))
  }
  if (grepl("^Unsupported:", at)) {
    return(list(entry("", raw, "not_converted",
                      "this Stata command has no R translation in the converter")))
  }
  if (!nzchar(code)) {
    return(list(entry("", raw, "not_converted",
                      "only a comment was written for this command, no R code")))
  }

  out <- list()
  macro_left <- grepl("`[A-Za-z_][A-Za-z0-9_]*'", raw, perl = TRUE) ||
    grepl("\\$\\{?[A-Za-z_][A-Za-z0-9_]*", raw, perl = TRUE)
  todo <- grepl("TODO", paste(as.character(res$r_code), collapse = "\n"), fixed = TRUE)
  # A converter that knowingly writes something else than the command asked for
  # says so in `approximation`; functions and idioms known to differ are added.
  approx <- c(as.character(unlist(res$approximation)), .s2r_inexact_reasons(cmd))
  approx <- unique(approx[!is.na(approx) & nzchar(approx)])
  if (macro_left) {
    out[[1L]] <- entry("", raw, "approximated",
                       "a macro reference in this command was not expanded, so the R code may not do what the command did")
  } else if (todo) {
    out[[1L]] <- entry("", raw, "approximated",
                       "the R code written for this command carries a TODO note and needs to be completed by hand")
  } else if (length(approx) > 0L) {
    out[[1L]] <- entry("", raw, "approximated", .s2r_short(paste(approx, collapse = "; "), 600L))
  } else {
    out[[1L]] <- entry("", raw, "converted")
  }

  add <- function(key, text, dropped, why) {
    out[[length(out) + 1L]] <<- if (dropped) entry(key, text, "not_converted", why) else entry(key, text, "converted")
  }
  of <- paste0("  (in: ", .s2r_short(cmd$raw, 80L), ")")

  if (!is.null(cmd$weight) && nzchar(cmd$weight)) {
    v <- cmd; v$weight <- NULL
    add("weight", paste0(cmd$weight, of), .s2r_piece_dropped(code, v, dta_info),
        "the weight is not applied: the R code computes unweighted results")
  }
  if (!is.null(cmd$if_qualifier) && nzchar(cmd$if_qualifier)) {
    v <- cmd; v$if_qualifier <- NULL
    add("if", paste0("if ", .s2r_short(cmd$if_qualifier, 80L), of), .s2r_piece_dropped(code, v, dta_info),
        "the condition is not applied: the R code uses all rows")
  }
  if (!is.null(cmd$in_qualifier) && nzchar(cmd$in_qualifier)) {
    v <- cmd; v$in_qualifier <- NULL
    add("in", paste0("in ", cmd$in_qualifier, of), .s2r_piece_dropped(code, v, dta_info),
        "the row range is not applied: the R code uses all rows")
  }
  if (length(cmd$by_vars) > 0L) {
    v <- cmd; v$by_vars <- NULL; v$sort_vars <- NULL
    v$prefix <- v$prefix[!grepl("^bysort ", v$prefix)]
    if (length(v$prefix) == 0L) v$prefix <- NULL
    add("by", paste0("by ", paste(cmd$by_vars, collapse = " "), ":", of), .s2r_piece_dropped(code, v, dta_info),
        "the by-groups are not applied: the R code computes one result for all rows together")
  }
  # `bysort g (s):` also sorts the rows within each group. That matters for a
  # lag, a running value, _n, first/last; it is examined on its own there.
  if (length(cmd$sort_vars) > 0L &&
      (grepl("\\b_n\\b|[A-Za-z0-9_]\\[|\\bsum\\s*\\(|\\b(first|last|firstnm|lastnm|seq|tag)\\b", raw, perl = TRUE) ||
       ct %in% c("duplicates"))) {
    v <- cmd; v$sort_vars <- NULL
    add("sort", paste0("sort order (", paste(cmd$sort_vars, collapse = " "), ") within the by-groups", of),
        .s2r_piece_dropped(code, v, dta_info),
        "the rows are not sorted within the groups: the R code computes in the order the rows happen to have")
  }

  opts <- cmd$options
  opt_names <- setdiff(names(opts), c("", .S2R_NO_RESULT_OPTIONS))
  if (length(opt_names) > 0L) {
    if (ct %in% .S2R_GRAPH_COMMANDS) {
      out[[length(out) + 1L]] <- entry("options", paste0(", ", .s2r_short(cmd$options_str, 80L), of),
                                       "not_converted", "graph options were not examined by the converter")
    } else {
      # Variables can depend on options (absorb(), cluster()); extract them again
      # for the variant, unless the body was rewritten after parsing.
      reextract <- identical(tryCatch(extract_variables(ct, cmd$body, opts), error = function(e) NULL),
                             cmd$variables)
      for (nm in unique(opt_names)) {
        v <- cmd
        v$options[names(v$options) == nm] <- NULL
        if (reextract) {
          v$variables <- tryCatch(extract_variables(ct, v$body, v$options), error = function(e) cmd$variables)
        }
        val <- opts[[nm]]
        text <- if (is.character(val)) paste0(nm, "(", .s2r_short(val, 60L), ")") else nm
        dropped <- .s2r_piece_dropped(code, v, dta_info)
        if (dropped && nm %in% .S2R_OPTION_IS_DEFAULT[[ct]] &&
            (nm != "ll" || identical(trimws(paste(as.character(val), collapse = " ")), "0"))) {
          dropped <- FALSE
        }
        add(paste0("opt.", nm), paste0("option ", text, of), dropped,
            "this option is not applied: the R code is the same with and without it")
      }
    }
  }
  out
}

#' Does the report run these commands (none of them a data file) in source order?
#'
#' `set obs` starts or extends a dataset, so what comes before and after it must
#' not be swapped. Used by generate_rmd() and by the note below.
#' @noRd
.s2r_keeps_order <- function(types) any(types == "set obs")

#' Enter a changed order of commands
#'
#' The report runs every data command that comes before the first `use` (all
#' of them when the .do file loads no data file) ahead of every analysis. An
#' analysis that precedes such a command in the .do file then sees data the
#' command has already changed, and `eststo` stores a model before it is
#' fitted. That is entered as approximated.
#' @noRd
.s2r_note_reordered <- function(ledger, converted) {
  if (length(converted) < 2L) return(ledger)
  ord <- order(vapply(converted, function(x) as.integer(x$order %||% NA_integer_)[1L], integer(1)), na.last = TRUE)
  cv <- converted[ord]
  ct <- vapply(cv, function(x) paste(as.character(x$stata_command %||% ""), collapse = " "), character(1))
  skipped <- vapply(cv, function(x) isTRUE(x$skip), logical(1))   # a loader without R code starts nothing
  first_use <- which(ct %in% c("use", "sysuse", "webuse") & !skipped)
  n_pre <- if (length(first_use) == 0L) length(cv) else first_use[1L] - 1L
  if (n_pre < 2L || .s2r_keeps_order(ct[seq_len(n_pre)])) return(ledger)
  pre <- cv[seq_len(n_pre)]; pre_ct <- ct[seq_len(n_pre)]
  is_tr <- vapply(pre, function(x) isTRUE(x$is_transformation), logical(1))
  has_code <- vapply(pre, function(x) nzchar(.s2r_code_only(x)), logical(1))
  at <- vapply(pre, function(x) trimws(paste(as.character(x$analysis_type %||% ""), collapse = " ")), character(1))
  analysis <- !is_tr & has_code & !grepl("^(Unsupported:|Error:)", at) & !(at %in% c("Data Loading", "Store Estimates"))
  moved <- is_tr & has_code & !grepl("^label", pre_ct) & !(pre_ct %in% c("cd", "local", "global"))
  if (!any(analysis) || !any(moved)) return(ledger)
  late <- which(moved & seq_len(n_pre) > which(analysis)[1L])
  if (length(late) == 0L) return(ledger)
  first_text <- tryCatch(pre[[late[1L]]]$directives[[1L]]$text, error = function(e) NULL) %||% pre_ct[late[1L]]
  ledger_register(ledger, "order", "order of the commands in the .do file")
  ledger_resolve(ledger, "order", "approximated", detail = .s2r_short(paste0(
    "no data file is loaded in the .do file before these commands, so the report runs every data command ahead of ",
    "every analysis: ", length(late), " data command(s) that follow an analysis in the .do file (first: ",
    .s2r_short(first_text, 80L), ") run before it, and that analysis sees data they have already changed"), 500L))
  ledger
}

#' Build the conversion ledger from converted commands
#'
#' @title Conversion ledger of a .do file
#' @description Enters every directive that [convert_all_commands()] examined
#'   into a ledger: the command itself, and each weight, `if`, `in`, by-prefix
#'   and option on it. Source lines are not known to the parser (macros are
#'   expanded before commands are split), so the `line` of every entry is `NA`.
#'
#' @param converted The list returned by [convert_all_commands()].
#' @param notes Optional list of data-resolution notes (each with `level` and
#'   `message`), as produced by the web worker. A note of level `"error"` (a
#'   data file that was not found) is entered as a failed directive. A note of
#'   level `"warning"` (the file was found under another path) and the note for
#'   a bundled textbook dataset used in place of a file that was not uploaded
#'   are entered as approximated: a substituted data file is not a quiet
#'   default.
#' @return A ledger for [conversion_result()] and [generate_status_section()].
#' @export
#' @examples
#' cmd <- parse_single_stata_command("regress y x [aw=w]")
#' led <- build_conversion_ledger(convert_all_commands(list(cmd)))
#' conversion_result(led)$status
build_conversion_ledger <- function(converted, notes = list()) {
  led <- new_ledger("stata2rmarkdown")
  for (res in converted) {
    i <- res$order %||% (length(led$ids) + 1L)
    for (e in res$directives %||% list(list(key = "", text = .s2r_short(res$analysis_type), status = NULL))) {
      id <- if (nzchar(e$key)) paste0("c", i, ".", e$key) else paste0("c", i)
      if (id %in% led$ids) id <- paste0(id, ".", length(led$ids) + 1L)
      ledger_register(led, id, e$text)
      if (!is.null(e$status)) ledger_resolve(led, id, e$status, detail = e$detail)
    }
  }
  .s2r_note_reordered(led, converted)
  k <- 0L
  for (n in notes) {
    lvl <- tolower(paste(as.character(if (is.list(n)) (n$level %||% "info") else "info"), collapse = " "))
    msg <- paste(as.character(if (is.list(n)) (n$message %||% "") else n), collapse = " ")
    status <- if (lvl == "error") {
      "failed"
    } else if (lvl %in% c("warning", "warn") || grepl("bundled textbook library", msg, fixed = TRUE)) {
      "approximated"
    } else {
      next
    }
    k <- k + 1L
    id <- paste0("data", k)
    ledger_register(led, id, "data file named in the .do file")
    ledger_resolve(led, id, status, detail = .s2r_short(msg, 300L))
  }
  led
}

#' Derive the result of a conversion from the ledger and the rendered report
#'
#' @title Conversion outcome
#' @description Reads the knit-status marker of the rendered report with
#'   [read_status_marker()] and passes the counts to [conversion_result()]. A
#'   report that was not rendered gives `"unrendered"`. A report that failed to
#'   render, or that carries no readable marker (rendering stopped before the
#'   last chunk, for example because a data file could not be loaded), gives
#'   `"failed"`: a missing count is not a count of zero.
#'
#' @param ledger A ledger from [build_conversion_ledger()].
#' @param html_path Path of the rendered HTML report, or `NULL` when rendering
#'   failed or was not attempted.
#' @param render_attempted `TRUE` (default) when rendering was attempted.
#' @return A result from [conversion_result()], with one more element,
#'   `render_problem`: `NA` or the reason the report could not be counted.
#' @export
#' @examples
#' led <- build_conversion_ledger(convert_all_commands(list(
#'   parse_single_stata_command("summarize y"))))
#' conversion_outcome(led, render_attempted = FALSE)$status
conversion_outcome <- function(ledger, html_path = NULL, render_attempted = TRUE) {
  problem <- NA_character_
  if (!isTRUE(render_attempted)) {
    res <- conversion_result(ledger)
  } else if (is.null(html_path) || length(html_path) != 1L || !file.exists(html_path)) {
    problem <- "the report could not be rendered"
    res <- conversion_result(ledger, rendered = FALSE)
  } else {
    mk <- tryCatch(read_status_marker(html_path), error = function(e) e)
    if (inherits(mk, "error")) {
      problem <- conditionMessage(mk)
      res <- conversion_result(ledger, rendered = FALSE)
    } else {
      res <- conversion_result(ledger, rendered = TRUE, chunk_errors = mk$chunk_errors,
                               knit_notes = mk$notes)
    }
  }
  res$render_problem <- problem
  res
}
