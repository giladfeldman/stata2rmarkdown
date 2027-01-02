# stata_converter.R
# Master dispatcher for Stata -> R translation
# Maps to fixest + modelsummary + tidyverse ecosystem (not jmv)

# ==============================================================================
# MAIN DISPATCHER
# ==============================================================================

#' Convert all parsed Stata commands to R code
#'
#' Iterates over a list of parsed Stata commands and converts each one to
#' equivalent R code using the fixest + modelsummary + tidyverse ecosystem.
#'
#' @param parsed_commands List of parsed commands from \code{\link{parse_do}}.
#' @param dta_info Data info from \code{\link{parse_dta}} (can be \code{NULL}).
#' @return A list of conversion results, each containing \code{r_code},
#'   \code{packages}, \code{analysis_type}, \code{is_transformation} and
#'   \code{directives}: what became of the command and of each weight,
#'   \code{if}, \code{in}, by-prefix and option on it (see
#'   \code{\link{build_conversion_ledger}}).
#' @examples
#' \dontrun{
#' parsed <- parse_do("analysis.do")
#' converted <- convert_all_commands(parsed)
#' converted[[1]]$r_code
#' converted[[1]]$analysis_type
#' }
#' @export
convert_all_commands <- function(parsed_commands, dta_info = NULL) {
  results <- list()
  # Track stored estimation results for eststo/esttab
  model_store <- list()

  # Track running state passed through dta_info to converters that need it.
  # Currently used for:
  #   xtset_state$panel_var / $time_var — bound by `xtset` so that subsequent
  #     `xtreg` calls can emit the actual column name in the formula instead of
  #     a literal `panel_var` token (Q2a fix).
  state_dta_info <- if (is.list(dta_info)) dta_info else list()
  state_dta_info$xtset_state <- NULL
  given <- !is.null(state_dta_info[["data"]])   # `$data` would also match `data_state`
  types <- vapply(parsed_commands, function(x) as.character(x$command_type %||% ""), character(1))

  data_flags <- .s2r_data_flags(parsed_commands, types)   # once: reading every command for each command is quadratic
  saved <- list(r = list(names = character(0), by = NULL), model = list(stata = 0L, r = 0L, by = NULL, stored = list()))
  xtset_kept <- NULL                                      # the binding at the last `preserve`
  xtset_seen <- FALSE

  for (i in seq_along(parsed_commands)) {
    cmd <- parsed_commands[[i]]
    state_dta_info$data_state <- .s2r_data_state(data_flags, i, given = given)
    result <- convert_stata_to_r(cmd, state_dta_info)
    result$order <- i
    result$stata_command <- cmd$command_type
    # What became of this command and of every qualifier and option on it.
    # Examined with the state the command itself was converted with.
    result$directives <- tryCatch(
      .s2r_examine_command(cmd, result, state_dta_info),
      error = function(e) {
        list(list(key = "", text = .s2r_short(cmd$raw), status = "failed",
                  detail = paste0("the converter could not check what it did with this command: ",
                                  conditionMessage(e))))
      }
    )
    # R1a: only override is_transformation if the converter didn't already set
    # it. eststo/esttab and similar housekeeping commands set it themselves and
    # need to be preserved in the per-scope rendering pipeline.
    if (is.null(result$is_transformation)) {
      result$is_transformation <- cmd$command_type %in% DATA_COMMANDS
    }

    # A value in r() or e(), or a fitted model, that the R code does not have at
    # this point is reported; the command never gets an older one.
    saved$no_panel <- xtset_seen && is.null(state_dta_info$xtset_state)
    result$fits_model <- .s2r_effect(cmd$raw, saved$version, saved$programs)[["e"]]
    result <- .s2r_guard_saved(cmd, result, saved)
    saved <- .s2r_update_saved(cmd, result, saved, i)

    # Update running state from xtset / tsset so downstream xtreg sees the binding.
    if (identical(cmd$command_type, "xtset") || identical(cmd$command_type, "tsset")) {
      vars <- cmd$variables$all
      pvar <- if (length(vars) > 0) vars[1] else NULL
      tvar <- if (length(vars) > 1) vars[2] else NULL
      if (!is.null(pvar)) {
        state_dta_info$xtset_state <- list(panel_var = pvar, time_var = tvar)
        xtset_seen <- TRUE
      } else if ("clear" %in% names(cmd$options)) {
        state_dta_info$xtset_state <- NULL
      }
    }

    # `use`/`sysuse`/`webuse` REPLACE the working dataset. The xtset binding
    # belongs to the previous dataset and must not bleed into the next scope.
    if (cmd$command_type %in% c("use", "sysuse", "webuse") || data_flags$empties[i]) {
      state_dta_info$xtset_state <- NULL
    }
    # The binding is part of the data: `restore` brings the preserved one back.
    if (identical(cmd$command_type, "preserve")) xtset_kept <- state_dta_info$xtset_state
    if (identical(cmd$command_type, "restore") && !.s2r_restore_not(cmd)) state_dta_info$xtset_state <- xtset_kept

    results[[i]] <- result
  }

  # Remove NULL / skip results
  results <- results[!vapply(results, is.null, logical(1))]
  results
}

# ------------------------------------------------------------------------------
# Saved results: r(), e() and the last fitted model
# ------------------------------------------------------------------------------

# The r() values the R code saves, by command.
.S2R_SAVES_R <- list(summarize = c("N", "mean", "sd", "Var", "min", "max", "sum"), count_cmd = "N")

# What a command does to r() and e() in Stata. Each command named here was run
# in Stata 19 after `regress` and `summarize`, and r() and e() were compared
# before and after. `eststo`, `esttab`, `estout`, `estadd`, `fre`, `unique`,
# `distinct`, `winsor2`, `whitetst`, `carryforward` and `regsave` were not run:
# their source declares no estimation command; for r() only `eststo` is trusted.
# A command that is not named counts as replacing both.
.S2R_KEEPS_R <- c(
  "about", "aorder", "args", "assert", "bsample", "capture", "char", "clonevar", "cls", "compress", "confirm",
  "constraint", "contract", "copy", "creturn", "cross", "cumul", "cd", "decode", "dir", "display", "encode", "erase",
  "ereturn", "error", "eststo", "exit", "expand", "expandcl", "export", "file", "fillin", "format", "generate",
  "gettoken", "global", "gsort", "infile", "infix", "insheet", "list", "local", "ls", "macro", "mark", "markout",
  "marksample", "mata", "mkdir", "more", "move", "noisily", "note", "notes", "odbc", "order", "outfile", "outsheet",
  "pause", "post", "postclose", "postfile", "predict", "preserve", "program", "putdocx", "putexcel", "putpdf", "pwd",
  "quietly", "range", "rename", "replace", "restore", "return", "rm", "save", "saveold", "scalar", "set", "sleep",
  "sort", "sreturn", "stack", "svmat", "sysdir", "tabdisp", "tempfile", "tempname", "tempvar", "timer", "tokenize",
  "translate", "translator", "type", "unab", "use", "version", "which"
)
# These replace r() but leave e(), and with it the fitted model.
.S2R_KEEPS_E <- c(
  .S2R_KEEPS_R, "ac", "adopath", "alpha", "append", "assertnested", "avplots", "bitest", "cc", "cci", "centile", "cf",
  "checksum", "ci", "cii", "cluster", "cmdlog", "codebook", "coefplot", "collapse", "compare", "contrast", "corr2data",
  "correlate", "corrgram", "count", "cs", "csi", "cusum", "datasignature", "describe", "destring", "dfuller", "distinct",
  "dotplot", "drawnorm", "drop", "ds", "duplicates", "dydx", "egen", "esize", "estadd", "estat", "estout", "esttab",
  "filefilter", "findfile", "frame", "frames", "fre", "fvset", "graph", "histogram", "hotelling", "icd10", "import",
  "impute", "insobs", "inspect", "integ", "ipolate", "irf", "isid", "joinby", "kdensity", "keep", "ksmirnov", "ktau",
  "kwallis", "label", "ladder", "levelsof", "lincom", "line", "log", "loneway", "lookfor", "lowess", "lrtest", "margins",
  "marginsplot", "matrix", "median", "memory", "merge", "mkmat", "mkspline", "mvdecode", "mvencode", "mvtest", "nlcom",
  "numlabel", "numlist", "oneway", "orthog", "outreg2", "pac", "pctile", "_pctile", "pnorm", "power", "pperron",
  "prtest", "pwcompare", "pwcorr", "qnorm", "quantile", "query", "ranksum", "recast", "recode", "regsave", "reshape",
  "rvfplot", "sample", "scatter", "sdtest", "sdtesti", "separate", "signrank", "signtest", "sktest", "snapshot",
  "spearman", "split", "stem", "stset", "summarize", "svyset", "swilk", "symplot", "sysuse", "tab1", "tab2", "tabi",
  "table", "tabstat", "tabulate", "test", "testnl", "testparm", "tostring", "tsappend", "tsfill", "tsfilter", "tsline",
  "tsreport", "tsset", "tssmooth", "ttest", "ttesti", "twoway", "unique", "unzipfile", "varsoc", "vif", "webuse", "whitetst",
  "winsor", "winsor2", "wntestq", "xi", "xtdescribe", "xtile", "xtset", "xtsum", "xttab", "zipfile", "carryforward"
)

# Shortest abbreviation Stata accepts (`unabcmd` in Stata 19; the last two
# lines: names Stata also knows by a short form of its own).
.S2R_ABBREV <- c(
  assert = "as", capture = "cap", confirm = "conf", constraint = "cons", correlate = "cor", count = "cou",
  creturn = "cret", decode = "dec", display = "di", encode = "en", ereturn = "eret", error = "err", exit = "e",
  format = "form", generate = "g", global = "gl", infile = "inf", insheet = "insh", inspect = "ins", list = "l",
  local = "loc", macro = "ma", matrix = "mat", move = "mov", noisily = "n", oneway = "on", outfile = "ou",
  outsheet = "outs", program = "pr", query = "q", quietly = "qui", return = "ret", save = "sa", scalar = "sca",
  set = "se", sort = "so", sreturn = "sret", summarize = "su", tabulate = "ta", tempfile = "tempfil",
  tokenize = "token", translate = "trans", type = "ty", use = "u", version = "vers", which = "whic",
  describe = "d", estimates = "est", graph = "gr", histogram = "hist", label = "la", rename = "ren", twoway = "tw"
)
# The same for estimation commands that can be abbreviated.
.S2R_ABBREV_E <- c(regress = "reg", logit = "logi", probit = "prob", ologit = "olo", oprobit = "opr", mlogit = "mlog",
                   tobit = "tob", cnreg = "cnr", proportion = "prop")

#' The full name of a Stata command word
#' @noRd
.s2r_full_command <- function(w) {
  if (w %in% .S2R_KEEPS_E || w %in% names(.S2R_ABBREV) || w %in% names(.S2R_ABBREV_E)) return(w)
  all <- c(.S2R_ABBREV, .S2R_ABBREV_E)
  hit <- startsWith(names(all), w) & startsWith(w, unname(all))
  if (any(hit)) names(all)[hit][1L] else w
}

#' Does this text replace r() and e() in Stata?
#'
#' `txt` is one command, or a block whose lines are examined one by one. What is
#' not known counts as replacing both.
#' @param version The version the .do file has set, or NULL.
#' @param programs What each program defined in the .do file replaces, by name.
#' @return c(r = , e = ), both logical.
#' @noRd
.s2r_effect <- function(txt, version = NULL, programs = list()) {
  none <- c(r = FALSE, e = FALSE); both <- c(r = TRUE, e = TRUE)
  txt <- trimws(gsub('"[^"\n]*"', '""', paste(as.character(txt), collapse = "\n")))
  if (!nzchar(txt) || grepl("^(\\*|//(?! TODO \\[STATA MACRO\\]))", txt, perl = TRUE)) return(none)
  if (startsWith(txt, "//")) {   # a loop the macro expander took out; it says what was in it
    return(c(r = grepl("saves results in r()", txt, fixed = TRUE), e = grepl("fits a model", txt, fixed = TRUE)))
  }
  if (grepl("^(program|mata)\\b", txt, ignore.case = TRUE)) return(none)   # defined, not run
  if (grepl("[{}]", txt) && !grepl("^[^{\n]*\\$\\{", txt)) {
    # the line that opens a block runs nothing itself; `if x command` on one line does
    txt <- gsub("(?m)^[ \t}]*(?:(?:qui|quietly|cap|capture|noi|noisily)\\s+)*(foreach|forv[a-z]*|while|if|else)\\b[^\n{]*\\{", "{", txt, perl = TRUE)
    body <- unlist(strsplit(gsub("[{}]", "\n", txt), "\n", fixed = TRUE))
    body <- trimws(body)
    body <- body[nzchar(body) & !grepl("^((qui|quietly|cap|capture|noi|noisily|q|n)\\s*)+$", body)]
    out <- none
    for (b in body) out <- out | .s2r_effect(b, version, programs)
    return(out)
  }
  txt <- .s2r_strip_prefixes(txt)
  v <- regmatches(txt, regexec("^vers[a-z]*\\s+([0-9.]+)\\s*(?:,[^:]*)?:\\s*(.+)$", txt, perl = TRUE))[[1]]
  if (length(v) == 3L) return(.s2r_effect(v[3], v[2], programs))
  if (grepl("^(if|else)\\b", txt)) {   # `if condition command`: where the command starts is not known
    w <- vapply(regmatches(txt, gregexpr("[A-Za-z_][A-Za-z0-9_]*", txt))[[1]], .s2r_full_command, "")
    own <- any(vapply(programs[intersect(w, names(programs))], `[[`, NA, "e"))
    return(c(r = TRUE, e = own || any(w %in% .S2R_ESTIMATORS) || !any(w[-1L] %in% c(.S2R_KEEPS_E, names(programs)))))
  }
  own <- programs[[sub("^([A-Za-z_][A-Za-z0-9_]*).*$", "\\1", txt), exact = TRUE]]
  if (!is.null(own)) return(own)
  word <- .s2r_full_command(tolower(sub("^([A-Za-z_][A-Za-z0-9_]*).*$", "\\1", txt)))
  rest <- trimws(sub("^[A-Za-z_][A-Za-z0-9_]*", "", txt))
  has <- function(rx) grepl(rx, rest, perl = TRUE)
  if (!word %in% c("eststo", "estimates") && grepl("^[^(\"]*:", rest) &&
      word %in% c("frame", "xi")) return(both)
  switch(word,
    clear = if (has("^(all|\\*|matrix|results)")) both else none,
    drop = , keep = c(r = !.s2r_old_drop(version), e = FALSE),
    label = c(r = !has("^(var[a-z]*|da[a-z]*|de[a-z]*|val[a-z]*|drop|save|copy)\\b"), e = FALSE),
    matrix = c(r = has("^(accum|vecaccum|glsaccum|opaccum)\\b"), e = FALSE),
    graph = c(r = !has("^(export|ex[a-z]*|close|drop|rename|set|query)\\b"), e = FALSE),
    frame = c(r = !has("^(create|change|put)\\b"), e = FALSE),
    estimates = c(r = !has("^(sto[a-z]*|save|use|notes?|title|query)\\b"), e = has("^(use|res[a-z]*)\\b")),
    eststo = if (has("^[^:]*:\\s*\\S")) both else none,
    ereturn = c(r = has("^di"), e = has("^(clear|post|repost)\\b")),
    margins = , nlcom = c(r = TRUE, e = has(",.*\\bpost\\b")),
    c(r = !word %in% .S2R_KEEPS_R, e = !word %in% .S2R_KEEPS_E)
  )
}

#' The name and the commands of a program defined in the .do file, or NULL
#' @noRd
.s2r_program <- function(raw) {
  lines <- trimws(unlist(strsplit(as.character(raw), "\n", fixed = TRUE)))
  rx <- "^(?:(?:cap[a-z]*|qui[a-z]*)\\s+)*pr[a-z]*\\s+(?:de[a-z]*\\s+)?([A-Za-z_][A-Za-z0-9_]*)\\s*(,.*)?$"
  if (length(lines) < 2L || !grepl(rx, lines[1], perl = TRUE)) return(NULL)
  list(name = sub(rx, "\\1", lines[1], perl = TRUE), rclass = grepl(",.*\\brcl", lines[1]),
       body = lines[-1L][!grepl("^end\\s*$", lines[-1L])])
}

#' `drop` and `keep` leave r() alone below version 15.1 (help version, in Stata)
#' @noRd
.s2r_old_drop <- function(version) {
  !is.null(version) && !is.na(v <- numeric_version(version, strict = FALSE)) && v < "15.1"
}

# Estimation commands. Only used where a word can be something else, such as a
# variable: a command that is not known counts as an estimation command.
.S2R_ESTIMATORS <- c(
  names(.S2R_ABBREV_E), "reghdfe", "areg", "xtreg", "ivregress", "ivreg", "ivreg2", "xtivreg", "xtivreg2", "logistic",
  "poisson", "nbreg", "mixed", "xtmixed", "melogit", "meprobit", "csdid", "var", "mmoulton", "anova", "manova", "heckman",
  "heckprobit", "qreg", "rreg", "newey", "prais", "glm", "sureg", "reg3", "truncreg", "intreg", "clogit", "zip", "zinb",
  "xtlogit", "xtprobit", "xtpoisson", "xtnbreg", "xtgls", "xtabond", "xtabond2", "gmm", "nl", "ml", "sem", "gsem",
  "stcox", "streg", "arima", "arch", "teffects", "didregress", "xtdidregress", "bootstrap", "svy", "binscatter"
)

#' The saved values a command reads that the R code does not have
#'
#' @return The texts as in the .do file (`r(mean)`, `e(sample)`, `_b[x]`, or
#'   "the fitted model"), with the reason in attribute `why`; empty when nothing
#'   is missing.
#' @noRd
.s2r_missing_saved <- function(cmd, result, saved) {
  code <- .s2r_code_only(result)
  if (isTRUE(result$skip) || !nzchar(code)) return(character(0))
  short <- function(x) paste0("`", .s2r_short(x, 60L), "`")
  raw <- gsub('"[^"]*"', '""', paste(as.character(cmd$raw %||% ""), collapse = " "))
  used <- unique(regmatches(raw, gregexpr("(?<![A-Za-z0-9_.])r\\(\\s*[A-Za-z_][A-Za-z0-9_]*\\s*\\)", raw, perl = TRUE))[[1]])
  r_name <- gsub("^r\\(\\s*|\\s*\\)$", "", used)
  in_code <- vapply(r_name, function(n) grepl(paste0("\\.r_", n, "\\b"), code, perl = TRUE), logical(1))
  gone <- used[in_code & !r_name %in% saved$r$names]
  if (length(gone) > 0L) {
    return(structure(gone, why = if (is.null(saved$r$by)) "no command before this one saves it" else
      paste0(short(saved$r$by), " ended the saved results before this command, and the report has no such value from it",
             if (isTRUE(saved$r$drop)) " (from version 15.1 on, `drop` and `keep` replace r() in Stata)")))
  }
  bare <- gsub("\"[^\"\\n]*\"", '""', code, perl = TRUE)
  e_rx <- "(?<![A-Za-z0-9_.])e\\(\\s*[A-Za-z_][A-Za-z0-9_]*\\s*\\)"
  b_rx <- "(?<![A-Za-z0-9_.])_(b|se|coef)\\s*\\[[^\\]]*\\]"   # also inside a hypothesis text such as "_b[x] = 1"
  if (grepl(e_rx, bare, perl = TRUE) || grepl(b_rx, code, perl = TRUE)) {
    est <- unique(regmatches(raw, gregexpr(paste0(e_rx, "|", b_rx), raw, perl = TRUE))[[1]])
    if (length(est) > 0L) return(structure(est, why = "the report does not save estimation results for use in a later command"))
  }
  if (isTRUE(saved$no_panel) && !cmd$command_type %in% c("xtset", "tsset") &&
      grepl("(?<![A-Za-z0-9_.$])(panel_var|time_var)(?![A-Za-z0-9_.])", bare, perl = TRUE)) {
    return(structure("the panel setting", why = "the data it was made for are no longer in use"))
  }
  if (saved$model$stata != saved$model$r && !grepl("(^|\n)\\s*model\\s*<-", code) &&
      grepl("(?<![A-Za-z0-9_.$])model(?!\\s*=)(?![A-Za-z0-9_.])", bare, perl = TRUE)) {
    return(structure("the fitted model", why = paste0("the last command that sets it in Stata, ", short(saved$model$by),
                                                     ", did not set it in the R code")))
  }
  character(0)
}

#' Put a stop in place of code that would read an older or a foreign value
#' @noRd
.s2r_guard_saved <- function(cmd, result, saved) {
  gone <- .s2r_missing_saved(cmd, result, saved)
  behind <- identical(cmd$command_type, "eststo") && .s2r_effect(cmd$raw)[["e"]]   # `eststo name: command`
  if (length(gone) == 0L && !behind) return(result)
  if (length(gone) == 0L) gone <- structure("the fitted model", why = "the command after `eststo ...:` is not run")
  msg <- paste0(paste(as.character(gone), collapse = ", "), " is not available: ", attr(gone, "why"))
  result$r_code <- paste0("stop(", esc_r_string(msg), ", call. = FALSE)")
  if (!behind) {
    changes <- cmd$command_type %in% DATA_COMMANDS
    result$directives <- list(list(key = "", text = .s2r_short(cmd$raw), status = "not_converted",
                                   detail = paste0("this command is not run", if (changes)
                                     ", so the commands after it work on data it has not changed", ": ", msg)))
  }
  result
}

#' What r() and the fitted model are after a command
#' @noRd
.s2r_update_saved <- function(cmd, result, saved, i) {
  ct <- as.character(cmd$command_type %||% "")
  raw <- paste(as.character(cmd$raw %||% ""), collapse = " ")
  txt <- .s2r_short(.s2r_strip_prefixes(raw))
  code <- .s2r_code_only(result)
  effect <- .s2r_effect(cmd$raw, saved$version, saved$programs)
  prog <- .s2r_program(cmd$raw)
  if (!is.null(prog)) {
    body <- .s2r_effect(c("{", prog$body, "}"), saved$version, saved$programs)
    saved$programs[[prog$name]] <- c(r = prog$rclass || body[["r"]], e = body[["e"]])
  }
  set_version <- regmatches(txt, regexec("^vers[a-z]*\\s+([0-9.]+)\\s*$", txt))[[1]]
  if (length(set_version) == 2L) saved$version <- set_version[2]
  if (ct %in% names(.S2R_SAVES_R)) {
    has <- if (length(cmd$by_vars) > 0L) character(0) else .S2R_SAVES_R[[ct]]
    if (grepl(",.*\\bmeanonly\\b", txt)) has <- setdiff(has, c("sd", "Var"))
    has <- has[vapply(has, function(n) grepl(paste0("(?m)^[^\"]*\\.r_", n, "\\s*<-"), code, perl = TRUE), logical(1))]
    saved$r <- list(names = has, by = cmd$raw)
  } else if (effect[["r"]]) {
    saved$r <- list(names = character(0), by = cmd$raw, drop = ct %in% c("drop", "keep"))
  }
  # `stata` and `r` are the numbers of the commands that fitted the model Stata
  # and the R code have now; they agree while the R code follows.
  m <- saved$model
  rx <- "^(eststo|est(?:i[a-z]*)?\\s+(?:sto[a-z]*|res[a-z]*))\\s+([A-Za-z_][A-Za-z0-9_]*)\\s*(,.*)?$"
  name <- sub(rx, "\\2", txt, perl = TRUE)
  named <- grepl(rx, txt, perl = TRUE)
  if (grepl("(^|\n)\\s*model\\s*<-", code)) {
    m$stata <- m$r <- i; m$by <- cmd$raw
  } else if (named && grepl("^est(i[a-z]*)?\\s+res", txt)) {
    m$stata <- m$stored[[name]] %||% -i; m$by <- cmd$raw
  } else if (named && !name %in% "clear") {
    m$stored[[name]] <- m$stata
  } else if (effect[["e"]]) {
    m$stata <- i; m$by <- cmd$raw
  }
  saved$model <- m
  saved
}

#' `restore, not` gives up the preserved copy and leaves the data alone
#' @noRd
.s2r_restore_not <- function(cmd) "not" %in% tolower(names(cmd$options %||% list()))

#' Convert a single Stata command to R code
#'
#' Dispatches a parsed Stata command to the appropriate converter function
#' and returns the generated R code along with metadata.
#'
#' @param parsed_command A parsed command object from \code{\link{parse_do}}.
#' @param dta_info Data info from \code{\link{parse_dta}} (can be \code{NULL}).
#' @return A list with \code{r_code}, \code{packages}, \code{analysis_type}, etc.
#' @examples
#' cmd <- parse_single_stata_command("regress y x1 x2, robust")
#' result <- convert_stata_to_r(cmd)
#' cat(result$r_code)
#' result$analysis_type
#' @export
convert_stata_to_r <- function(parsed_command, dta_info = NULL) {
  cmd_type <- parsed_command$command_type

  # Handle Mata code blocks (identified as UNKNOWN with brace-delimited body)
  if (cmd_type == "UNKNOWN" && grepl("^\\{", trimws(parsed_command$raw))) {
    return(convert_mata(parsed_command, dta_info))
  }

  # Handle program define...end blocks (captured as single command by parser)
  if (grepl("^program\\s", trimws(parsed_command$raw), ignore.case = TRUE)) {
    return(convert_program_block(parsed_command, dta_info))
  }

  # Handle mata...end blocks
  if (grepl("^mata", trimws(parsed_command$raw), ignore.case = TRUE)) {
    return(convert_mata(parsed_command, dta_info))
  }

  # Handle forval (abbreviated forvalues) that didn't get expanded by macro expander
  if (cmd_type == "forval") {
    return(convert_forvalues_block(parsed_command, dta_info))
  }

  # `display` / `di` of a NUMERIC expression is a real result in Stata (e.g.
  # `display rc_black / rc_white` -> the PR ratio 1.3253663 in round-3 CSI), so
  # it must produce output rather than being silently skipped as a message. Only
  # a pure-string / formatted-text `display` ("..."/`as text`) is a message; keep
  # skipping those (handled by the SKIP_COMMANDS branch below since they carry no
  # bare numeric expression).
  if (cmd_type == "display") {
    disp <- convert_display(parsed_command, dta_info)
    if (!is.null(disp)) return(disp)
  }

  # Silently skip metadata/setup commands
  if (cmd_type %in% SKIP_COMMANDS) {
    return(list(
      r_code = paste0("# ", toupper(cmd_type), " (metadata/setup command - skipped)"),
      packages = character(),
      analysis_type = cmd_type,
      is_transformation = FALSE,
      skip = TRUE
    ))
  }

  # Get appropriate converter function
  converter <- switch(cmd_type,
    # --- Data loading ---
    "use"            = convert_use,
    "sysuse"         = convert_sysuse,
    "webuse"         = convert_webuse,

    # --- Data manipulation ---
    "gen"            = convert_gen,
    "replace"        = convert_replace,
    "drop"           = convert_drop,
    "keep"           = convert_keep,
    "rename"         = convert_rename,
    "sort"           = convert_sort,
    "gsort"          = convert_gsort,
    "recode"         = convert_recode,
    "egen"           = convert_egen,
    "encode"         = convert_encode,
    "decode"         = convert_decode,
    "destring"       = convert_destring,
    "tostring"       = convert_tostring,
    "split"          = convert_split,
    "merge"          = convert_merge,
    "append"         = convert_append,
    "collapse"       = convert_collapse,
    "reshape"        = convert_reshape,
    "preserve"       = convert_preserve,
    "restore"        = convert_restore,
    "duplicates"     = convert_duplicates,
    "clonevar"       = convert_clonevar,
    "xtile"          = convert_xtile,
    "count_cmd"      = convert_count_cmd,
    "contract"       = convert_contract,
    "expand"         = convert_expand,
    "set obs"        = convert_set_obs,
    "xtset"          = convert_xtset,
    "tsset"          = convert_tsset,

    # --- Labels ---
    "label variable" = convert_label_variable,
    "label values"   = convert_label_values,
    "label define"   = convert_label_define,
    "label"          = convert_label_generic,

    # --- Analysis: Regression ---
    "regress"        = convert_regress,
    "reghdfe"        = convert_reghdfe,
    "areg"           = convert_areg,
    "xtreg"          = convert_xtreg,
    "ivregress"      = convert_ivregress,
    "ivreg2"         = convert_ivreg2,

    # --- Analysis: Binary/Multinomial ---
    "logit"          = convert_logit,
    "probit"         = convert_probit,
    "logistic"       = convert_logistic_cmd,
    "ologit"         = convert_ologit,
    "oprobit"        = convert_oprobit,
    "mlogit"         = convert_mlogit,

    # --- Analysis: Other models ---
    "tobit"          = convert_tobit,
    "poisson"        = convert_poisson,
    "nbreg"          = convert_nbreg,
    "mixed"          = convert_mixed,
    "melogit"        = convert_melogit,
    "meprobit"       = convert_meprobit,

    # --- Descriptives ---
    "summarize"      = convert_summarize,
    "tabulate"       = convert_tabulate,
    "tabstat"        = convert_tabstat,
    "correlate"      = convert_correlate,
    "pwcorr"         = convert_pwcorr,
    "describe"       = convert_describe,
    "codebook"       = convert_codebook,

    # --- Tests ---
    "ttest"          = convert_ttest,
    "oneway"         = convert_oneway,
    "ranksum"        = convert_ranksum,
    "signrank"       = convert_signrank,
    "kwallis"        = convert_kwallis,

    # --- Post-estimation ---
    "predict"        = convert_predict,
    "margins"        = convert_margins,
    "test"           = convert_test_cmd,
    "lincom"         = convert_lincom,
    "estat"          = convert_estat,

    # --- Tables/Output ---
    "eststo"         = convert_eststo,
    "esttab"         = convert_esttab,
    "outreg2"        = convert_outreg2,
    "coefplot"       = convert_coefplot,

    # --- SSC packages ---
    "winsor"         = convert_winsor,
    "winsor2"        = convert_winsor,
    "binscatter"     = convert_binscatter,
    "ivreg"          = convert_ivregress,
    "xtivreg"        = convert_ivregress,
    "xtivreg2"       = convert_ivregress,
    "tsfilter"       = convert_tsfilter,

    # --- Matrix / Output ---
    "matrix"         = convert_matrix,
    "putexcel"       = convert_putexcel,
    "_pctile"        = convert_pctile,
    "centile"        = convert_pctile,

    # --- Working directory (Stata `cd` aborts at r(170) if path not found) ---
    "cd"             = convert_cd,

    # --- Sub-script execution ---
    "do"             = convert_do_command,
    "run"            = convert_do_command,
    "include"        = convert_do_command,

    # --- More SSC packages ---
    "estout"         = convert_esttab,
    "estadd"         = convert_estadd,
    "csdid"          = convert_csdid,
    "dfuller"        = convert_dfuller,
    "varsoc"         = convert_varsoc,
    "pperron"        = convert_pperron,
    "var"            = convert_var,
    "irf"            = convert_irf,
    "regsave"        = convert_regsave,
    "carryforward"   = convert_carryforward,
    "mmoulton"       = convert_mmoulton,
    "whitetst"       = convert_whitetst,
    "marginsplot"    = convert_marginsplot,

    # --- Time series ---
    "tsfilter"       = convert_tsfilter,
    "tssmooth"       = convert_tssmooth,

    # --- Matrix to data ---
    "svmat"          = convert_svmat,

    # --- Smoothing ---
    "lowess"         = convert_lowess,

    # --- Shell ---
    "shell"          = convert_shell,

    # --- Graphics ---
    "scatter"        = convert_scatter,
    "graph combine"  = convert_graph_combine,
    "graph twoway"   = convert_graph_twoway,
    "histogram"      = convert_histogram,
    "kdensity"       = convert_kdensity,
    "graph"          = convert_graph_generic,

    # --- Graph styling (cosmetic, skip) ---
    "grstyle"        = convert_skip_cosmetic,

    # --- Mata (matrix programming language) ---
    "mata"           = convert_mata,
    "mata_function"  = convert_mata,

    # --- Control flow (emit as TODO) ---
    "else_block"     = convert_else_block,
    "foreach"        = convert_foreach_block,
    "forvalues"      = convert_forvalues_block,
    "if_block"       = convert_if_block,
    "program"        = convert_program_block,
    "local"          = convert_local,
    "global"         = convert_global,

    # --- Default: unsupported ---
    convert_unsupported
  )

  # Many converters write the command text after `# ` in the generated code.
  # A line break inside that text would end the comment and start a line of
  # R code, so every converter that does not handle blocks itself gets the
  # command on one line (which is what a continued Stata command means).
  block_converters <- list(convert_mata, convert_program_block, convert_foreach_block,
                           convert_forvalues_block, convert_if_block, convert_else_block,
                           convert_unsupported)
  if (!any(vapply(block_converters, identical, logical(1), converter))) {
    parsed_command <- .s2r_one_line(parsed_command)
  }

  tryCatch(
    converter(parsed_command, dta_info),
    error = function(e) {
      list(
        r_code = paste0("# Error converting: ", .s2r_short(cmd_type, 60L), "\n",
                        esc_r_comment(conditionMessage(e)), "\n",
                        esc_r_comment(paste0("Original: ", parsed_command$raw))),
        packages = character(),
        analysis_type = paste("Error:", cmd_type),
        error = e$message
      )
    }
  )
}

#' Put every character value of a parsed command on one line
#' @noRd
.s2r_one_line <- function(x) {
  if (is.character(x)) return(gsub("[\r\n\f\v]+", " ", x))
  if (is.list(x)) {
    for (i in seq_along(x)) {
      if (!is.null(x[[i]])) x[[i]] <- .s2r_one_line(x[[i]])
    }
  }
  x
}

# ==============================================================================
# HELPER: Wrap code with if/in qualifiers
# ==============================================================================

#' Wrap R code with if/in qualifier subsetting
#'
#' @param r_code R code to wrap
#' @param parsed Parsed command (contains if_qualifier, in_qualifier)
#' @param data_var Name of the data variable (default "data")
#' @return Modified R code with subsetting applied
#' @noRd
wrap_with_qualifiers <- function(r_code, parsed, data_var = "data") {
  if_qual <- parsed$if_qualifier
  in_qual <- parsed$in_qualifier

  subset_expr <- NULL
  if (!is.null(if_qual)) {
    r_if <- convert_if_qualifier(if_qual)
    if (!is.null(r_if)) {
      subset_expr <- r_if
    }
  }

  if (!is.null(in_qual)) {
    r_in <- convert_in_qualifier(in_qual)
    if (!is.null(r_in)) {
      # For in-qualifier, we filter by row number
      in_expr <- paste0("row_number() %in% (", r_in, ")")
      if (!is.null(subset_expr)) {
        subset_expr <- paste0(subset_expr, " & ", in_expr)
      } else {
        subset_expr <- in_expr
      }
    }
  }

  if (!is.null(subset_expr)) {
    paste0(data_var, " <- ", data_var, " %>% filter(", subset_expr, ")\n", r_code)
  } else {
    r_code
  }
}

#' Get vcov specification from Stata options
#'
#' @param options Parsed options list
#' @return R vcov argument string for fixest
#' @noRd
get_vcov_spec <- function(options) {
  if (!is.null(options$cluster) && is.character(options$cluster)) {
    return(paste0('cluster = ~', options$cluster))
  }
  if (!is.null(options$vce) && is.character(options$vce)) {
    vce <- tolower(options$vce)
    if (grepl("^cluster", vce)) {
      cluster_var <- trimws(sub("^cluster\\s+", "", vce))
      return(paste0('cluster = ~', cluster_var))
    }
    if (grepl("robust", vce)) return('vcov = "HC1"')
    if (grepl("bootstrap", vce)) return('vcov = "boot"')
  }
  if (isTRUE(options$robust) || isTRUE(options$r)) {
    return('vcov = "HC1"')
  }
  NULL
}

# ==============================================================================
# DATA LOADING CONVERTERS
# ==============================================================================

convert_use <- function(parsed, dta_info) {
  filename <- parsed$variables$filename
  if (is.null(filename)) filename <- "data.dta"

  # Clean filename
  filename <- gsub('"', '', filename)
  if (!grepl("\\.dta$", filename, ignore.case = TRUE)) {
    filename <- paste0(filename, ".dta")
  }

  # Use resolve_dta() helper from setup chunk: it reads the named file, and
  # when that file is not there a bundled-builtin .rds of the same stem
  # (tools::file_path_sans_ext(basename())). Lets
  # `use "wooldridge/data/GPA1.dta"` succeed when only the bundled `gpa1.rds`
  # is present.
  #
  # R1b: emit an inner tryCatch so resolution failure leaves `data` set to NULL
  # rather than its previous-scope value. Subsequent analysis chunks in this
  # scope check `is.null(data)` and short-circuit cleanly instead of cascading
  # "object not found" / "undefined columns selected" errors against a stale
  # data frame from the prior scope.
  #
  # Windows paths: emit the path as an R raw-string literal so backslashes in
  # paths like `\\fs01\home$\hmjung\SL` survive parse(text = ...). Regular R
  # string literals would interpret `\h`, `\f`, etc. as invalid escapes.
  filename_lit <- r_string_lit(filename)
  # §4 (parallel-empty): Stata's `use` aborts the whole script with r(601) when
  # the file is missing — nothing downstream runs. Mirror that by calling
  # knitr::knit_exit() after a failed load so the rendered HTML doesn't
  # cascade parse errors / per-chunk skip notices against an empty data frame.
  r_code <- glue::glue(paste0(
    'data <- tryCatch(\n',
    '  resolve_dta({filename_lit}),\n',
    '  error = function(e) {{\n',
    '    cat("> **Missing data:** could not load `", {filename_lit}, "`. ",\n',
    '        "Subsequent analyses are skipped to mirror Stata\'s r(601) abort.\\n",\n',
    '        "> Reason: ", conditionMessage(e), "\\n", sep = "")\n',
    '    NULL\n',
    '  }}\n',
    ')\n',
    'if (is.null(data)) knitr::knit_exit()'
  ))

  # If there's an if-qualifier on use, add filter
  if (!is.null(parsed$if_qualifier)) {
    r_if <- convert_if_qualifier(parsed$if_qualifier)
    if (!is.null(r_if)) {
      r_code <- paste0(r_code, '\nif (!is.null(data)) data <- data %>% filter(', r_if, ')')
    }
  }

  list(r_code = r_code, packages = c("haven", "dplyr"),
       analysis_type = "Data Loading", variables = parsed$variables)
}

convert_sysuse <- function(parsed, dta_info) {
  filename <- parsed$variables$filename
  if (is.null(filename)) filename <- parsed$body
  # Strip any Stata options after the dataset name (e.g., "auto, clear")
  filename <- trimws(strsplit(filename, ",")[[1]][1])

  # resolve_dta() (defined in setup chunk) looks up the basename stem against
  # the bundled-builtin library. `sysuse auto` resolves to auto.rds, which is
  # one of the 14 sysuse builtins. Wooldridge names route the same way via
  # convert_use's resolve_dta call — both share the same lookup.
  #
  # H7: same per-scope missing-data guard as convert_use — wrap resolve_dta in
  # an inner tryCatch so resolution failure leaves `data` set to NULL with a
  # markdown note. Subsequent chunks short-circuit cleanly via the
  # is.null(data) gate emitted in render_*_chunk.
  #
  # Windows paths: emit the path as an R raw-string literal (see convert_use).
  filename_dta_lit <- r_string_lit(paste0(filename, ".dta"))
  # §4 (parallel-empty): same r(601)-mirror as convert_use — knit_exit on
  # failure so we don't cascade parse errors against an empty data frame.
  # `bundled_first`: sysuse and webuse name a dataset that ships with Stata,
  # which Stata finds before a file of that name in the working directory.
  r_code <- glue::glue(paste0(
    'data <- tryCatch(\n',
    '  resolve_dta({filename_dta_lit}, bundled_first = TRUE),\n',
    '  error = function(e) {{\n',
    '    cat("> **Missing data:** could not load `", {filename_dta_lit}, "`. ",\n',
    '        "Subsequent analyses are skipped to mirror Stata\'s r(601) abort.\\n",\n',
    '        "> Reason: ", conditionMessage(e), "\\n", sep = "")\n',
    '    NULL\n',
    '  }}\n',
    ')\n',
    'if (is.null(data)) knitr::knit_exit()'
  ))

  list(
    r_code = r_code,
    packages = c("haven"),
    analysis_type = "Data Loading"
  )
}

convert_webuse <- function(parsed, dta_info) {
  convert_sysuse(parsed, dta_info)
}

# ==============================================================================
# DATA MANIPULATION CONVERTERS
# ==============================================================================

is_valid_r_ident <- function(x) {
  !is.null(x) && length(x) == 1 && nzchar(x) && grepl("^[A-Za-z_][A-Za-z0-9_.]*$", x)
}

convert_gen <- function(parsed, dta_info) {
  target <- parsed$variables$target
  expression <- parsed$variables$expression

  if (is.null(target) || nchar(target) == 0) {
    return(list(r_code = "# gen: could not parse target variable",
                packages = "dplyr", analysis_type = "Generate Variable"))
  }
  # Macro residue (e.g. `*`, `\`var'`, brackets) — emit a note instead of
  # invalid R like `mutate(* = ...)`.
  if (!is_valid_r_ident(target)) {
    raw_str <- if (is.null(parsed$raw)) "" else as.character(parsed$raw)
    return(list(
      r_code = paste0("# NOTE [STATA]: `generate` target is not a static R identifier ",
                      "(likely an unexpanded macro). Original: ",
                      gsub("[\r\n]+", " ", raw_str)),
      packages = "dplyr", analysis_type = "Generate Variable",
      variables = parsed$variables
    ))
  }

  r_expr <- convert_stata_expr(expression)

  # A `bysort G: gen v = ...` prefix makes Stata's within-observation functions
  # group-relative: `_n` (-> row_number()) counts 1..N WITHIN each group and `_N`
  # (-> n()) is the group size. Without grouping, `bysort playerid: gen pynr = _n`
  # produced a GLOBAL row number, so a later `... if pynr==1` kept one row for the
  # whole dataset instead of one per player (round-3 "CSI data Reanalysis"). Wrap
  # the mutate in group_by()/ungroup() when a by-prefix is present.
  by_vars <- parsed$by_vars
  grp_open <- ""; grp_close <- ""
  if (!is.null(by_vars) && length(by_vars) > 0) {
    grp_open  <- paste0("group_by(", paste(by_vars, collapse = ", "), ") %>% ")
    grp_close <- " %>% ungroup()"
  }

  if (!is.null(parsed$if_qualifier)) {
    r_if <- convert_if_qualifier(parsed$if_qualifier)
    r_code <- glue::glue('data <- data %>% {grp_open}mutate({target} = ifelse({r_if}, {r_expr}, NA)){grp_close}')
  } else {
    r_code <- glue::glue('data <- data %>% {grp_open}mutate({target} = {r_expr}){grp_close}')
  }

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Generate Variable", variables = parsed$variables)
}

convert_replace <- function(parsed, dta_info) {
  target <- parsed$variables$target
  expression <- parsed$variables$expression
  if (!is_valid_r_ident(target)) {
    raw_str <- if (is.null(parsed$raw)) "" else as.character(parsed$raw)
    return(list(
      r_code = paste0("# NOTE [STATA]: `replace` target is not a static R identifier ",
                      "(likely an unexpanded macro). Original: ",
                      gsub("[\r\n]+", " ", raw_str)),
      packages = "dplyr", analysis_type = "Replace Variable",
      variables = parsed$variables
    ))
  }
  r_expr <- convert_stata_expr(expression)

  # As in convert_gen: a `bysort G: replace ...` prefix makes `_n`/`_N`
  # group-relative, so wrap in group_by()/ungroup() when present.
  by_vars <- parsed$by_vars
  grp_open <- ""; grp_close <- ""
  if (!is.null(by_vars) && length(by_vars) > 0) {
    grp_open  <- paste0("group_by(", paste(by_vars, collapse = ", "), ") %>% ")
    grp_close <- " %>% ungroup()"
  }

  if (!is.null(parsed$if_qualifier)) {
    r_if <- convert_if_qualifier(parsed$if_qualifier)
    r_code <- glue::glue('data <- data %>% {grp_open}mutate({target} = ifelse({r_if}, {r_expr}, {target})){grp_close}')
  } else {
    r_code <- glue::glue('data <- data %>% {grp_open}mutate({target} = {r_expr}){grp_close}')
  }

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Replace Variable", variables = parsed$variables)
}

convert_drop <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (.s2r_empties_data(parsed)) {
    return(list(r_code = "data <- data.frame()  # no variables and no observations are left",
                packages = character(), analysis_type = "Drop", variables = parsed$variables))
  }

  if (!is.null(parsed$if_qualifier)) {
    # drop if condition -> filter out rows
    r_if <- convert_if_qualifier(parsed$if_qualifier)
    r_code <- glue::glue('data <- data %>% filter(!({r_if}))')
  } else if (length(vars) > 0) {
    # drop varlist -> remove columns. Translate `*`/`?` wildcards (e.g.
    # `drop average*`) to tidyselect so select() resolves them.
    sel_str <- varlist_to_select_str(vars)
    r_code <- glue::glue('data <- data %>% select(-c({sel_str}))')
  } else {
    r_code <- "# drop: no variables or condition specified"
  }

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Drop", variables = parsed$variables)
}

convert_keep <- function(parsed, dta_info) {
  vars <- parsed$variables$all

  if (!is.null(parsed$if_qualifier)) {
    r_if <- convert_if_qualifier(parsed$if_qualifier)
    r_code <- glue::glue('data <- data %>% filter({r_if})')
  } else if (length(vars) > 0) {
    # keep varlist -> retain columns. Translate `*`/`?` wildcards to tidyselect.
    sel_str <- varlist_to_select_str(vars)
    r_code <- glue::glue('data <- data %>% select({sel_str})')
  } else {
    r_code <- "# keep: no variables or condition specified"
  }

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Keep", variables = parsed$variables)
}

convert_rename <- function(parsed, dta_info) {
  old_vars <- parsed$variables$old
  new_vars <- parsed$variables$new

  if (length(old_vars) == 0 || length(new_vars) == 0) {
    return(list(r_code = "# rename: could not parse variable names",
                packages = "dplyr", analysis_type = "Rename"))
  }

  # Stata bulk/pattern rename: `rename oldpat* newpat*` renames every column
  # matching oldpat* by substituting the part the `*` captured into newpat*.
  # A plain `rename(* = BSAE*)` is invalid R; emit dplyr::rename_with() with a
  # string transform over the matched columns instead. We handle the common
  # single-`*` forms: prefix strip (`BSAE* *`), prefix add (`* x*`), and
  # prefix replace (`a* b*`). Mixed/no wildcard falls through to literal rename.
  has_wild <- any(grepl("*", old_vars, fixed = TRUE)) ||
              any(grepl("*", new_vars, fixed = TRUE))
  if (has_wild && length(old_vars) == 1 && length(new_vars) == 1 &&
      grepl("\\*", old_vars) ) {
    old_pat <- old_vars[1]; new_pat <- new_vars[1]
    old_pre <- sub("\\*.*$", "", old_pat)   # text before * in source
    old_suf <- sub("^[^*]*\\*", "", old_pat) # text after * in source
    new_pre <- sub("\\*.*$", "", new_pat)
    new_suf <- sub("^[^*]*\\*", "", new_pat)
    # Regex that captures the `*` portion from each matching column name.
    rx <- paste0("^", gsub("([.\\\\^$+(){}\\[\\]|])", "\\\\\\1", old_pre),
                 "(.*)", gsub("([.\\\\^$+(){}\\[\\]|])", "\\\\\\1", old_suf), "$")
    repl <- paste0(new_pre, "\\1", new_suf)
    # Backslashes in rx/repl (regex metacharacters, the `\1` backreference) must
    # appear as `\\` in the GENERATED R source so a later parse() reads them as a
    # single backslash. Double them before interpolating into the code string.
    rx_src   <- gsub("\\", "\\\\", rx, fixed = TRUE)
    repl_src <- gsub("\\", "\\\\", repl, fixed = TRUE)
    # .cols selects only columns matching the old pattern (prefix/suffix aware).
    if (nzchar(old_pre) && !nzchar(old_suf)) {
      cols_sel <- paste0('starts_with("', old_pre, '")')
    } else if (!nzchar(old_pre) && nzchar(old_suf)) {
      cols_sel <- paste0('ends_with("', old_suf, '")')
    } else {
      rx_meta <- gsub("\\", "\\\\", rx, fixed = TRUE)
      cols_sel <- paste0('matches("', rx_meta, '")')
    }
    r_code <- glue::glue(
      'data <- data %>% dplyr::rename_with(~ sub("{rx_src}", "{repl_src}", .x), .cols = {cols_sel})')
    return(list(r_code = r_code, packages = "dplyr",
                analysis_type = "Rename Variables", variables = parsed$variables))
  }

  rename_pairs <- paste0(new_vars, " = ", old_vars, collapse = ", ")
  r_code <- glue::glue('data <- data %>% rename({rename_pairs})')

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Rename Variables", variables = parsed$variables)
}

convert_sort <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) return(list(r_code = "# sort: no variables",
                                      packages = "dplyr", analysis_type = "Sort"))
  vars_str <- paste(vars, collapse = ", ")
  r_code <- glue::glue('data <- data %>% arrange({vars_str})')
  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Sort", variables = parsed$variables)
}

convert_gsort <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) return(list(r_code = "# gsort: no variables",
                                      packages = "dplyr", analysis_type = "Sort"))
  # gsort allows - prefix for descending
  sort_exprs <- sapply(vars, function(v) {
    if (startsWith(v, "-") || startsWith(v, "+")) {
      if (startsWith(v, "-")) paste0("desc(", substr(v, 2, nchar(v)), ")")
      else substr(v, 2, nchar(v))
    } else {
      v
    }
  })
  r_code <- glue::glue('data <- data %>% arrange({paste(sort_exprs, collapse = ", ")})')
  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Sort", variables = parsed$variables)
}

convert_recode <- function(parsed, dta_info) {
  var <- parsed$variables$variable
  rules <- parsed$variables$rules

  if (is.null(var) || length(rules) == 0) {
    return(list(r_code = "# recode: could not parse",
                packages = "dplyr", analysis_type = "Recode"))
  }

  # Stata `recode oldvar (...), gen(newvar)` writes the recoded result into a
  # NEW variable and leaves `oldvar` untouched; without `gen()` it recodes in
  # place. The target name lives in the `gen()`/`generate()` option (stored
  # lowercased as `gen`). Reading only `var` before dropped the gen() target, so
  # `recode position (...), gen(position_5)` overwrote `position` and never
  # created `position_5` (round-3 CSI: `i.position_5` → "object not found").
  gen_opt <- parsed$options$gen %||% parsed$options$generate
  target <- if (!is.null(gen_opt) && is.character(gen_opt)) gen_opt else var

  # Parse recode rules: (old=new)
  # Stata syntax supports: single value (1=2), missing (. = 0), range (1/5 = 1),
  # multi-value list (-9 -8 -1 = .), and "else" / "*" / "nonmissing" / "missing".
  case_whens <- sapply(rules, function(rule) {
    rule <- gsub("[()]", "", rule)
    parts <- strsplit(rule, "=")[[1]]
    if (length(parts) == 2) {
      old_val <- trimws(parts[1])
      new_val <- trimws(parts[2])
      # Stata "." (system missing) => R NA_real_
      if (new_val == ".") new_val <- "NA_real_"
      if (tolower(old_val) %in% c("else", "*")) {
        paste0("TRUE ~ ", new_val)
      } else if (tolower(old_val) == "missing") {
        paste0("is.na(", var, ") ~ ", new_val)
      } else if (tolower(old_val) == "nonmissing") {
        paste0("!is.na(", var, ") ~ ", new_val)
      } else if (grepl("/", old_val)) {
        # Range: 1/5 = 1  (also handles negative ranges like -9/-1)
        range_parts <- strsplit(old_val, "/")[[1]]
        lo <- trimws(range_parts[1])
        hi <- trimws(range_parts[2])
        # If both endpoints are integers, prefer %in% lo:hi for cleanliness
        if (grepl("^-?\\d+$", lo) && grepl("^-?\\d+$", hi)) {
          paste0(var, " %in% ", lo, ":", hi, " ~ ", new_val)
        } else {
          paste0(var, " >= ", lo, " & ", var, " <= ", hi, " ~ ", new_val)
        }
      } else if (grepl("\\s", old_val)) {
        # Multi-value list: "-9 -8 -1" => %in% c(-9, -8, -1)
        vals <- strsplit(old_val, "\\s+")[[1]]
        vals <- vals[nzchar(vals)]
        paste0(var, " %in% c(", paste(vals, collapse = ", "), ") ~ ", new_val)
      } else if (old_val == ".") {
        paste0("is.na(", var, ") ~ ", new_val)
      } else {
        paste0(var, " == ", old_val, " ~ ", new_val)
      }
    } else {
      paste0("# Could not parse recode rule: ", rule)
    }
  })

  case_whens <- as.character(case_whens)

  # Stata `recode` leaves values NOT matched by any rule UNCHANGED (it is a
  # targeted remap, not a full relabelling). dplyr::case_when() returns NA for
  # unmatched rows, so without a catch-all every unlisted value would silently
  # become NA — which, for a model covariate, drops those rows and changes N
  # and every estimate (round-3 CSI: code-1 "Attacking Midfielder" is not in any
  # rule; Stata keeps it as 1, so it stays in the "attacking" group rather than
  # dropping out). Append a `TRUE ~ <source>` passthrough unless the user already
  # supplied an explicit catch-all (else / * / nonmissing).
  has_catchall <- any(grepl("^\\s*(TRUE|!is\\.na\\()", case_whens))
  if (!has_catchall) {
    case_whens <- c(case_whens, paste0("TRUE ~ as.numeric(", var, ")"))
  }

  case_str <- paste(case_whens, collapse = ",\n    ")
  r_code <- glue::glue('data <- data %>% mutate({target} = case_when(\n    {case_str}\n  ))')

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Recode", variables = parsed$variables)
}

convert_egen <- function(parsed, dta_info) {
  target <- parsed$variables$target
  func <- tolower(parsed$variables$egen_func)
  args <- parsed$variables$args
  source_vars <- parsed$variables$source_vars
  by_vars <- parsed$by_vars

  # Build the by() group_by wrapper
  by_prefix <- ""
  by_suffix <- ""
  if (!is.null(by_vars) && length(by_vars) > 0) {
    by_str <- paste(by_vars, collapse = ", ")
    by_prefix <- paste0("group_by(", by_str, ") %>% ")
    by_suffix <- " %>% ungroup()"
  }
  # Also check options for by()
  if (!is.null(parsed$options$by) && is.character(parsed$options$by)) {
    by_str <- parsed$options$by
    by_prefix <- paste0("group_by(", by_str, ") %>% ")
    by_suffix <- " %>% ungroup()"
  }

  # Stata varlist wildcards (e.g., `cpost*`) need to become tidyselect
  # helpers — emitting `pmax(cpost*, ...)` produces invalid R syntax.
  # Build a single tidyselect expression for the row-wise egen variants.
  has_wildcard <- any(grepl("\\*$", source_vars))
  tidysel_expr <- {
    parts <- vapply(source_vars, function(v) {
      if (grepl("\\*$", v)) sprintf('starts_with("%s")', sub("\\*$", "", v))
      else v
    }, character(1))
    if (length(parts) == 1) parts[1] else paste0("c(", paste(parts, collapse = ", "), ")")
  }
  # Row-wise variants that must keep the original positional pmax/pmin form
  # when no wildcard is present, since pmax/pmin don't accept a data frame.
  rowwise_pmax_args <- if (has_wildcard) {
    paste0("!!!unname(across(", tidysel_expr, "))")
  } else {
    paste(source_vars, collapse = ", ")
  }
  rowwise_across_arg <- if (has_wildcard) tidysel_expr else paste0("c(", paste(source_vars, collapse = ", "), ")")

  # Map egen functions to dplyr
  r_expr <- switch(func,
    "mean"     = paste0("mean(", args, ", na.rm = TRUE)"),
    "sd"       = paste0("sd(", args, ", na.rm = TRUE)"),
    "sum"      = paste0("sum(", args, ", na.rm = TRUE)"),
    "count"    = paste0("sum(!is.na(", args, "))"),
    "min"      = paste0("min(", args, ", na.rm = TRUE)"),
    "max"      = paste0("max(", args, ", na.rm = TRUE)"),
    "median"   = paste0("median(", args, ", na.rm = TRUE)"),
    "total"    = paste0("sum(", args, ", na.rm = TRUE)"),
    "group"    = paste0("as.integer(interaction(", args, "))"),
    "tag"      = paste0("!duplicated(interaction(", args, "))"),
    "rank"     = paste0("rank(", args, ", ties.method = 'average')"),
    "rowmean"  = paste0("rowMeans(across(", rowwise_across_arg, "), na.rm = TRUE)"),
    "rowtotal" = paste0("rowSums(across(", rowwise_across_arg, "), na.rm = TRUE)"),
    "rowmin"   = if (has_wildcard) paste0("apply(pick(", tidysel_expr, "), 1, min, na.rm = TRUE)") else paste0("pmin(", rowwise_pmax_args, ", na.rm = TRUE)"),
    "rowmax"   = if (has_wildcard) paste0("apply(pick(", tidysel_expr, "), 1, max, na.rm = TRUE)") else paste0("pmax(", rowwise_pmax_args, ", na.rm = TRUE)"),
    "rowsd"    = paste0("apply(across(", rowwise_across_arg, "), 1, sd, na.rm = TRUE)"),
    "rowmiss"  = paste0("rowSums(is.na(across(", rowwise_across_arg, ")))"),
    "rownonmiss" = paste0("rowSums(!is.na(across(", rowwise_across_arg, ")))"),
    "std"      = paste0("(", args, " - mean(", args, ", na.rm = TRUE)) / sd(", args, ", na.rm = TRUE)"),
    "iqr"      = paste0("IQR(", args, ", na.rm = TRUE)"),
    "pctile"   = paste0("quantile(", args, ", na.rm = TRUE)"),  # simplified
    "cut"      = paste0("cut(", args, ", breaks = 'auto')"),  # simplified
    "mode"     = paste0("names(sort(table(", args, "), decreasing = TRUE))[1]"),
    # Stata `egen x = concat(v1 v2 ...)` pastes the named columns together
    # ROW-WISE. The varlist is space-separated; emit a comma-separated paste()
    # with sep='' (NOT collapse='', which would flatten across rows). Using the
    # raw space-separated `args` here produced `paste(v1 v2, ...)` — invalid R
    # that broke parse() of the whole chunk. Prefer the already-tokenized
    # source_vars; otherwise split args on whitespace ourselves.
    "concat"   = paste0("paste(",
                        paste(if (length(source_vars)) source_vars
                              else strsplit(trimws(args), "\\s+")[[1]],
                              collapse = ", "),
                        ", sep = '')"),
    # Fallback
    paste0("# TODO [STATA]: egen ", func, "(", args, ") has no direct R mapping\n",
           "# Original: egen ", target, " = ", func, "(", args, ")")
  )

  r_code <- glue::glue('data <- data %>% {by_prefix}mutate({target} = {r_expr}){by_suffix}')

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Egen Transform", variables = parsed$variables)
}

convert_encode <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) return(list(r_code = "# encode: no variable specified",
                                      packages = "dplyr", analysis_type = "Encode"))
  var <- vars[1]
  # Stata `encode strvar, gen(newvar)` — the target name lives in the `gen()`
  # option, which parse_stata_options() lowercases to `gen` (NOT `generate`).
  # Reading only `generate` here always missed it and fell back to `<var>_enc`,
  # so a later `recode <newvar>` / `i.<newvar>` referenced a column that was
  # never created (round-3 CSI: `encode positionnumb, gen(position)` then
  # `recode position ...` → "object 'position' not found"). Honor both spellings.
  gen_opt <- parsed$options$generate %||% parsed$options$gen
  gen_var <- if (!is.null(gen_opt) && is.character(gen_opt)) gen_opt else paste0(var, "_enc")
  # Stata `encode` numbers levels ALPHABETICALLY by the string label; base R
  # factor() also sorts levels alphabetically, so as.integer(factor(x)) matches
  # Stata's integer codes exactly (verified against CSI position/country/club).
  r_code <- glue::glue('data <- data %>% mutate({gen_var} = as.integer(factor({var})))')
  list(r_code = r_code, packages = "dplyr", analysis_type = "Encode")
}

convert_decode <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) return(list(r_code = "# decode: no variable",
                                      packages = "dplyr", analysis_type = "Decode"))
  var <- vars[1]
  # As in convert_encode: the target name is in the `gen()` option (stored
  # lowercased as `gen`), not `generate`. Honor both spellings.
  gen_opt <- parsed$options$generate %||% parsed$options$gen
  gen_var <- if (!is.null(gen_opt) && is.character(gen_opt)) gen_opt else paste0(var, "_str")
  r_code <- glue::glue('data <- data %>% mutate({gen_var} = decode_labels({var}, {esc_r_string(var)}))')
  list(r_code = r_code, packages = c("dplyr", "haven"), analysis_type = "Decode")
}

convert_destring <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) return(list(r_code = "# destring: no variables",
                                      packages = "dplyr", analysis_type = "Destring"))
  force <- isTRUE(parsed$options$force)
  mutate_calls <- paste0(vars, " = as.numeric(", vars, ")", collapse = ", ")
  r_code <- glue::glue('data <- data %>% mutate({mutate_calls})')
  list(r_code = r_code, packages = "dplyr", analysis_type = "Destring")
}

convert_tostring <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) return(list(r_code = "# tostring: no variables",
                                      packages = "dplyr", analysis_type = "Tostring"))
  mutate_calls <- paste0(vars, " = as.character(", vars, ")", collapse = ", ")
  r_code <- glue::glue('data <- data %>% mutate({mutate_calls})')
  list(r_code = r_code, packages = "dplyr", analysis_type = "Tostring")
}

#' Convert Stata `split`
#'
#' `split strvar, parse(P) generate(stub) destring` breaks a string variable
#' into new variables `stub1..stubN`, where N is the largest number of pieces
#' any observation splits into on delimiter P. Defaults: parse = a single space,
#' stub = the source variable name. With `destring`, the new pieces are coerced
#' to numeric. The subsequent `rename`/`destring` chain in a typical do-file
#' (e.g. round-3 "CSI data Reanalysis": split a date on ".", rename the pieces,
#' destring) depends on those columns EXISTING — when `split` emitted nothing the
#' rename failed and every downstream transform/analysis broke.
#'
#' @param parsed Parsed command (`$variables$all` = source var; `$options$parse`
#'   / `$options$generate` / `$options$gen` / `$options$destring`).
#' @param dta_info Dataset metadata (unused).
#' @return list(r_code, packages, analysis_type)
#' @noRd
convert_split <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  # Stata's `split` takes exactly one source string variable.
  src <- if (length(vars) >= 1) vars[[1]] else NULL
  if (is.null(src) || nchar(src) == 0 || !is_valid_r_ident(src)) {
    raw_str <- if (is.null(parsed$raw)) "" else as.character(parsed$raw)
    return(list(
      r_code = paste0("# NOTE [STATA]: `split` source variable could not be parsed. ",
                      "Original: ", gsub("[\r\n]+", " ", raw_str)),
      packages = "dplyr", analysis_type = "Split"))
  }

  opts <- parsed$options %||% list()
  # Delimiter: parse() value, default a single space. A TRUE means `parse` was
  # given with no argument — treat as the default space.
  parse_val <- opts$parse
  delim <- if (is.null(parse_val) || isTRUE(parse_val)) " " else as.character(parse_val)
  # Strip surrounding quotes Stata allows, e.g. parse(" ").
  delim <- gsub('^"|"$', "", delim)
  if (nchar(delim) == 0) delim <- " "
  delim_lit <- r_string_lit(delim)

  # Stub: generate()/gen() value, default the source variable name.
  stub_val <- opts$generate %||% opts$gen
  stub <- if (is.null(stub_val) || isTRUE(stub_val)) src else as.character(stub_val)
  stub <- gsub('^"|"$', "", stub)
  if (nchar(stub) == 0 || !is_valid_r_ident(stub)) stub <- src
  stub_lit <- r_string_lit(stub)

  do_destring <- isTRUE(opts$destring)

  # Runtime: compute N = max pieces, materialise stub1..stubN as string columns
  # (Stata makes them strings; the do-file's own destring/rename handles typing),
  # optionally destring here when the `destring` option was passed. Guarded so a
  # missing source column does not abort the whole render.
  r_code <- glue::glue(paste0(
    'data <- tryCatch({{\n',
    '  .src <- as.character(data[[{src_lit}]])\n',
    '  .pieces <- strsplit(.src, {delim_lit}, fixed = TRUE)\n',
    '  .n <- max(c(0L, vapply(.pieces, length, integer(1))), na.rm = TRUE)\n',
    '  for (.i in seq_len(.n)) {{\n',
    '    .col <- vapply(.pieces, function(p) if (length(p) >= .i) p[[.i]] else NA_character_,\n',
    '                   character(1))\n',
    '    data[[paste0({stub_lit}, .i)]] <- {destring_open}.col{destring_close}\n',
    '  }}\n',
    '  data\n',
    '}}, error = function(e) {{\n',
    '  cat("> **Note:** `split` of `", {src_lit}, "` skipped: ", conditionMessage(e), "\\n", sep = "")\n',
    '  data\n',
    '}})'
  ),
  src_lit = r_string_lit(src),
  delim_lit = delim_lit,
  stub_lit = stub_lit,
  destring_open = if (do_destring) "suppressWarnings(as.numeric(" else "",
  destring_close = if (do_destring) "))" else "")

  list(r_code = r_code, packages = "dplyr", analysis_type = "Split",
       variables = parsed$variables)
}

convert_merge <- function(parsed, dta_info) {
  merge_type <- parsed$variables$merge_type
  key_vars <- parsed$variables$key_vars
  using_file <- parsed$using

  if (is.null(using_file)) using_file <- "merge_data.dta"
  using_file <- gsub('"', '', using_file)
  if (!grepl("\\.dta$", using_file, ignore.case = TRUE)) {
    using_file <- paste0(using_file, ".dta")
  }

  by_str <- make_vars_str(key_vars)

  # Map Stata merge types to dplyr joins
  join_fn <- switch(merge_type,
    "1:1" = "inner_join",
    "m:1" = "left_join",
    "1:m" = "left_join",
    "m:m" = "full_join",
    "left_join"
  )

  # H7: per-scope missing-data guard — if the using-file fails to resolve we
  # emit a markdown note and leave `data` as-is (the merge is silently skipped
  # the same way Stata aborts on a missing `using` file).
  #
  # Windows paths: emit using-file as an R raw-string literal (see convert_use).
  using_file_lit <- r_string_lit(using_file)
  r_code <- glue::glue('
# Load merge dataset (resolve_dta reads the named file; a bundled dataset only when it is not there)
merge_data <- tryCatch(
  resolve_dta({using_file_lit}),
  error = function(e) {{
    cat("> **Missing data:** could not load `", {using_file_lit}, "` for merge. ",
        "Merge is skipped to mirror Stata\\u0027s silent abort.\\n",
        "> Reason: ", conditionMessage(e), "\\n", sep = "")
    NULL
  }}
)
if (!is.null(merge_data)) {{
  # Perform {merge_type} merge
  data <- {join_fn}(data, merge_data, by = {by_str})
}}

# Note: Stata creates _merge variable. To replicate:
# data$_merge <- ifelse(!is.na(data$key_var_from_master) & !is.na(data$key_var_from_using), 3,
#                       ifelse(!is.na(data$key_var_from_master), 1, 2))
')

  list(r_code = r_code, packages = c("dplyr", "haven"),
       analysis_type = "Merge", variables = parsed$variables,
       approximation = paste0("merge: Stata keeps the unmatched rows of both files and adds the variable _merge; the R code uses ",
                              join_fn, "() and adds no _merge"))
}

convert_append <- function(parsed, dta_info) {
  state <- dta_info$data_state
  starts <- isTRUE(state$cleared) || (isFALSE(state$has_data) && isFALSE(state$loaded))
  using_file <- parsed$using
  if (is.null(using_file)) using_file <- "append_data.dta"
  using_file <- gsub('"', '', using_file)

  # H7: per-scope missing-data guard — if the using-file fails to resolve we
  # emit a markdown note and skip the append rather than erroring out.
  # Windows paths: emit using-file as an R raw-string literal (see convert_use).
  using_file_lit <- r_string_lit(using_file)
  r_code <- glue::glue('
append_data <- tryCatch(
  resolve_dta({using_file_lit}),
  error = function(e) {{
    cat("> **Missing data:** could not load `", {using_file_lit}, "` for append. ",
        "Append is skipped to mirror Stata\\u0027s silent abort.\\n",
        "> Reason: ", conditionMessage(e), "\\n", sep = "")
    if (exists(".s2r_knit")) .s2r_knit$note(paste0("append: could not load ", {using_file_lit}, ", so its rows are missing"))
    NULL
  }}
)
{add_rows}
', add_rows = if (isTRUE(state$cleared)) {
    "# The data were cleared before: the appended file becomes the data\ndata <- if (is.null(append_data)) data.frame() else append_data"
  } else {
    "if (!is.null(append_data)) {\n  data <- bind_rows(data, append_data)\n}"
  })

  list(r_code = r_code, packages = c("dplyr", "haven"),
       analysis_type = "Append", variables = parsed$variables, no_data_ok = starts)
}

convert_collapse <- function(parsed, dta_info) {
  stat <- tolower(parsed$variables$stat)
  vars <- parsed$variables$variables

  by_vars <- NULL
  if (!is.null(parsed$options$by) && is.character(parsed$options$by)) {
    by_vars <- parse_varlist(parsed$options$by)
  }

  stat_fn <- switch(stat,
    "mean"   = "mean({v}, na.rm = TRUE)",
    "sum"    = "sum({v}, na.rm = TRUE)",
    "count"  = "sum(!is.na({v}))",
    "max"    = "max({v}, na.rm = TRUE)",
    "min"    = "min({v}, na.rm = TRUE)",
    "median" = "median({v}, na.rm = TRUE)",
    "sd"     = "sd({v}, na.rm = TRUE)",
    "first"  = "first({v})",
    "last"   = "last({v})",
    "mean({v}, na.rm = TRUE)"  # default
  )

  summarise_calls <- sapply(vars, function(v) {
    paste0(v, " = ", glue::glue(stat_fn, v = v))
  })
  summarise_str <- paste(summarise_calls, collapse = ",\n    ")

  if (!is.null(by_vars) && length(by_vars) > 0) {
    by_str <- paste(by_vars, collapse = ", ")
    r_code <- glue::glue('data <- data %>%\n  group_by({by_str}) %>%\n  summarise(\n    {summarise_str},\n    .groups = "drop"\n  )')
  } else {
    r_code <- glue::glue('data <- data %>%\n  summarise(\n    {summarise_str}\n  )')
  }

  known_stats <- c("mean", "sum", "count", "max", "min", "median", "sd", "first", "last")
  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Collapse", variables = parsed$variables,
       approximation = if (length(stat) != 1L || !stat %in% known_stats) {
         paste0("collapse (", paste(stat, collapse = " "), "): this statistic has no translation; the R code computes the mean instead")
       } else NULL)
}

convert_reshape <- function(parsed, dta_info) {
  direction <- parsed$variables$direction
  stubs <- parsed$variables$stubs

  i_var <- parsed$options$i
  j_var <- parsed$options$j

  if (is.null(i_var)) i_var <- "id"
  if (is.null(j_var)) j_var <- "time"

  # Stata `reshape ... i(state pyear)` allows a multi-var id list (space
  # separated). pivot_wider's id_cols needs a tidyselect/`c()` expression — a
  # bare `id_cols = state pyear` is invalid R that broke parse() of the chunk.
  i_tokens <- strsplit(trimws(i_var), "\\s+")[[1]]
  i_tokens <- i_tokens[nzchar(i_tokens)]
  id_cols_expr <- if (length(i_tokens) > 1) paste0("c(", paste(i_tokens, collapse = ", "), ")") else i_var

  if (direction == "wide") {
    stubs_str <- paste(stubs, collapse = ", ")
    r_code <- glue::glue('data <- data %>% pivot_wider(\n  id_cols = {id_cols_expr},\n  names_from = {j_var},\n  values_from = c({stubs_str})\n)')
    list(r_code = r_code, packages = "tidyr", analysis_type = "Reshape Wide")
  } else if (direction == "long") {
    r_code <- glue::glue('data <- data %>% pivot_longer(\n  cols = starts_with("{stubs[1]}"),\n  names_to = "{j_var}",\n  values_to = "{stubs[1]}"\n)')
    list(r_code = r_code, packages = "tidyr", analysis_type = "Reshape Long")
  } else {
    list(r_code = paste0("# TODO [STATA]: reshape direction unclear\n# Original: ", parsed$raw),
         packages = "tidyr", analysis_type = "Reshape")
  }
}

convert_preserve <- function(parsed, dta_info) {
  list(r_code = "data_preserved <- data  # Stata: preserve",
       packages = character(), analysis_type = "Preserve")
}

convert_restore <- function(parsed, dta_info) {
  if (.s2r_restore_not(parsed)) {
    return(list(r_code = "data_preserved <- NULL  # Stata: restore, not (the data stay as they are)",
                packages = character(), analysis_type = "Restore"))
  }
  list(r_code = "data <- data_preserved  # Stata: restore",
       packages = character(), analysis_type = "Restore")
}

convert_clonevar <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "clonevar")
  # clonevar newvar = oldvar
  eq_pos <- regexpr("=", body)
  if (eq_pos > 0) {
    newvar <- trimws(substr(body, 1, eq_pos - 1))
    oldvar <- trimws(substr(body, eq_pos + 1, nchar(body)))
    r_code <- glue::glue('data${newvar} <- data${oldvar}')
  } else {
    r_code <- paste0("# clonevar: ", parsed$raw)
  }
  list(r_code = r_code, packages = character(),
       analysis_type = "Clone Variable", is_transformation = TRUE)
}

convert_xtile <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "xtile")
  # xtile newvar = oldvar, nq(N)
  eq_pos <- regexpr("=", body)
  if (eq_pos > 0) {
    newvar <- trimws(substr(body, 1, eq_pos - 1))
    oldvar <- trimws(substr(body, eq_pos + 1, nchar(body)))
    nq <- if (!is.null(parsed$options$nq) && is.character(parsed$options$nq)) {
      parsed$options$nq
    } else if (!is.null(parsed$options$nquantiles) && is.character(parsed$options$nquantiles)) {
      parsed$options$nquantiles
    } else "4"
    r_code <- glue::glue('data <- data %>% mutate({newvar} = ntile({oldvar}, {nq}))')
  } else {
    r_code <- paste0("# xtile: ", parsed$raw)
  }
  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Quantile Bin", is_transformation = TRUE)
}

convert_count_cmd <- function(parsed, dta_info) {
  # After `clear` or `drop _all` nothing is left to count.
  empty <- isTRUE(dta_info$data_state$cleared)
  rows <- .s2r_count_rows(parsed)
  if (!empty && is.null(rows)) return(convert_unsupported(parsed, dta_info))   # a wrong count is worse than none
  r_code <- paste0(".r_N <- ", if (empty) "0L" else rows, "  # Stata: r(N)\n", 'cat("Count:", .r_N, "\\n")')
  list(r_code = r_code, packages = character(), analysis_type = "Count Observations", no_data_ok = empty)
}

#' The R expression for the number of rows `count` counts, or NULL when the
#' condition or the range cannot be translated
#' @noRd
.s2r_count_rows <- function(parsed) {
  rng <- trimws(as.character(parsed$in_qualifier %||% ""))
  if_text <- trimws(as.character(parsed$if_qualifier %||% ""))
  one <- "(?:^|\\s)in\\s+(-?[0-9]+|[fFlL])\\s*$"      # `in 5`: the parser only takes out `in 5/6`
  if (!nzchar(rng)) {
    where <- if (nzchar(if_text)) if_text else trimws(as.character(parsed$body %||% ""))
    if (grepl(one, where, perl = TRUE)) {
      rng <- sub(paste0("^.*?", one), "\\1", where, perl = TRUE)
      if (nzchar(if_text)) if_text <- trimws(sub(one, "", if_text, perl = TRUE))
    }
  }
  cond <- NULL
  if (nzchar(rng)) {
    ends <- strsplit(gsub("\\s", "", tolower(rng)), "/", fixed = TRUE)[[1]]
    if (length(ends) == 1L) ends <- c(ends, ends)
    if (length(ends) != 2L || !all(grepl("^(-?[0-9]+|f|l)$", ends))) return(NULL)
    row <- vapply(ends, function(x) {        # -3 is the third row from the end
      if (x == "f") "1" else if (x %in% c("l", "-1")) "dplyr::n()" else
        if (startsWith(x, "-")) paste0("(dplyr::n() - ", as.numeric(sub("-", "", x)) - 1, ")") else x
    }, "")
    num <- suppressWarnings(as.numeric(row))
    if (any(num %in% 0) || (!anyNA(num) && num[1] > num[2])) return(NULL)   # an error in Stata
    cond <- paste0("dplyr::row_number() >= ", row[1], ", dplyr::row_number() <= ", row[2])
  }
  if (nzchar(if_text)) {
    r_if <- .s2r_missing_as_large(convert_if_qualifier(gsub("\\bmi\\(", "missing(", if_text, perl = TRUE)))
    if (is.null(r_if)) return(NULL)
    cond <- c(cond, r_if)
  }
  if (is.null(cond)) "nrow(data)" else paste0("nrow(dplyr::filter(data, ", paste(cond, collapse = ", "), "))")
}

#' Give an R condition Stata's treatment of missing values
#'
#' In Stata a missing value is larger than every number, two missing values are
#' equal, and a condition is always true or false (a missing value counts as
#' true). In R a comparison with NA is NA. Every comparison is written so that
#' it gives TRUE or FALSE. Extended missing values (.a to .z) are not told apart.
#' @return The condition as text, or NULL when it cannot be read.
#' @noRd
.s2r_missing_as_large <- function(cond) {
  ex <- tryCatch(parse(text = cond, keep.source = FALSE), error = function(e) NULL)
  if (length(ex) != 1L) return(NULL)
  never_na <- function(e) is.numeric(e) || is.character(e) || is.logical(e) && !is.na(e)
  is_na <- function(e) length(e) == 1L && is.atomic(e) && is.na(e)
  paren <- function(e) call("(", e)
  value <- function(e) {       # a comparison inside a value is 0 or 1
    if (!is.call(e)) return(e)
    if (is.symbol(e[[1]]) && as.character(e[[1]]) %in% c("<", "<=", ">", ">=", "==", "!=", "&", "|", "!")) return(truth(e))
    for (k in seq_along(e)[-1L]) if (!identical(e[[k]], quote(expr = ))) e[[k]] <- value(e[[k]])
    e
  }
  truth <- function(e) {
    f <- if (is.call(e) && is.symbol(e[[1]])) as.character(e[[1]]) else ""
    if (f == "(") return(call("(", truth(e[[2]])))
    if (f %in% c("&", "|")) return(call(f, truth(e[[2]]), truth(e[[3]])))
    if (f == "!") return(call("!", paren(truth(e[[2]]))))
    if (f %in% c("is.na", "%in%")) return(e)
    if (!f %in% c("<", "<=", ">", ">=", "==", "!=")) {
      if (is.logical(e) && !is.na(e)) return(e)
      return(paren(call("|", call("!=", value(e), 0), call("is.na", value(e)))))
    }
    a <- value(e[[2]]); b <- value(e[[3]])
    a_na <- if (is_na(a)) TRUE else if (never_na(a)) FALSE else call("is.na", a)
    b_na <- if (is_na(b)) TRUE else if (never_na(b)) FALSE else call("is.na", b)
    both <- function(x, y) if (isFALSE(x) || isFALSE(y)) FALSE else if (isTRUE(x)) y else if (isTRUE(y)) x else call("&", x, y)
    either <- function(x, y) if (isTRUE(x) || isTRUE(y)) TRUE else if (isFALSE(x)) y else if (isFALSE(y)) x else call("|", x, y)
    not <- function(x) if (is.logical(x)) !x else call("!", x)
    known <- if (is_na(a) || is_na(b)) FALSE else
      Reduce(both, list(call(f, a, b), not(a_na), not(b_na)))      # both values are there
    out <- switch(f,
      "==" = either(known, both(a_na, b_na)),
      "!=" = either(known, either(both(a_na, not(b_na)), both(not(a_na), b_na))),
      ">"  = either(known, both(a_na, not(b_na))),
      "<"  = either(known, both(not(a_na), b_na)),
      ">=" = either(known, a_na),
      "<=" = either(known, b_na))
    if (is.call(out)) paren(out) else out
  }
  out <- truth(ex[[1]])
  if (is.call(out) && identical(out[[1]], as.symbol("("))) out <- out[[2]]
  paste(trimws(deparse(out, width.cutoff = 500L)), collapse = " ")
}

convert_contract <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "contract")
  vars <- parse_varlist(body)
  if (length(vars) > 0) {
    vars_str <- paste(vars, collapse = ", ")
    r_code <- glue::glue('data <- data %>% count({vars_str})')
  } else {
    r_code <- "data <- data %>% count()"
  }
  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Contract (Frequency Collapse)", is_transformation = TRUE)
}

#' Convert Stata `expand`
#'
#' `expand exp` replaces each observation with `n` copies, where `n` is the
#' (per-row) value of `exp` — so `expand games` turns one player-referee row into
#' `games` identical rows (the dyad-game level a later model runs on; e.g. round-3
#' "CSI data Reanalysis" needs this to reach the 371,813-obs logistic). Stata:
#' when exp <= 0 or missing the observation is DROPPED; a non-integer exp is
#' truncated. R: repeat row indices by pmax(floor(n), 0). Honours an `if`
#' qualifier (rows failing the condition keep exactly one copy, as in Stata).
#' @noRd
convert_expand <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  expr <- if (length(vars) >= 1) vars[[1]] else parsed$body
  n_expr <- convert_stata_expr(as.character(expr))
  if_qual <- parsed$if_qualifier
  # Per-row copy count. Truncate toward zero and clamp missing/negatives to 0
  # (Stata drops those rows). With an `if`, rows not matching stay as 1 copy.
  # The count/if expressions reference bare column names, so evaluate them inside
  # with(data, ...) rather than the global env (otherwise `expand games` fails
  # with "object 'games' not found").
  count_expr <- if (!is.null(if_qual)) {
    r_if <- convert_if_qualifier(if_qual)
    glue::glue('ifelse({r_if}, pmax(as.integer(trunc({n_expr})), 0L), 1L)')
  } else {
    glue::glue('pmax(as.integer(trunc({n_expr})), 0L)')
  }
  r_code <- glue::glue(paste0(
    '.expand_n <- with(data, {count_expr})\n',
    '.expand_n[is.na(.expand_n)] <- 0L\n',
    'data <- data[rep(seq_len(nrow(data)), times = .expand_n), , drop = FALSE]\n',
    'rownames(data) <- NULL'
  ))
  list(r_code = r_code, packages = character(),
       analysis_type = "Expand (Duplicate Rows)", is_transformation = TRUE,
       variables = parsed$variables)
}

# Commands that put a dataset in memory (whether or not they are translated).
.S2R_LOADERS <- c("use", "sysuse", "webuse", "import", "insheet", "infile", "infix", "input", "restore")

# Other commands that put data or observations in memory.
.S2R_FILLERS <- c("append", "set obs", "insobs", "drawnorm", "simulate", "odbc", "xmluse", "fdause", "svmat", "snapshot",
                  "frame", "frames", "corr2data", "haver", "spshape2dta")

# Commands that neither read nor change the data in memory. They may stand
# between `clear` and the command that fills the memory again.
.S2R_NOT_ON_DATA <- c("set seed", "tempfile", "tempvar", "tempname", "postfile", "program", "program define",
                      "program drop", "scalar", "macro", "macro drop", "exit")

# Commands that only read the data: empty data are still empty after them.
.S2R_READ_ONLY <- c("count_cmd", "describe", "desc", "list", "assert", "confirm", "summarize", "tabulate", "codebook")

#' Does this command empty the data in memory? (`clear`, `clear all`, `drop _all`, not `clear matrix`;
#' `clear _all` is an error and clears nothing)
#' @noRd
.s2r_empties_data <- function(cmd) {
  txt <- .s2r_strip_prefixes(paste(as.character(cmd$raw %||% ""), collapse = " "))
  (identical(cmd$command_type, "clear") &&
     !grepl("^clear\\s+(mata|matrix|results|programs|ado|rngstream|collect|_all)\\b", txt, perl = TRUE)) ||
    (identical(cmd$command_type, "drop") && grepl("^drop\\s+(_all|\\*)\\s*$", txt, perl = TRUE))
}

#' Is this one of those, or a form of a command that leaves the data alone?
#' (`label variable` and `matrix accum` do work on the data.)
#' @noRd
.s2r_not_on_data <- function(cmd) {
  if (cmd$command_type %in% c(setdiff(.S2R_NO_RESULT_COMMANDS, c("preserve", "restore")), .S2R_NOT_ON_DATA)) return(TRUE)
  txt <- .s2r_strip_prefixes(paste(as.character(cmd$raw %||% ""), collapse = " "))
  grepl(paste0("^(est(imates)?\\s+(clear|drop|store|sto|restore|dir|table|replay|stats|save|use)\\b",
               "|la(b|be|bel)?\\s+(de|def|defi|defin|define|drop|dir|list|save)\\b",
               "|gr(a|ap|aph)?\\s+(drop|close|dir|set)\\b",
               "|mat(r|ri|rix)?\\s+(?!(accum|vecaccum|glsaccum|opaccum|score)\\b))"), txt, perl = TRUE)
}

#' The R code for the number in `set obs #`, or NULL when it cannot be translated
#' @noRd
.s2r_set_obs_n <- function(cmd) {
  n <- trimws(sub("^set\\s+obs\\b", "", trimws(as.character(cmd$body %||% "")), ignore.case = TRUE))
  n <- sub("^`=\\s*(.*)'$", "\\1", n)
  if (grepl("^[0-9]+$", n)) return(n)
  if (grepl("\\b_N\\b", n, perl = TRUE) && grepl("^[-+*/() 0-9]+$", gsub("\\b_N\\b", "", n, perl = TRUE)) &&
      !inherits(try(parse(text = gsub("_N", "N", n, fixed = TRUE)), silent = TRUE), "try-error")) {
    return(gsub("\\b_N\\b", "NROW(data)", n, perl = TRUE))
  }
  NULL
}

#' What each command does to the data in memory, one logical vector per question
#'
#' @return list(fills = puts a dataset in memory in Stata, real = its R code does
#'   so too, empties = clears the data, read_only = reads them and no more,
#'   not_on_data = leaves the data alone).
#' @noRd
.s2r_data_flags <- function(commands, types) {
  is_true <- function(f) vapply(commands, function(x) isTRUE(f(x)), logical(1))
  list(fills = sub("[:,]+$", "", types) %in% c(.S2R_LOADERS, .S2R_FILLERS),
       # `append` on empty memory loads its file (convert_append)
       real = types %in% c(setdiff(.S2R_LOADERS, SKIP_COMMANDS), "append") |
         is_true(function(x) identical(x$command_type, "set obs") && !is.null(.s2r_set_obs_n(x))),
       empties = is_true(.s2r_empties_data),
       read_only = types %in% .S2R_READ_ONLY,
       not_on_data = is_true(function(x) !is.null(x$command_type) && .s2r_not_on_data(x)))
}

#' What the .do file has done to the data in memory before command `i`
#'
#' The R code does not carry out `clear`. That is harmless when the next command
#' on the data replaces them anyway; otherwise the old rows stay in use.
#' A loader without R code (`sysuse`, `import`, ...) replaces nothing in the
#' report, so a `clear` before it still leaves the old rows in use.
#' @return list(loaded = a command before `i` loaded or created data in Stata,
#'   has_data = the R code has data from a command before `i` or from the user,
#'   cleared = they were emptied since, and no command that could have put data
#'   in memory again stands in between, clear_lost = command `i` is a `clear`
#'   after which the R code still works on the old data).
#' @noRd
.s2r_data_state <- function(flags, i, given = FALSE) {
  before <- seq_len(i - 1L)
  fills <- which(flags$fills[before])
  empties <- which(flags$empties[before])
  lost <- FALSE
  if (flags$empties[i] && (given || length(fills) > 0L)) {
    after <- which(!flags$not_on_data)
    after <- after[after > i]
    lost <- length(after) > 0L && !flags$real[after[1L]]
  }
  list(loaded = length(fills) > 0L,
       has_data = given || any(flags$real[before]),
       cleared = length(empties) > 0L && all((flags$not_on_data | flags$empties | flags$read_only)[before[before > max(empties)]]),
       clear_lost = lost)
}

#' Convert Stata `set obs #`
#'
#' Adds rows up to `#`. In the added rows every variable is missing ("" for
#' text, as in a .dta file), and types, value labels and variable labels stay.
#' Stata refuses a number below the current one; the R code stops there too.
#' The number may also be an inline expression of `_N`, such as `=_N+1'.
#' @noRd
convert_set_obs <- function(parsed, dta_info) {
  n_code <- .s2r_set_obs_n(parsed)
  if (is.null(n_code)) return(convert_unsupported(parsed, dta_info))
  state <- dta_info$data_state
  start <- "data <- data.frame(row.names = seq_len(.n_obs))"
  no_data <- if (isTRUE(state$loaded)) 'stop("set obs: no data are loaded")' else start
  r_code <- if (isTRUE(state$cleared)) {
    paste0(".n_obs <- ", gsub("NROW(data)", "0", n_code, fixed = TRUE), "  # the data were cleared before\n", start)
  } else {
    paste0(
      ".n_obs <- ", n_code, "\n",
      "if (!is.data.frame(data) || (ncol(data) == 0 && nrow(data) == 0)) {\n",
      "  ", no_data, "\n",
      "} else if (.n_obs < nrow(data)) {\n",
      '  stop("set obs ", .n_obs, ": the data already have ", nrow(data), " observations; Stata does not reduce them")\n',
      "} else if (.n_obs > nrow(data)) {\n",
      "  .old <- data\n",
      "  .added <- seq_len(.n_obs) > nrow(.old)\n",
      "  data <- .old[ifelse(.added, NA_integer_, seq_len(.n_obs)), , drop = FALSE]\n",
      "  rownames(data) <- NULL\n",
      "  for (.v in seq_along(data)) {\n",
      '    if (is.character(data[[.v]])) data[[.v]][.added] <- ""  # missing text in Stata\n',
      "    attributes(data[[.v]]) <- attributes(.old[[.v]])        # keep the labels\n",
      "  }\n",
      "}")
  }
  list(r_code = r_code, packages = character(), analysis_type = "Set Observations", is_transformation = TRUE)
}

convert_duplicates <- function(parsed, dta_info) {
  body <- parsed$body
  if (grepl("drop", body, ignore.case = TRUE)) {
    r_code <- "data <- data %>% distinct()"
  } else if (grepl("tag", body, ignore.case = TRUE)) {
    r_code <- "data <- data %>% mutate(.dup_tag = duplicated(.) | duplicated(., fromLast = TRUE))"
  } else {
    r_code <- paste0("# duplicates: ", body)
  }
  list(r_code = r_code, packages = "dplyr", analysis_type = "Duplicates")
}

convert_xtset <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) {
    return(list(r_code = "# xtset without variables: it shows or clears the setting, no panel variable is named",
                packages = character(), analysis_type = "Panel Setup"))
  }
  panel_var <- vars[1]
  time_var <- if (length(vars) > 1) vars[2] else "time"

  r_code <- glue::glue('
# Panel data setup (Stata: xtset {panel_var} {time_var})
panel_var <- "{panel_var}"
time_var <- "{time_var}"
')

  list(r_code = r_code, packages = character(),
       analysis_type = "Panel Setup", variables = parsed$variables)
}

convert_tsset <- function(parsed, dta_info) {
  convert_xtset(parsed, dta_info)
}

# ==============================================================================
# LABEL CONVERTERS (mostly informational)
# ==============================================================================

convert_label_variable <- function(parsed, dta_info) {
  var <- parsed$variables$variable
  label <- parsed$variables$label_text
  # If macro expansion left placeholders behind, var can be "*" or contain
  # backticks / `'` / brackets — emitting `attr(data$*, ...)` would break the
  # chunk parse. Fall back to a comment so the rest of the doc still renders.
  if (!is_valid_r_ident(var)) {
    raw_str <- if (is.null(parsed$raw)) "" else as.character(parsed$raw)
    r_code <- paste0(
      '# NOTE [STATA]: `label variable` target was not a static identifier ',
      '(possibly an unexpanded macro from a `foreach` loop). Original: ',
      gsub("[\r\n]+", " ", raw_str)
    )
  } else {
    # esc_r_string(): escaping the quote alone left a backslash in the label
    # free to end the string.
    label_str <- if (is.null(label)) "" else as.character(label)
    label_lit <- esc_r_string(label_str)
    r_code <- glue::glue('attr(data${var}, "label") <- {label_lit}')
  }
  list(r_code = r_code, packages = character(), analysis_type = "Label Variable",
       is_transformation = TRUE)
}

convert_label_values <- function(parsed, dta_info) {
  list(r_code = paste0("# label values: ", parsed$raw, " (value labels preserved from .dta)"),
       packages = character(), analysis_type = "Label Values", skip = TRUE)
}

convert_label_define <- function(parsed, dta_info) {
  list(r_code = paste0("# label define: ", parsed$raw, " (handled in R via factor levels)"),
       packages = character(), analysis_type = "Label Define", skip = TRUE)
}

convert_label_generic <- function(parsed, dta_info) {
  list(r_code = paste0("# label: ", substr(parsed$raw, 1, 80), " (labels preserved from .dta)"),
       packages = character(), analysis_type = "Label", skip = TRUE)
}

# ==============================================================================
# REGRESSION CONVERTERS (fixest-based)
# ==============================================================================

convert_regress <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent

  if (is.null(depvar)) {
    return(list(r_code = "# regress: no dependent variable specified",
                packages = "fixest", analysis_type = "OLS Regression"))
  }

  formula_str <- build_formula_str(depvar, indvars)
  vcov <- get_vcov_spec(parsed$options)

  # Build fixest call
  args <- paste0('data = data')
  if (!is.null(vcov)) args <- paste0(args, ', ', vcov)

  # Handle if-qualifier via subset
  subset_expr <- NULL
  if (!is.null(parsed$if_qualifier)) {
    r_if <- convert_if_qualifier(parsed$if_qualifier)
    if (!is.null(r_if)) {
      args <- paste0(args, ',\n  subset = ~(', r_if, ')')
    }
  }

  r_code <- glue::glue('model <- fixest::feols({formula_str},\n  {args}\n)\nsummary(model)')

  list(r_code = r_code, packages = "fixest",
       analysis_type = "OLS Regression", variables = parsed$variables)
}

convert_reghdfe <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  absorb_vars <- parsed$variables$absorb
  cluster_vars <- parsed$variables$cluster

  if (is.null(depvar)) {
    return(list(r_code = "# reghdfe: no dependent variable",
                packages = "fixest", analysis_type = "Fixed Effects Regression"))
  }

  # Build formula with fixed effects
  fe_str <- if (length(absorb_vars) > 0) {
    paste0(" | ", paste(absorb_vars, collapse = " + "))
  } else ""

  formula_str <- paste0(depvar, " ~ ", paste(indvars, collapse = " + "), fe_str)

  # Clustering
  cluster_arg <- ""
  if (length(cluster_vars) > 0) {
    cluster_arg <- paste0(', cluster = ~', paste(cluster_vars, collapse = " + "))
  }

  r_code <- glue::glue('model <- fixest::feols({formula_str},\n  data = data{cluster_arg}\n)\nsummary(model)')

  list(r_code = r_code, packages = "fixest",
       analysis_type = "Fixed Effects Regression (reghdfe)", variables = parsed$variables)
}

convert_areg <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  absorb_var <- parsed$variables$absorb

  formula_str <- build_formula_str(depvar, indvars)
  if (!is.null(absorb_var)) {
    formula_str <- paste0(formula_str, " | ", absorb_var)
  }

  vcov <- get_vcov_spec(parsed$options)
  vcov_arg <- if (!is.null(vcov)) paste0(", ", vcov) else ""

  r_code <- glue::glue('model <- fixest::feols({formula_str},\n  data = data{vcov_arg}\n)\nsummary(model)')

  list(r_code = r_code, packages = "fixest",
       analysis_type = "Absorbed Regression", variables = parsed$variables)
}

convert_xtreg <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent

  is_fe <- isTRUE(parsed$options$fe)
  is_re <- isTRUE(parsed$options$re)

  formula_str <- build_formula_str(depvar, indvars)
  vcov <- get_vcov_spec(parsed$options)
  vcov_arg <- if (!is.null(vcov)) paste0(", ", vcov) else ""

  # Q2a: consume xtset binding so we emit the ACTUAL panel column (e.g., `nr`)
  # instead of a literal `panel_var` token that fixest treats as a missing
  # column. State is threaded via dta_info$xtset_state from convert_all_commands.
  xtset_state <- if (is.list(dta_info)) dta_info$xtset_state else NULL
  panel_var_name <- if (!is.null(xtset_state) && !is.null(xtset_state$panel_var)) {
    xtset_state$panel_var
  } else {
    # No xtset seen — fall back to the runtime variable bound in the xtset chunk.
    NULL
  }
  time_var_name <- if (!is.null(xtset_state) && !is.null(xtset_state$time_var)) {
    xtset_state$time_var
  } else {
    NULL
  }

  # plm requires explicit panel index. Use plm for both FE (within) and RE
  # (random); this avoids fixest's NSE pitfalls with the panel column name.
  if (is_fe) {
    if (!is.null(panel_var_name)) {
      idx_arg <- if (!is.null(time_var_name)) {
        sprintf('index = c("%s", "%s")', panel_var_name, time_var_name)
      } else {
        sprintf('index = "%s"', panel_var_name)
      }
      r_code <- glue::glue(
        '# Fixed-effects panel model (Stata xtreg ... , fe -> plm within)\n',
        'model <- plm::plm({formula_str},\n',
        '  data = data, {idx_arg}, model = "within"\n',
        ')\nsummary(model)'
      )
    } else {
      # Defensive fallback when xtset was not declared upstream — keep the
      # runtime panel_var symbol so the chunk doesn't error out at convert time.
      r_code <- glue::glue(
        '# Fixed-effects panel model (no xtset seen; using runtime panel_var)\n',
        'model <- plm::plm({formula_str},\n',
        '  data = data, index = panel_var, model = "within"\n',
        ')\nsummary(model)'
      )
    }
  } else if (is_re) {
    if (!is.null(panel_var_name)) {
      idx_arg <- if (!is.null(time_var_name)) {
        sprintf('index = c("%s", "%s")', panel_var_name, time_var_name)
      } else {
        sprintf('index = "%s"', panel_var_name)
      }
      r_code <- glue::glue(
        '# Random-effects panel model (Stata xtreg ... , re -> plm random)\n',
        'model <- plm::plm({formula_str},\n',
        '  data = data, {idx_arg}, model = "random"\n',
        ')\nsummary(model)'
      )
    } else {
      r_code <- glue::glue(
        '# Random-effects panel model (no xtset seen; using runtime panel_var/time_var)\n',
        'model <- plm::plm({formula_str},\n',
        '  data = data, index = c(panel_var, time_var), model = "random"\n',
        ')\nsummary(model)'
      )
    }
  } else {
    # Default xtreg without fe/re option: Stata defaults to GLS random-effects,
    # but historically we treated it as FE. Keep FE default for back-compat.
    if (!is.null(panel_var_name)) {
      idx_arg <- if (!is.null(time_var_name)) {
        sprintf('index = c("%s", "%s")', panel_var_name, time_var_name)
      } else {
        sprintf('index = "%s"', panel_var_name)
      }
      r_code <- glue::glue(
        '# Panel model (xtreg default -> plm within)\n',
        'model <- plm::plm({formula_str},\n',
        '  data = data, {idx_arg}, model = "within"\n',
        ')\nsummary(model)'
      )
    } else {
      r_code <- glue::glue(
        '# Panel model (no xtset seen; using runtime panel_var)\n',
        'model <- plm::plm({formula_str},\n',
        '  data = data, index = panel_var, model = "within"\n',
        ')\nsummary(model)'
      )
    }
  }

  list(r_code = r_code, packages = c("plm"),
       analysis_type = "Panel Regression", variables = parsed$variables,
       approximation = if (!is_fe && !is_re) {
         "xtreg without fe or re: Stata fits the random-effects (GLS) model; the R code fits the fixed-effects (within) model"
       } else NULL)
}

#' Convert Stata mixed (mixed-effects linear) to lme4::lmer
#' @param parsed Parsed Stata command object
#' @param dta_info DTA file information
#' @keywords internal
convert_mixed <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent %||% character()

  if (is.null(depvar)) {
    return(list(r_code = paste0("# mixed: could not parse - ", parsed$raw),
                packages = "lme4", analysis_type = "Mixed-Effects Model"))
  }

  # Build formula from raw command — Stata mixed syntax:
  # mixed depvar indvars || group: [random_effects]
  raw <- parsed$raw
  # Extract random effects part (after ||)
  re_parts <- strsplit(raw, "\\|\\|")[[1]]

  if (length(re_parts) >= 2) {
    # Parse random effects: group: [re_vars]
    re_spec <- trimws(re_parts[2])
    re_match <- regmatches(re_spec, regexec("^(\\S+)\\s*:\\s*(.*)", re_spec))[[1]]
    if (length(re_match) >= 3) {
      group_var <- trimws(re_match[2])
      re_vars <- trimws(re_match[3])
      # Remove trailing options (after comma)
      re_vars <- sub(",.*$", "", re_vars)
      re_vars <- trimws(re_vars)
      if (nchar(re_vars) > 0 && re_vars != "") {
        re_formula <- paste0("(", re_vars, " | ", group_var, ")")
      } else {
        re_formula <- paste0("(1 | ", group_var, ")")
      }
    } else {
      # Just group name, no colon
      group_var <- sub(",.*$", "", re_spec)
      group_var <- trimws(group_var)
      re_formula <- paste0("(1 | ", group_var, ")")
    }

    # Handle multiple random effects (||group2:)
    if (length(re_parts) >= 3) {
      for (k in 3:length(re_parts)) {
        re_spec2 <- trimws(re_parts[k])
        re_match2 <- regmatches(re_spec2, regexec("^(\\S+)\\s*:\\s*(.*)", re_spec2))[[1]]
        if (length(re_match2) >= 3) {
          g2 <- trimws(re_match2[2])
          rv2 <- trimws(re_match2[3])
          rv2 <- sub(",.*$", "", rv2)
          rv2 <- trimws(rv2)
          if (nchar(rv2) > 0 && rv2 != "") {
            re_formula <- paste0(re_formula, " + (", rv2, " | ", g2, ")")
          } else {
            re_formula <- paste0(re_formula, " + (1 | ", g2, ")")
          }
        }
      }
    }
  } else {
    re_formula <- "(1 | group)"
  }

  # Convert factor variable notation (i.var → factor(var))
  r_vars <- if (length(indvars) > 0) sapply(indvars, convert_factor_var) else character()
  fixed_str <- if (length(r_vars) > 0) paste(r_vars, collapse = " + ") else "1"
  formula_str <- paste0(depvar, " ~ ", fixed_str, " + ", re_formula)

  r_code <- glue::glue('model <- lme4::lmer({formula_str},\n  data = data\n)\nsummary(model)')

  list(r_code = r_code, packages = "lme4",
       analysis_type = "Mixed-Effects Model", variables = parsed$variables)
}

#' Convert Stata melogit (mixed-effects logistic) to lme4::glmer
#' @param parsed Parsed Stata command object
#' @param dta_info DTA file information
#' @keywords internal
convert_melogit <- function(parsed, dta_info) {
  result <- convert_mixed(parsed, dta_info)
  # Change lmer to glmer with binomial family
  result$r_code <- sub("lme4::lmer\\(", "lme4::glmer(", result$r_code)
  result$r_code <- sub("data = data\n\\)", "data = data,\n  family = binomial\n)", result$r_code)
  result$analysis_type <- "Mixed-Effects Logistic Model"
  result
}

#' Convert Stata meprobit (mixed-effects probit) to lme4::glmer
#' @param parsed Parsed Stata command object
#' @param dta_info DTA file information
#' @keywords internal
convert_meprobit <- function(parsed, dta_info) {
  result <- convert_mixed(parsed, dta_info)
  result$r_code <- sub("lme4::lmer\\(", "lme4::glmer(", result$r_code)
  result$r_code <- sub("data = data\n\\)", "data = data,\n  family = binomial(link = \"probit\")\n)", result$r_code)
  result$analysis_type <- "Mixed-Effects Probit Model"
  result
}

#' Skip cosmetic graph styling commands
#' @param parsed Parsed Stata command object
#' @param dta_info DTA file information
#' @keywords internal
convert_skip_cosmetic <- function(parsed, dta_info) {
  list(r_code = paste0("# ", parsed$raw, " (graph styling, skipped)"),
       packages = character(), analysis_type = "Graph Style", skip = TRUE)
}

convert_ivregress <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  exog <- parsed$variables$exogenous
  endog <- parsed$variables$endogenous
  instruments <- parsed$variables$instruments

  if (is.null(depvar)) {
    return(list(r_code = "# ivregress: no dependent variable",
                packages = "fixest", analysis_type = "IV Regression"))
  }

  # fixest IV syntax: y ~ exog | endog ~ instruments.
  # Translate Stata factor-variable notation (i./c./##/#) on EVERY term group —
  # otherwise `ivregress 2sls y (c.x##c.z = i.cond w)` emits `c.x##c.z` verbatim
  # into the feols formula and the render fails with `unexpected symbol`.
  fv <- function(vars) vapply(vars, convert_factor_var, character(1))
  exog_str <- if (length(exog) > 0) paste(fv(exog), collapse = " + ") else "1"
  endog_str <- paste(fv(endog), collapse = " + ")
  inst_str <- paste(fv(instruments), collapse = " + ")

  formula_str <- paste0(depvar, " ~ ", exog_str, " | ", endog_str, " ~ ", inst_str)

  vcov <- get_vcov_spec(parsed$options)
  vcov_arg <- if (!is.null(vcov)) paste0(", ", vcov) else ""

  r_code <- glue::glue('model <- fixest::feols({formula_str},\n  data = data{vcov_arg}\n)\nsummary(model)')

  estimator <- regmatches(paste(as.character(parsed$raw), collapse = " "),
                          regexpr("\\bivregress\\s+[A-Za-z0-9]+", paste(as.character(parsed$raw), collapse = " "), perl = TRUE))
  estimator <- tolower(sub("^ivregress\\s+", "", estimator))
  list(r_code = r_code, packages = "fixest",
       analysis_type = "IV Regression", variables = parsed$variables,
       approximation = if (length(estimator) == 1L && !estimator %in% "2sls") {
         paste0("ivregress ", estimator, ": the R code fits two-stage least squares (fixest::feols), not the ", estimator, " estimator")
       } else NULL)
}

convert_ivreg2 <- function(parsed, dta_info) {
  convert_ivregress(parsed, dta_info)
}

# ==============================================================================
# BINARY / MULTINOMIAL CONVERTERS
# ==============================================================================

# Stata's logit/probit/logistic BINARISE the dependent variable: the outcome is
# taken as 0 vs non-zero (any nonzero value is a "success"). R's
# glm(family = binomial) instead REQUIRES y in [0,1] and errors ("y values must
# be 0 <= y <= 1") on a count outcome such as `redcards` (0,1,2,...) — which
# silently produced NO model output (round-3 "CSI data Reanalysis"). Wrap the DV
# as `as.integer(dv != 0)` so it matches Stata and is a no-op for an already-0/1
# outcome. Applied only to the LHS; the RHS keeps its factor/continuous terms.
#' @noRd
.binarise_logit_formula <- function(depvar, indvars) {
  bin_dv <- paste0("as.integer(", depvar, " != 0)")
  build_formula_str(bin_dv, indvars)
}

convert_logit <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  formula_str <- .binarise_logit_formula(depvar, indvars)

  r_code <- glue::glue('model <- glm({formula_str},\n  data = data, family = binomial(link = "logit")\n)\nsummary(model)')

  list(r_code = r_code, packages = "stats",
       analysis_type = "Logistic Regression", variables = parsed$variables)
}

convert_probit <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  formula_str <- .binarise_logit_formula(depvar, indvars)

  r_code <- glue::glue('model <- glm({formula_str},\n  data = data, family = binomial(link = "probit")\n)\nsummary(model)')

  list(r_code = r_code, packages = "stats",
       analysis_type = "Probit Regression", variables = parsed$variables)
}

convert_logistic_cmd <- function(parsed, dta_info) {
  # Stata 'logistic' reports odds ratios by default
  result <- convert_logit(parsed, dta_info)
  result$r_code <- paste0(result$r_code, '\n\n# Odds ratios (Stata logistic default)\nexp(coef(model))')
  result$analysis_type <- "Logistic Regression (Odds Ratios)"
  result
}

convert_ologit <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  formula_str <- build_formula_str(depvar, indvars)

  r_code <- glue::glue('model <- MASS::polr({formula_str},\n  data = data, method = "logistic"\n)\nsummary(model)')

  list(r_code = r_code, packages = "MASS",
       analysis_type = "Ordered Logit", variables = parsed$variables)
}

convert_oprobit <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  formula_str <- build_formula_str(depvar, indvars)

  r_code <- glue::glue('model <- MASS::polr({formula_str},\n  data = data, method = "probit"\n)\nsummary(model)')

  list(r_code = r_code, packages = "MASS",
       analysis_type = "Ordered Probit", variables = parsed$variables)
}

convert_mlogit <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  formula_str <- build_formula_str(depvar, indvars)

  r_code <- glue::glue('# Multinomial logit\ndata${depvar} <- as.factor(data${depvar})\nmodel <- nnet::multinom({formula_str}, data = data)\nsummary(model)')

  list(r_code = r_code, packages = "nnet",
       analysis_type = "Multinomial Logit", variables = parsed$variables)
}

convert_tobit <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  formula_str <- build_formula_str(depvar, indvars)

  ll <- if (!is.null(parsed$options$ll) && is.character(parsed$options$ll)) {
    parsed$options$ll
  } else "0"
  ul <- parsed$options$ul

  left_arg <- ll
  right_arg <- if (!is.null(ul) && is.character(ul)) ul else "Inf"

  r_code <- glue::glue('model <- AER::tobit({formula_str},\n  data = data, left = {left_arg}, right = {right_arg}\n)\nsummary(model)')

  list(r_code = r_code, packages = "AER",
       analysis_type = "Tobit Regression", variables = parsed$variables)
}

convert_poisson <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  formula_str <- build_formula_str(depvar, indvars)

  vcov <- get_vcov_spec(parsed$options)

  if (!is.null(vcov)) {
    # Use fixest for Poisson with robust/clustered SE
    vcov_arg <- paste0(", ", vcov)
    r_code <- glue::glue('model <- fixest::fepois({formula_str},\n  data = data{vcov_arg}\n)\nsummary(model)')
    list(r_code = r_code, packages = "fixest",
         analysis_type = "Poisson Regression", variables = parsed$variables)
  } else {
    r_code <- glue::glue('model <- glm({formula_str},\n  data = data, family = poisson()\n)\nsummary(model)')
    list(r_code = r_code, packages = "stats",
         analysis_type = "Poisson Regression", variables = parsed$variables)
  }
}

convert_nbreg <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  formula_str <- build_formula_str(depvar, indvars)

  r_code <- glue::glue('model <- MASS::glm.nb({formula_str},\n  data = data\n)\nsummary(model)')

  list(r_code = r_code, packages = "MASS",
       analysis_type = "Negative Binomial Regression", variables = parsed$variables)
}

# ==============================================================================
# DESCRIPTIVE CONVERTERS
# ==============================================================================

# Stata `display`/`di` of a numeric expression -> cat() the value. Returns NULL
# for pure-string / formatted-text messages (`display "..."`, `display as text
# ...`) so the caller falls through to the silent-skip path. Handles the common
# `display <scalar-or-var-arithmetic>` result line (round-3 CSI:
# `display rc_black / rc_white` -> 1.3253663).
convert_display <- function(parsed, dta_info) {
  body <- trimws(parsed$body %||% "")
  # `display` is not in the extract_variables() switch, so parsed$body still
  # carries the leading keyword — strip `display`/`disp`/`di`/`dis` here.
  body <- sub("^(?i)(display|disp|dis|di)\\b\\s*", "", body, perl = TRUE)
  # Strip a leading display sub-directive (as text|result|error|input + optional
  # style) that carries no value on its own.
  body <- sub("^(?i)(as\\s+\\w+\\s*)+", "", body, perl = TRUE)
  body <- trimws(body)
  if (!nzchar(body)) return(NULL)
  # Any quoted string in the body means this is a (possibly value-interpolated)
  # message; we can't cleanly render `display "text: " x` as a single R
  # expression, so skip it as a message rather than emit broken R.
  if (grepl('"', body, fixed = TRUE)) return(NULL)
  # Skip display of formatting tokens / macros we can't resolve as a value.
  if (grepl("^[`\\\\]|^_(skip|col|dup|newline|n|char)\\b", body, perl = TRUE)) return(NULL)
  # Skip post-estimation coefficient/matrix references we cannot resolve without
  # tracking the last fitted model's coefficient vector: Stata `_b[name]`,
  # `_se[name]`, `_coef[name]`, and `e(...)` saved results. `_b[2.sex]` would
  # otherwise be emitted as the literal token `_b` (an invalid R identifier —
  # names cannot start with `_`), breaking `parse()` and nuking the chunk
  # (round-3 part3_savedresults: 4x, rohlfing has `_b`-free but multi-expr cases).
  if (grepl("(?<![A-Za-z0-9._])_(b|se|coef)\\s*\\[|\\be\\s*\\(", body, perl = TRUE)) return(NULL)
  # Must contain something evaluable (a digit or identifier).
  if (!grepl("[0-9A-Za-z]", body)) return(NULL)

  # Stata `display exp1 exp2 exp3` concatenates several space-separated
  # expressions in the output (e.g. `display conb conse conb/conse`). Each is its
  # own R expression; joining them with the raw space yields `with(data, conb
  # conse ...)` which is a syntax error. Split the body into top-level
  # whitespace-separated expressions (respecting () and [] nesting, so
  # `conb/conse` and `f(a b)` stay intact), convert each, and cat them
  # space-separated to mirror Stata's concatenated display. A single expression
  # falls through this loop unchanged.
  exprs <- .split_display_exprs(body)
  r_exprs <- Filter(nzchar, vapply(exprs, function(e) {
    ce <- convert_stata_expr(e)
    if (is.null(ce)) "" else ce
  }, character(1)))
  if (length(r_exprs) == 0) return(NULL)

  # Evaluate each against `data` so bare variable names (Stata `display var`
  # shows var[1]) resolve; scalars recycle harmlessly. Take [1] to mirror Stata's
  # scalar display, and guard so a parse/eval failure degrades to a note rather
  # than nuking the chunk. Multiple expressions are cat()'d on one line, space-
  # separated, matching Stata's concatenated display output.
  disp_lines <- vapply(seq_along(r_exprs), function(i) {
    # A saved result that is not there is an error with its own message, not "(?)".
    form <- if (grepl("(?<![A-Za-z0-9_.])\\.r_", r_exprs[[i]], perl = TRUE)) {
      '.disp{i} <- suppressWarnings(with(data, {re}))'
    } else {
      '.disp{i} <- tryCatch(suppressWarnings(with(data, {re})), error = function(e) NULL)'
    }
    glue::glue(form, i = i, re = r_exprs[[i]])
  }, character(1))
  parts <- paste0(
    'if (is.null(.disp', seq_along(r_exprs), ')) "(?)" else format(.disp',
    seq_along(r_exprs), '[[1]])'
  )
  r_code <- paste0(
    paste(disp_lines, collapse = "\n"), "\n",
    "cat(", paste(parts, collapse = ", "), ', "\\n")'
  )
  list(r_code = r_code, packages = character(),
       analysis_type = "Display", variables = parsed$variables)
}

#' Split a Stata `display` body into top-level space-separated expressions.
#'
#' Stata's `display` takes several expressions separated by spaces and prints
#' them concatenated (e.g. `display conb conse conb/conse` -> three values). But
#' whitespace is NOT a reliable delimiter on its own: `display rc_black /
#' rc_white` is a SINGLE division expression whose operator happens to be
#' space-padded. So this:
#'   1. splits on whitespace that is not inside `()`/`[]`, then
#'   2. re-joins adjacent tokens whenever a binary operator sits on the boundary
#'      (a lone-operator token, or a token that ends / the next that begins with
#'      a binary operator), reconstructing operator-padded expressions.
#' The net effect: `conb conse conb/conse` -> 3 tokens; `rc_black / rc_white` ->
#' 1 token; `a+b c` -> `a+b`, `c`. Quoted strings never reach here
#' (convert_display skips any body containing a `"`).
#'
#' @param body character(1) — the display body with the leading keyword stripped.
#' @return character vector of top-level expressions (trimmed, non-empty).
#' @keywords internal
.split_display_exprs <- function(body) {
  chars <- strsplit(body, "", fixed = TRUE)[[1]]
  depth <- 0L
  raw <- character(0)
  cur <- character(0)
  flush <- function() {
    tok <- trimws(paste(cur, collapse = ""))
    if (nzchar(tok)) raw[[length(raw) + 1L]] <<- tok
    cur <<- character(0)
  }
  for (ch in chars) {
    if (ch == "(" || ch == "[") depth <- depth + 1L
    else if (ch == ")" || ch == "]") depth <- max(0L, depth - 1L)
    if (depth == 0L && grepl("\\s", ch, perl = TRUE)) flush()
    else cur[[length(cur) + 1L]] <- ch
  }
  flush()
  if (length(raw) <= 1L) return(raw)

  # Merge tokens across a space-padded binary operator. A boundary between
  # tokens t[i] and t[i+1] is NOT a real expression split if t[i] ends with a
  # binary operator OR t[i+1] starts with one (or is a lone operator). Stata's
  # `/` `*` `+` `-` `^` and comparison/logical operators are all binary here;
  # a leading unary `-`/`+`/`!` on a fresh token (e.g. `-x`) is rare in display
  # and still safely merges to the previous value.
  op_end   <- "[-+*/^<>=&|!~]\\s*$"
  op_start <- "^\\s*[-+*/^<>=&|!~]"
  merged <- character(0)
  for (tok in raw) {
    if (length(merged) > 0L &&
        (grepl(op_end, merged[[length(merged)]], perl = TRUE) ||
         grepl(op_start, tok, perl = TRUE))) {
      merged[[length(merged)]] <- paste(merged[[length(merged)]], tok)
    } else {
      merged[[length(merged) + 1L]] <- tok
    }
  }
  merged
}

convert_summarize <- function(parsed, dta_info) {
  vars <- parsed$variables$all

  # Stata varlists may contain `*`/`?` wildcards (e.g. `summarize tot*`);
  # translate them to tidyselect so the generated select() parses. A bare
  # `summarize` describes every variable, so it takes the same table path.
  sel_str <- if (length(vars) == 0) "everything()" else varlist_to_select_str(vars)

  # `summarize` honors `if`/`in` — `sum y if x==1` describes only the subset.
  # The previous code always summarized the FULL frame, so a following r(mean)
  # reference reflected the wrong sample. Read from the qualifier-filtered frame;
  # .analysis_data_expr() returns plain `data` when there is no qualifier.
  data_expr <- .analysis_data_expr(parsed)

  # Capture Stata saved results r(mean)/r(N)/r(sd)/r(min)/r(max)/r(sum)/r(Var)
  # into module-level `.r_*` scalars so a later `gen v = r(mean)` / `display
  # r(mean)` resolves (convert_stata_expr rewrites r(<x>) -> .r_<x>). Without this
  # `gen rc_black = r(mean)` emitted a bare `r(mean)` that errored and — since it
  # is `data <- data %>% mutate(...)` — nulled the frame, cascading into every
  # later analysis (round-3 CSI PR computation). Stata sets r() from the LAST
  # variable of the varlist, so key off vars[last]. All chunks run in one
  # environment, so a plain <- reaches the chunk that reads r(mean); `<<-` put
  # the values in the session, where the next report found them. A wildcard
  # (`sum tot*`) or a bare `summarize` can't map to one column statically, so
  # the last selected column is taken at runtime. Stats are computed only when
  # the column exists AND is numeric (otherwise `.r_*` are NA, no warnings).
  # paste0 (NOT glue) so the `[[ ]]`/`{}` braces stay literal.
  last_var <- if (length(vars) > 0) vars[length(vars)] else NULL
  many <- is.null(last_var) || grepl("[*?]|^_all$|-", last_var)
  saved <- paste0(
    "# Stata saved results r() from the summarize above (last variable",
    if (many) "" else paste0(": ", last_var), ")\n",
    ".r_col <- tryCatch(", if (many) {
      paste0("rev(as.list(dplyr::select(", data_expr, ", ", sel_str, ")))[[1]]")
    } else {
      paste0("(", data_expr, ")[[\"", last_var, "\"]]")
    }, ", error = function(e) NULL)\n",
    "if (is.numeric(.r_col)) {\n",
    "  .r_N <- sum(!is.na(.r_col)); .r_mean <- mean(.r_col, na.rm = TRUE)\n",
    "  .r_sd <- stats::sd(.r_col, na.rm = TRUE); .r_Var <- stats::var(.r_col, na.rm = TRUE)\n",
    "  .r_min <- suppressWarnings(min(.r_col, na.rm = TRUE))\n",
    "  .r_max <- suppressWarnings(max(.r_col, na.rm = TRUE)); .r_sum <- sum(.r_col, na.rm = TRUE)\n",
    "} else { .r_N <- NA_real_; .r_mean <- NA_real_; .r_sd <- NA_real_; .r_Var <- NA_real_; .r_min <- NA_real_; .r_max <- NA_real_; .r_sum <- NA_real_ }"
  )

  # The table is PRINTED explicitly: the chunk is wrapped in tryCatch({ ... }) and
  # ends with the r() saved-results block, so a bare expression would be discarded
  # (only the last value auto-prints). Columns match Stata's summarize: Obs, Mean,
  # Std. dev. (n-1), Min, Max. Non-numeric columns are skipped, as Stata does.
  r_code <- glue::glue('.s2r_d <- {de} %>%
  select({sel_str})
.s2r_d <- .s2r_d[vapply(.s2r_d, is.numeric, logical(1))]
.s2r_fmt <- function(v) vapply(v, function(x) format(signif(x, 7), trim = TRUE), character(1))
print(data.frame(
  Variable = names(.s2r_d),
  Obs = vapply(.s2r_d, function(x) sum(!is.na(x)), numeric(1)),
  Mean = .s2r_fmt(vapply(.s2r_d, mean, numeric(1), na.rm = TRUE)),
  `Std. dev.` = .s2r_fmt(vapply(.s2r_d, stats::sd, numeric(1), na.rm = TRUE)),
  Min = vapply(.s2r_d, function(x) suppressWarnings(min(x, na.rm = TRUE)), numeric(1)),
  Max = vapply(.s2r_d, function(x) suppressWarnings(max(x, na.rm = TRUE)), numeric(1)),
  check.names = FALSE, row.names = NULL
), right = TRUE, row.names = FALSE)', de = data_expr)
  if (isTRUE(parsed$options$detail) || isTRUE(parsed$options$d)) {
    r_code <- paste0(r_code, glue::glue('

# Detailed percentiles
print(.s2r_d %>%
  summarise(across(everything(), list(
    n = ~sum(!is.na(.)),
    mean = ~mean(., na.rm = TRUE),
    sd = ~sd(., na.rm = TRUE),
    min = ~min(., na.rm = TRUE),
    p25 = ~quantile(., 0.25, na.rm = TRUE),
    p50 = ~median(., na.rm = TRUE),
    p75 = ~quantile(., 0.75, na.rm = TRUE),
    max = ~max(., na.rm = TRUE)
  ))))', de = data_expr))
  }
  r_code <- paste0(r_code, "\n\n", saved)

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Summary Statistics", variables = parsed$variables)
}

convert_tabulate <- function(parsed, dta_info) {
  row_var <- parsed$variables$row_var
  col_var <- parsed$variables$col_var

  if (is.null(row_var)) {
    return(list(r_code = "# tabulate: no variable specified",
                packages = "janitor", analysis_type = "Tabulation"))
  }

  if (!is.null(col_var)) {
    r_code <- glue::glue('janitor::tabyl(data, {row_var}, {col_var}) %>%\n  janitor::adorn_totals(c("row", "col")) %>%\n  janitor::adorn_percentages("row") %>%\n  janitor::adorn_pct_formatting() %>%\n  janitor::adorn_ns()')
  } else {
    r_code <- glue::glue('janitor::tabyl(data, {row_var}) %>%\n  janitor::adorn_totals() %>%\n  janitor::adorn_pct_formatting()')
  }

  # Stata `tab var, gen(stub)` ALSO creates indicator variables stub1..stubK,
  # one per level in SORTED value order (stub1 = lowest level, ...). Later models
  # reference these (round-3 CSI §3.3: `... pos_2-pos_5 c_2-c_4`). Emit the dummy
  # columns after the table. Use paste0 (literal braces in the loop body).
  gen_opt <- parsed$options$gen %||% parsed$options$generate
  if (!is.null(gen_opt) && is.character(gen_opt) && is.null(col_var)) {
    stub <- gen_opt
    # NOTE: no `data <<- data` — analysis chunks eval in the chunk's (global)
    # frame, so `data[[...]] <- ...` already mutates the shared `data`. A `<<-`
    # would instead try to rebind a possibly-locked parent binding.
    dummy <- paste0(
      "\n\n# Stata `tab ", row_var, ", gen(", stub, ")` -> indicator columns ",
      stub, "1..", stub, "K (one per sorted level)\n",
      ".lvls <- sort(unique(stats::na.omit(data[[\"", row_var, "\"]])))\n",
      "for (.k in seq_along(.lvls)) data[[paste0(\"", stub, "\", .k)]] <- as.integer(data[[\"", row_var, "\"]] == .lvls[.k])"
    )
    r_code <- paste0(r_code, dummy)
  }

  list(r_code = r_code, packages = "janitor",
       analysis_type = "Tabulation", variables = parsed$variables)
}

convert_tabstat <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) return(list(r_code = "# tabstat: no variables",
                                      packages = "dplyr", analysis_type = "Table Statistics"))

  stats <- if (!is.null(parsed$options$statistics) && is.character(parsed$options$statistics)) {
    parse_varlist(parsed$options$statistics)
  } else if (!is.null(parsed$options$stat) && is.character(parsed$options$stat)) {
    parse_varlist(parsed$options$stat)
  } else if (!is.null(parsed$options$s) && is.character(parsed$options$s)) {
    parse_varlist(parsed$options$s)
  } else {
    c("mean", "sd", "min", "max")
  }

  by_var <- if (!is.null(parsed$options$by) && is.character(parsed$options$by)) parsed$options$by else NULL

  # Map Stata stat names to R functions
  stat_fns <- sapply(tolower(stats), function(s) {
    switch(s,
      "mean" = "mean(., na.rm = TRUE)",
      "sd"   = "sd(., na.rm = TRUE)",
      "min"  = "min(., na.rm = TRUE)",
      "max"  = "max(., na.rm = TRUE)",
      "n"    = "sum(!is.na(.))",
      "sum"  = "sum(., na.rm = TRUE)",
      "p25"  = "quantile(., 0.25, na.rm = TRUE)",
      "p50"  = "median(., na.rm = TRUE)",
      "p75"  = "quantile(., 0.75, na.rm = TRUE)",
      "p10"  = "quantile(., 0.10, na.rm = TRUE)",
      "p90"  = "quantile(., 0.90, na.rm = TRUE)",
      "p1"   = "quantile(., 0.01, na.rm = TRUE)",
      "p5"   = "quantile(., 0.05, na.rm = TRUE)",
      "p95"  = "quantile(., 0.95, na.rm = TRUE)",
      "p99"  = "quantile(., 0.99, na.rm = TRUE)",
      "iqr"  = "IQR(., na.rm = TRUE)",
      "var"  = "var(., na.rm = TRUE)",
      "cv"   = "sd(., na.rm = TRUE) / mean(., na.rm = TRUE)",
      "count"= "sum(!is.na(.))",
      "range"= "max(., na.rm = TRUE) - min(., na.rm = TRUE)",
      "skewness" = "moments::skewness(., na.rm = TRUE)",
      "kurtosis" = "moments::kurtosis(., na.rm = TRUE)",
      paste0("# unknown stat: ", s)
    )
  })

  stat_list <- paste0(tolower(stats), " = ~", stat_fns, collapse = ",\n      ")
  vars_str <- paste(vars, collapse = ", ")

  if (!is.null(by_var)) {
    r_code <- glue::glue('data %>%\n  group_by({by_var}) %>%\n  summarise(across(\n    c({vars_str}),\n    list(\n      {stat_list}\n    )\n  ))')
  } else {
    r_code <- glue::glue('data %>%\n  summarise(across(\n    c({vars_str}),\n    list(\n      {stat_list}\n    )\n  ))')
  }

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Table Statistics", variables = parsed$variables)
}

# Build an R expression for the data frame an analysis reads, applying any
# `if`/`in` qualifiers WITHOUT mutating the global `data` (so a filtered analysis
# like `corr ... if pynr==1` does not shrink the frame for later commands). When
# there is no qualifier this is just `data`.
#' @noRd
.analysis_data_expr <- function(parsed) {
  if_qual <- parsed$if_qualifier
  in_qual <- parsed$in_qualifier
  subset_expr <- NULL
  if (!is.null(if_qual)) {
    r_if <- convert_if_qualifier(if_qual)
    if (!is.null(r_if) && nzchar(r_if)) subset_expr <- r_if
  }
  if (!is.null(in_qual)) {
    r_in <- convert_in_qualifier(in_qual)
    if (!is.null(r_in) && nzchar(r_in)) {
      in_expr <- paste0("dplyr::row_number() %in% (", r_in, ")")
      subset_expr <- if (is.null(subset_expr)) in_expr else paste0(subset_expr, " & ", in_expr)
    }
  }
  if (is.null(subset_expr)) return("data")
  filter_expr <- paste0("dplyr::filter(data, ", subset_expr, ")")
  # Defensive: a malformed qualifier (e.g. one polluted by an adjacent macro /
  # `stat_output` line the parser mis-joined) could yield an unparseable filter.
  # Rather than emit broken R (which crashes the whole chunk), drop the filter
  # and read plain `data` — degrading to the pre-filter behaviour.
  ok <- tryCatch({ parse(text = filter_expr); TRUE }, error = function(e) FALSE)
  if (ok) filter_expr else "data"
}

convert_correlate <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) < 2) return(list(r_code = "# correlate: need at least 2 variables",
                                     packages = character(), analysis_type = "Correlation"))
  vars_str <- paste0('"', vars, '"', collapse = ', ')
  data_expr <- .analysis_data_expr(parsed)
  # Stata `correlate` uses CASEWISE (listwise) deletion — a row missing ANY listed
  # variable is dropped before correlating — so use = "complete.obs", NOT
  # "pairwise.complete.obs" (that is `pwcorr`'s semantics). They coincide for two
  # variables but diverge for 3+.
  pkgs <- if (data_expr == "data") character() else "dplyr"
  r_code <- glue::glue('cor(({data_expr})[, c({vars_str})], use = "complete.obs")')
  list(r_code = r_code, packages = pkgs,
       analysis_type = "Correlation Matrix", variables = parsed$variables)
}

convert_pwcorr <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) < 2) return(list(r_code = "# pwcorr: need at least 2 variables",
                                     packages = character(), analysis_type = "Correlation"))
  vars_str <- paste0('"', vars, '"', collapse = ', ')
  data_expr <- .analysis_data_expr(parsed)
  base_pkgs <- if (data_expr == "data") character() else "dplyr"

  sig <- isTRUE(parsed$options$sig) || isTRUE(parsed$options$star)

  if (sig) {
    # `pwcorr ..., sig` = pairwise-deletion Pearson correlations + the two-sided
    # significance of each. Previously emitted Hmisc::rcorr, but the worker
    # Docker image ships no Hmisc (jmv/BayesFactor/metafor/lavaan/lme4/psych
    # only), so the chunk errored on deploy. Emit a self-contained BASE-R block:
    # pairwise `cor()` for r, and Stata's exact correlation p-value
    # t = r*sqrt((n-2)/(1-r^2)), p = 2*pt(-|t|, n-2) — identical to what Stata
    # `pwcorr, sig` reports (verified on round-3 CSI: r=0.0056, p=0.0007). No
    # external package required.
    # Assemble with paste0 (NOT glue): the R block contains literal `{ }` which
    # glue would try to interpret as interpolation and choke on.
    r_code <- paste0(
      ".pw <- as.matrix((", data_expr, ")[, c(", vars_str, ")])\n",
      '.pw_r <- cor(.pw, use = "pairwise.complete.obs")\n',
      ".pw_p <- matrix(NA_real_, nrow(.pw_r), ncol(.pw_r), dimnames = dimnames(.pw_r))\n",
      ".pw_pair_p <- function(.i, .j) {\n",
      "  if (.i == .j) return(0)\n",
      "  .ok <- stats::complete.cases(.pw[, .i], .pw[, .j]); .n <- sum(.ok)\n",
      "  if (.n <= 2) return(NA_real_)\n",
      "  .rr <- .pw_r[.i, .j]; .tt <- .rr * sqrt((.n - 2) / (1 - .rr^2))\n",
      "  2 * stats::pt(-abs(.tt), .n - 2)\n",
      "}\n",
      "for (.i in seq_len(ncol(.pw))) for (.j in seq_len(ncol(.pw))) .pw_p[.i, .j] <- .pw_pair_p(.i, .j)\n",
      'cat("Pairwise correlations (r), with two-sided significance (p) below:\\n\\n")\n',
      "print(round(.pw_r, 4))\n",
      'cat("\\nSignificance (p-values):\\n\\n")\n',
      "print(round(.pw_p, 4))"
    )
    list(r_code = r_code, packages = base_pkgs,
         analysis_type = "Pairwise Correlations", variables = parsed$variables)
  } else {
    r_code <- glue::glue('cor(({data_expr})[, c({vars_str})], use = "pairwise.complete.obs")')
    list(r_code = r_code, packages = base_pkgs,
         analysis_type = "Pairwise Correlations", variables = parsed$variables)
  }
}

convert_describe <- function(parsed, dta_info) {
  r_code <- 'str(data)\ncat("\\nVariables:", ncol(data), "\\nObservations:", nrow(data), "\\n")'
  list(r_code = r_code, packages = character(), analysis_type = "Describe", skip = TRUE)
}

convert_codebook <- function(parsed, dta_info) {
  r_code <- 'str(data)\nsummary(data)'
  list(r_code = r_code, packages = character(), analysis_type = "Codebook", skip = TRUE)
}

# ==============================================================================
# TEST CONVERTERS
# ==============================================================================

convert_ttest <- function(parsed, dta_info) {
  var <- parsed$variables$variable
  test_type <- parsed$variables$type

  if (is.null(var)) {
    return(list(r_code = "# ttest: no variable specified",
                packages = character(), analysis_type = "T-Test"))
  }

  by_var <- if (!is.null(parsed$options$by) && is.character(parsed$options$by)) {
    parsed$options$by
  } else NULL

  # Stata's `ttest x, by(g)` defaults to equal-variance (pooled) t-test.
  # R's `t.test` defaults to Welch (var.equal = FALSE).
  # Emit var.equal=TRUE unless the user passed `unequal` or `welch` option.
  unequal_flag <- isTRUE(parsed$options$unequal) || isTRUE(parsed$options$welch)
  var_equal_str <- if (unequal_flag) "FALSE" else "TRUE"

  if (!is.null(by_var)) {
    r_code <- glue::glue('t.test({var} ~ {by_var}, data = data, var.equal = {var_equal_str})')
  } else if (test_type == "one-sample") {
    test_val <- parsed$variables$test_value
    r_code <- glue::glue('t.test(data${var}, mu = {test_val})')
  } else {
    r_code <- glue::glue('t.test(data${var})')
  }

  list(r_code = r_code, packages = character(),
       analysis_type = "T-Test", variables = parsed$variables)
}

convert_oneway <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) < 2) return(list(r_code = "# oneway: need depvar and groupvar",
                                     packages = character(), analysis_type = "One-way ANOVA"))
  depvar <- vars[1]
  groupvar <- vars[2]
  r_code <- glue::glue('# not named `model`: in Stata `oneway` leaves the last fitted model in place
.oneway <- aov({depvar} ~ factor({groupvar}), data = data)\nsummary(.oneway)')
  list(r_code = r_code, packages = character(),
       analysis_type = "One-way ANOVA", variables = parsed$variables)
}

convert_ranksum <- function(parsed, dta_info) {
  var <- parsed$variables$all[1]
  by_var <- if (!is.null(parsed$options$by) && is.character(parsed$options$by)) parsed$options$by else NULL
  if (!is.null(by_var)) {
    r_code <- glue::glue('wilcox.test({var} ~ {by_var}, data = data)')
  } else {
    r_code <- glue::glue('wilcox.test(data${var})')
  }
  list(r_code = r_code, packages = character(),
       analysis_type = "Wilcoxon Rank-Sum Test", variables = parsed$variables)
}

convert_signrank <- function(parsed, dta_info) {
  var <- parsed$variables$all[1]
  r_code <- glue::glue('wilcox.test(data${var}, mu = 0)')
  list(r_code = r_code, packages = character(),
       analysis_type = "Signed-Rank Test", variables = parsed$variables)
}

convert_kwallis <- function(parsed, dta_info) {
  var <- parsed$variables$all[1]
  by_var <- if (!is.null(parsed$options$by) && is.character(parsed$options$by)) parsed$options$by else NULL
  if (!is.null(by_var)) {
    r_code <- glue::glue('kruskal.test({var} ~ {by_var}, data = data)')
  } else {
    r_code <- glue::glue('kruskal.test(data${var})')
  }
  list(r_code = r_code, packages = character(),
       analysis_type = "Kruskal-Wallis Test", variables = parsed$variables)
}

# ==============================================================================
# POST-ESTIMATION CONVERTERS
# ==============================================================================

convert_predict <- function(parsed, dta_info) {
  new_var <- parsed$variables$new_var
  if (is.null(new_var)) new_var <- "yhat"

  # Stata varlist wildcards (e.g. `predict cpost*, classposteriorpr` creates
  # cpost1..cpostK posterior columns) can't be expanded statically. Emitting
  # `data$cpost* <- ...` would produce invalid R. Leave a note and a runtime
  # cbind binding that the user can edit by hand.
  if (grepl("\\*$", new_var)) {
    stem <- sub("\\*$", "", new_var)
    r_code <- paste0(
      '# NOTE [STATA]: `predict ', new_var, ', ...` creates a wildcard varlist\n',
      '# (e.g. ', stem, '1..', stem, 'K). R has no direct equivalent because\n',
      '# the column count depends on model output. Adjust by hand.\n',
      'preds <- as.data.frame(predict(model, newdata = data))\n',
      'names(preds) <- paste0("', stem, '", seq_len(ncol(preds)))\n',
      'data <- cbind(data, preds)'
    )
  } else {
    # Stata `predict` computes DIFFERENT statistics depending on the option;
    # the default (xb) is the linear prediction / fitted value, but `resid`
    # gives residuals, `rstandard` standardized residuals, etc. Mapping every
    # option to predict() (fitted values) is WRONG: e.g. `predict e, resid`
    # then regressing `e` on the predictors gives a degenerate R^2=1 fit (the
    # fitted values are a linear combination of the regressors). Found via
    # numeric audit of round-3-stata rohlfing_pp_2013 (autocorrelation check).
    opt_names <- tolower(names(parsed$options %||% list()))
    rhs <- if (any(c("residuals", "resid", "res", "r") %in% opt_names)) {
      # residuals aligned to the full data (NA outside the estimation sample).
      # .s2r_resid_full (setup chunk) handles BOTH lm/glm (named residuals) and
      # fixest::feols (unnamed residuals -> obs_selection). The naive
      # match(rownames, names(resid)) returned ALL-NA for feols, nuking a
      # following `regress e ...` ("dependent variable contains only NAs").
      ".s2r_resid_full(model, data)"
    } else if (any(c("rstandard", "rstandardized") %in% opt_names)) {
      ".s2r_resid_full(model, data, FUN = stats::rstandard)"
    } else if (any(c("rstudent") %in% opt_names)) {
      ".s2r_resid_full(model, data, FUN = stats::rstudent)"
    } else if (any(c("cooksd") %in% opt_names)) {
      ".s2r_resid_full(model, data, FUN = stats::cooks.distance)"
    } else if (any(c("stdp") %in% opt_names)) {
      "predict(model, newdata = data, se.fit = TRUE)$se.fit"
    } else {
      # default / xb / pr / mu -> the model's prediction on the data
      "predict(model, newdata = data)"
    }
    r_code <- glue::glue('data${new_var} <- {rhs}', new_var = new_var, rhs = rhs)
  }

  list(r_code = r_code, packages = character(),
       analysis_type = "Predict", variables = parsed$variables)
}

convert_margins <- function(parsed, dta_info) {
  # margins, dydx(x1 x2)
  dydx_vars <- if (!is.null(parsed$options$dydx) && is.character(parsed$options$dydx)) {
    parse_varlist(parsed$options$dydx)
  } else NULL

  # Stata `dydx(*)` means "all RHS variables" — drop the `variables` argument
  # so marginaleffects::avg_slopes() defaults to all predictors. Otherwise
  # `variables = "*"` is passed as a literal column name and errors out
  # ("There is no valid predictor variable").
  if (!is.null(dydx_vars) && length(dydx_vars) > 0) {
    is_star_only <- length(dydx_vars) == 1 && identical(dydx_vars[[1]], "*")
    if (is_star_only) {
      r_code <- 'marginaleffects::avg_slopes(model)'
    } else {
      vars_str <- make_vars_str(dydx_vars)
      r_code <- glue::glue('marginaleffects::avg_slopes(model, variables = {vars_str})')
    }
  } else {
    r_code <- 'marginaleffects::avg_slopes(model)'
  }

  # Only `margins, dydx(...)` asks for average marginal effects. A plain
  # `margins`, or one with a list of variables, asks for predictive margins.
  margin_list <- trimws(sub("^.*?\\bmargins\\b", "", sub(",.*$", "", paste(as.character(parsed$raw), collapse = " ")), perl = TRUE))
  not_ame <- is.null(dydx_vars) || length(dydx_vars) == 0 || nzchar(margin_list)
  list(r_code = r_code, packages = "marginaleffects",
       analysis_type = "Marginal Effects", variables = parsed$variables,
       approximation = if (not_ame) {
         "margins without dydx(), or with a list of variables, asks for predictive margins; the R code computes average marginal effects (slopes) instead"
       } else NULL)
}

convert_test_cmd <- function(parsed, dta_info) {
  body <- parsed$body
  # test x1 = x2 or test x1 x2
  body_clean <- remove_command_keyword(body, "test")

  r_code <- glue::glue('car::linearHypothesis(model, "{body_clean}")')

  list(r_code = r_code, packages = "car",
       analysis_type = "Hypothesis Test", variables = parsed$variables)
}

convert_lincom <- function(parsed, dta_info) {
  body <- parsed$body
  body_clean <- remove_command_keyword(body, "lincom")

  r_code <- glue::glue('car::linearHypothesis(model, "{body_clean}")')

  list(r_code = r_code, packages = "car",
       analysis_type = "Linear Combination Test", variables = parsed$variables)
}

convert_estat <- function(parsed, dta_info) {
  body <- parsed$body
  list(
    r_code = paste0("# TODO [STATA]: estat ", body,
                    "\n# Post-estimation diagnostics -- check marginaleffects or sandwich packages"),
    packages = character(),
    analysis_type = "Post-Estimation Diagnostics"
  )
}

# ==============================================================================
# TABLE / OUTPUT CONVERTERS
# ==============================================================================

convert_eststo <- function(parsed, dta_info) {
  # Stata `eststo clear` resets the stored-models list; bare `eststo` (and
  # `eststo <name>`) appends the most recently fitted model. Both must be
  # actual emitted chunks, not silent skips, so that downstream `esttab`
  # has a non-empty `models` list to render.
  body <- trimws(parsed$body %||% "")
  body_lc <- tolower(body)
  is_clear <- identical(body_lc, "clear") || grepl("^(eststo\\s+)?clear\\b", body_lc)

  if (is_clear) {
    r_code <- '# eststo clear: reset stored-model list\nmodels <- list()'
  } else {
    r_code <- '# Store last-fitted model for esttab/modelsummary\nif (exists("model")) models[[length(models) + 1]] <- model'
  }

  list(
    r_code = r_code,
    packages = character(),
    analysis_type = "Store Estimates",
    is_transformation = TRUE  # housekeeping, not an analysis chunk
  )
}

convert_esttab <- function(parsed, dta_info) {
  # Empty-models guard: if no eststo populated `models`, modelsummary errors
  # with a cryptic "'names' attribute [2] must be the same length" message.
  # Emit a clean informational note instead.
  r_code <- paste0(
    'if (length(models) == 0) {\n',
    '  cat("> *No models stored. Add `eststo` after each regression to populate the table.*\\n")\n',
    '} else {\n',
    '  modelsummary::modelsummary(models,\n',
    '    stars = c("*" = 0.1, "**" = 0.05, "***" = 0.01),\n',
    '    gof_omit = "AIC|BIC|Log",\n',
    '    output = "default"\n',
    '  )\n',
    '}'
  )

  list(r_code = r_code, packages = "modelsummary",
       analysis_type = "Estimation Table")
}

convert_outreg2 <- function(parsed, dta_info) {
  convert_esttab(parsed, dta_info)
}

convert_coefplot <- function(parsed, dta_info) {
  r_code <- 'modelsummary::modelplot(model)'
  list(r_code = r_code, packages = "modelsummary",
       analysis_type = "Coefficient Plot")
}

# ==============================================================================
# GRAPHICS CONVERTERS
# ==============================================================================

convert_graph_twoway <- function(parsed, dta_info) {
  body <- parsed$body
  body_clean <- remove_command_keyword(body, "graph twoway")

  # Try to detect common plot types
  if (grepl("scatter", body_clean, ignore.case = TRUE)) {
    # Extract scatter y x
    scatter_match <- regexec("scatter\\s+(\\S+)\\s+(\\S+)", body_clean, ignore.case = TRUE)
    if (scatter_match[[1]][1] > 0) {
      parts <- regmatches(body_clean, scatter_match)[[1]]
      yvar <- parts[2]; xvar <- parts[3]
      r_code <- glue::glue('ggplot(data, aes(x = {xvar}, y = {yvar})) +\n  geom_point(alpha = 0.6) +\n  theme_minimal() +\n  labs(x = "{xvar}", y = "{yvar}")')
      return(list(r_code = r_code, packages = "ggplot2",
                  analysis_type = "Scatter Plot"))
    }
  }

  if (grepl("line", body_clean, ignore.case = TRUE)) {
    line_match <- regexec("line\\s+(\\S+)\\s+(\\S+)", body_clean, ignore.case = TRUE)
    if (line_match[[1]][1] > 0) {
      parts <- regmatches(body_clean, line_match)[[1]]
      yvar <- parts[2]; xvar <- parts[3]
      r_code <- glue::glue('ggplot(data, aes(x = {xvar}, y = {yvar})) +\n  geom_line() +\n  theme_minimal() +\n  labs(x = "{xvar}", y = "{yvar}")')
      return(list(r_code = r_code, packages = "ggplot2",
                  analysis_type = "Line Plot"))
    }
  }

  # Fallback
  list(
    r_code = paste0("# TODO [STATA]: graph twoway ", body_clean,
                    "\n# Translate to ggplot2 manually"),
    packages = "ggplot2",
    analysis_type = "Graph (Manual)"
  )
}

convert_histogram <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) return(list(r_code = "# histogram: no variable",
                                      packages = "ggplot2", analysis_type = "Histogram"))
  var <- vars[1]
  r_code <- glue::glue('ggplot(data, aes(x = {var})) +\n  geom_histogram(bins = 30, fill = "steelblue", color = "white") +\n  theme_minimal() +\n  labs(x = "{var}", y = "Frequency")')
  list(r_code = r_code, packages = "ggplot2",
       analysis_type = "Histogram", variables = parsed$variables)
}

convert_kdensity <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) return(list(r_code = "# kdensity: no variable",
                                      packages = "ggplot2", analysis_type = "Kernel Density"))
  var <- vars[1]
  r_code <- glue::glue('ggplot(data, aes(x = {var})) +\n  geom_density(fill = "steelblue", alpha = 0.5) +\n  theme_minimal() +\n  labs(x = "{var}", y = "Density")')
  list(r_code = r_code, packages = "ggplot2",
       analysis_type = "Kernel Density", variables = parsed$variables)
}

convert_scatter <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "scatter")
  vars <- parse_varlist(body)
  yvar <- if (length(vars) > 0) vars[1] else "y"
  xvar <- if (length(vars) > 1) vars[2] else "x"
  r_code <- glue::glue('ggplot(data, aes(x = {xvar}, y = {yvar})) +\n  geom_point(alpha = 0.6) +\n  theme_minimal()')
  list(r_code = r_code, packages = "ggplot2", analysis_type = "Scatter Plot")
}

convert_graph_combine <- function(parsed, dta_info) {
  r_code <- paste0("# graph combine: use patchwork or gridExtra to combine plots\n",
                   "# library(patchwork); p1 + p2")
  list(r_code = r_code, packages = "patchwork", analysis_type = "Combined Graph")
}

convert_graph_generic <- function(parsed, dta_info) {
  list(
    r_code = paste0("# TODO [STATA]: ", parsed$raw, "\n# Graph command -- translate to ggplot2 manually"),
    packages = "ggplot2",
    analysis_type = "Graph (Manual)"
  )
}

# ==============================================================================
# CONTROL FLOW CONVERTERS (emit as TODO/comment blocks)
# ==============================================================================

convert_mata <- function(parsed, dta_info) {
  list(
    r_code = paste0("# TODO [STATA MATA]: Mata matrix programming block\n",
                    "# Original:\n# ", gsub("\n", "\n# ", substr(parsed$raw, 1, 200)),
                    "\n# Mata code requires manual conversion to R matrix operations"),
    packages = character(),
    analysis_type = "Mata Code Block"
  )
}

convert_else_block <- function(parsed, dta_info) {
  list(
    r_code = paste0("# TODO [STATA]: else block\n# Original:\n# ",
                    gsub("\n", "\n# ", substr(parsed$raw, 1, 200))),
    packages = character(),
    analysis_type = "Else Block"
  )
}

convert_foreach_block <- function(parsed, dta_info) {
  list(
    r_code = paste0("# TODO [STATA]: foreach loop\n# Original:\n# ", gsub("\n", "\n# ", parsed$raw),
                    "\n# Translate loop body manually or use purrr::map()"),
    packages = character(),
    analysis_type = "Foreach Loop"
  )
}

convert_forvalues_block <- function(parsed, dta_info) {
  list(
    r_code = paste0("# TODO [STATA]: forvalues loop\n# Original:\n# ", gsub("\n", "\n# ", parsed$raw),
                    "\n# Translate loop body manually or use for() in R"),
    packages = character(),
    analysis_type = "Forvalues Loop"
  )
}

convert_if_block <- function(parsed, dta_info) {
  list(
    r_code = paste0("# TODO [STATA]: if/else block\n# Original:\n# ", gsub("\n", "\n# ", parsed$raw)),
    packages = character(),
    analysis_type = "If/Else Block"
  )
}

convert_program_block <- function(parsed, dta_info) {
  list(
    r_code = paste0("# TODO [STATA]: user-defined program\n# Original:\n# ", gsub("\n", "\n# ", parsed$raw),
                    "\n# Convert to an R function"),
    packages = character(),
    analysis_type = "User Program"
  )
}

convert_local <- function(parsed, dta_info) {
  list(
    r_code = paste0("# Stata local macro: ", parsed$raw,
                    "\n# Macros should be expanded before conversion"),
    packages = character(),
    analysis_type = "Local Macro",
    skip = TRUE
  )
}

convert_global <- function(parsed, dta_info) {
  list(
    r_code = paste0("# Stata global macro: ", parsed$raw,
                    "\n# Macros should be expanded before conversion"),
    packages = character(),
    analysis_type = "Global Macro",
    skip = TRUE
  )
}

# ==============================================================================
# SSC PACKAGE CONVERTERS
# ==============================================================================

convert_winsor <- function(parsed, dta_info) {
  # winsor varname, gen(newvar) p(0.01)
  body <- remove_command_keyword(parsed$body, parsed$command_type)
  var <- parse_varlist(body)
  var <- if (length(var) > 0) var[1] else "var"

  gen_var <- if (!is.null(parsed$options$g) && is.character(parsed$options$g)) {
    parsed$options$g
  } else if (!is.null(parsed$options$gen) && is.character(parsed$options$gen)) {
    parsed$options$gen
  } else if (!is.null(parsed$options$generate) && is.character(parsed$options$generate)) {
    parsed$options$generate
  } else {
    paste0(var, "_w")
  }

  pct <- if (!is.null(parsed$options$p) && is.character(parsed$options$p)) {
    as.numeric(parsed$options$p)
  } else {
    0.01
  }

  r_code <- glue::glue('# Winsorize {var} at {pct*100}% tails
data <- data %>% mutate(
  {gen_var} = {{
    lo <- quantile({var}, {pct}, na.rm = TRUE)
    hi <- quantile({var}, {1 - pct}, na.rm = TRUE)
    pmax(pmin({var}, hi), lo)
  }}
)')

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Winsorize", variables = parsed$variables)
}

convert_binscatter <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "binscatter")
  vars <- parse_varlist(body)
  yvar <- if (length(vars) > 0) vars[1] else "y"
  xvar <- if (length(vars) > 1) vars[2] else "x"

  r_code <- glue::glue('# Binned scatter plot (equivalent to Stata binscatter)
bin_data <- data %>%
  mutate(bin = ntile({xvar}, 20)) %>%
  group_by(bin) %>%
  summarise({xvar} = mean({xvar}, na.rm = TRUE),
            {yvar} = mean({yvar}, na.rm = TRUE))

ggplot(bin_data, aes(x = {xvar}, y = {yvar})) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  theme_minimal() +
  labs(x = "{xvar}", y = "{yvar}")')

  list(r_code = r_code, packages = c("dplyr", "ggplot2"),
       analysis_type = "Binned Scatter Plot", variables = parsed$variables)
}

convert_estadd <- function(parsed, dta_info) {
  list(r_code = paste0("# estadd: add statistics to stored estimates\n# ", parsed$raw),
       packages = character(), analysis_type = "Post-Estimation Addition")
}

convert_csdid <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "csdid")
  vars <- parse_varlist(body)
  depvar <- if (length(vars) > 0) vars[1] else "y"

  r_code <- glue::glue('# Callaway-Sant\'Anna DiD estimator
# Original: {substr(parsed$raw, 1, 100)}
# R: library(did)
# model <- att_gt(yname = "{depvar}", tname = "time", idname = "id",
#                 gname = "treatment_group", data = data)')

  list(r_code = r_code, packages = "did", analysis_type = "Callaway-Sant'Anna DiD")
}

convert_dfuller <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "dfuller")
  vars <- parse_varlist(body)
  var <- if (length(vars) > 0) vars[1] else "var"

  # Deterministic term selection to match Stata's dfuller:
  #   default        -> constant/drift  -> urca type="drift"  (tau2)
  #   , trend        -> trend           -> urca type="trend"  (tau3)
  #   , noconstant   -> none            -> urca type="none"   (tau1)
  opts <- parsed$options %||% list()
  has_trend <- isTRUE(opts$trend)
  has_noconst <- isTRUE(opts$noconstant)
  urca_type <- if (has_trend) "trend" else if (has_noconst) "none" else "drift"
  tau_row <- if (has_trend) "tau3" else if (has_noconst) "tau1" else "tau2"
  lags <- suppressWarnings(as.integer(opts$lags %||% 0L))
  if (is.na(lags) || lags < 0L) lags <- 0L

  # urca::ur.df reproduces Stata's Z(t) exactly for the (trend, lags) case
  # (tau3 = -6.511 etc.), whereas tseries::adf.test does not honor trend/lags
  # and reports a different statistic. See analise_stata GT.
  r_code <- glue::glue('# Augmented Dickey-Fuller unit root test
# Stata: dfuller {var}{opt_txt}. Z(t) = the {tau_row} statistic.
.adf <- urca::ur.df(stats::na.omit(data${var}), type = "{urca_type}", lags = {lags})
cat(sprintf("ADF Z(t) statistic = %.3f\\n", .adf@teststat["statistic", "{tau_row}"]))
cat("Critical values (1%/5%/10%):\\n"); print(.adf@cval["{tau_row}", ])
summary(.adf)',
    var = var, urca_type = urca_type, tau_row = tau_row, lags = lags,
    opt_txt = if (has_trend) ", trend" else if (has_noconst) ", noconstant" else "")

  list(r_code = r_code, packages = c("urca", "tseries"),
       analysis_type = "Augmented Dickey-Fuller Test")
}

# VAR lag-order selection (Stata: varsoc). PARTIAL: R's VARselect FPE + the
# selected lag match Stata exactly; AIC/HQIC/SBIC absolute values use a
# different normalization constant (rankings agree).
convert_varsoc <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "varsoc")
  vlist <- parse_varlist(body)
  if (length(vlist) == 0) {
    return(list(r_code = "# varsoc: no variables parsed", packages = character(0),
                analysis_type = "VAR Lag-Order Selection"))
  }
  opts <- parsed$options %||% list()
  lag_max <- suppressWarnings(as.integer(opts$maxlag %||% 4L))
  if (is.na(lag_max) || lag_max <= 0L) lag_max <- 4L
  cols <- paste(sprintf('"%s"', vlist), collapse = ", ")

  r_code <- glue::glue('# VAR lag-order selection (Stata: varsoc {vars_txt}) -- PARTIAL
# FPE and the FPE-selected lag reproduce Stata exactly; AIC/HQIC/SBIC absolute
# values differ by a normalization constant (the selected lag agrees).
.vs <- vars::VARselect(stats::na.omit(data[, c({cols}), drop = FALSE]),
                       lag.max = {lag_max}, type = "const")
cat("Optimal lags by criterion:\\n"); print(.vs$selection)
cat("\\nSelection criteria (rows = lags):\\n"); print(round(t(.vs$criteria), 6))',
    vars_txt = paste(vlist, collapse = " "), cols = cols, lag_max = lag_max)

  list(r_code = r_code, packages = "vars", analysis_type = "VAR Lag-Order Selection")
}

# Phillips-Perron test (Stata: pperron). PARTIAL: Z(t)/Z(rho) match to ~0.1
# (different long-run-variance kernel); the reject/not-reject decision agrees.
convert_pperron <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "pperron")
  vars <- parse_varlist(body)
  var <- if (length(vars) > 0) vars[1] else "var"
  opts <- parsed$options %||% list()
  model <- if (isTRUE(opts$trend)) "trend" else "constant"
  lags <- suppressWarnings(as.integer(opts$lags %||% 0L))
  if (is.na(lags) || lags < 0L) lags <- 0L

  r_code <- glue::glue('# Phillips-Perron unit root test
# Stata: pperron {var}{opt_txt}. Reports Z(t) and Z(rho). -- PARTIAL
# urca::ur.pp Z-tau/Z-alpha match Stata to ~0.1 (kernel differences); the
# reject/not-reject decision agrees.
.pp_t   <- urca::ur.pp(stats::na.omit(data${var}), type = "Z-tau",   model = "{model}", use.lag = {lags})
.pp_rho <- urca::ur.pp(stats::na.omit(data${var}), type = "Z-alpha", model = "{model}", use.lag = {lags})
cat(sprintf("Z(t)   = %.3f\\n", .pp_t@teststat))
cat(sprintf("Z(rho) = %.3f\\n", .pp_rho@teststat))
cat("Critical values for Z(t):\\n"); print(.pp_t@cval)',
    var = var, model = model, lags = lags,
    opt_txt = if (isTRUE(opts$trend)) ", trend" else "")

  list(r_code = r_code, packages = c("urca", "tseries"),
       analysis_type = "Phillips-Perron Test")
}

# Vector autoregression (Stata: var). Coefficients, R-sq, nobs, FPE/IC match
# Stata exactly; SEs/z/CIs differ (ML vs OLS df-correction). The fitted model
# is stored as `.var_fit` so a following `irf` command can reuse it.
convert_var <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "var")
  vlist <- parse_varlist(body)
  if (length(vlist) < 2) {
    return(list(r_code = "# var: needs >= 2 variables", packages = character(0),
                analysis_type = "Vector Autoregression (VAR)"))
  }
  opts <- parsed$options %||% list()
  # Stata lags(1,2) means lags 1 AND 2 -> p = max. Parse the comma list.
  lag_spec <- opts$lags %||% "1"
  lag_nums <- suppressWarnings(as.integer(strsplit(gsub("\\s", "", lag_spec), ",")[[1]]))
  lag_nums <- lag_nums[!is.na(lag_nums)]
  p <- if (length(lag_nums)) max(lag_nums) else 1L
  vtype <- if (isTRUE(opts$noconstant)) "none" else "const"
  cols <- paste(sprintf('"%s"', vlist), collapse = ", ")
  noncontig <- length(lag_nums) > 1 && !identical(sort(lag_nums), seq_len(p))
  note <- if (noncontig) "\n# NOTE: non-contiguous lag set approximated as p = max(lags)." else ""

  r_code <- glue::glue('# Vector autoregression (Stata: var {vars_txt}, lags({lag_spec}))
# Coefficients, R-sq, nobs and FPE/IC match Stata exactly. -- PARTIAL on inference:
# vars::VAR uses OLS df-adjusted SEs; Stata `var` uses ML SEs (divisor N), so
# standard errors / z / CIs differ by the df-correction factor.{note}
.var_fit <- vars::VAR(stats::na.omit(data[, c({cols})]), p = {p}, type = "{vtype}")
summary(.var_fit)',
    vars_txt = paste(vlist, collapse = " "), lag_spec = lag_spec,
    cols = cols, p = p, vtype = vtype, note = note)

  list(r_code = r_code, packages = "vars",
       analysis_type = "Vector Autoregression (VAR)",
       var_state = list(vars = vlist, p = p, fit_name = ".var_fit"))
}

# Impulse-response (Stata: irf create/table/graph). The orthogonalized IRF
# (oirf) table is EXACT to 6 dp when built from the ML residual covariance
# (Stata's Sigma_ml = crossprod(resid)/N), which vars::irf alone does not use.
convert_irf <- function(parsed, dta_info) {
  body <- trimws(remove_command_keyword(parsed$body, "irf"))
  # first token is the subcommand: create / table / graph
  sub <- tolower(strsplit(body, "\\s+")[[1]][1] %||% "")
  opts <- parsed$options %||% list()

  if (sub == "create") {
    steps <- suppressWarnings(as.integer(opts$step %||% 8L))
    if (is.na(steps) || steps <= 0L) steps <- 8L
    r_code <- glue::glue('# irf create (Stata: irf create var, step({steps}))
# Build the orthogonalized IRF from the VAR fit using the ML residual
# covariance (Stata Sigma_ml, divisor N), so the OIRF matches Stata exactly
# (vars::irf alone uses the df-adjusted covariance and is slightly off).
.irf_steps <- {steps}
.oirf <- local({{
  v <- .var_fit; K <- length(v$varresult); N <- v$obs
  A <- vars::Acoef(v); p <- length(A)
  res <- stats::residuals(v)
  Sig_ml <- crossprod(res) / N
  P <- t(chol(Sig_ml))
  Phi <- vector("list", .irf_steps + 1); Phi[[1]] <- diag(K)
  for (i in 1:.irf_steps) {{
    S <- matrix(0, K, K)
    for (j in 1:min(i, p)) S <- S + Phi[[i - j + 1]] %*% A[[j]]
    Phi[[i + 1]] <- S
  }}
  vn <- names(v$varresult)
  function(impulse, response) {{
    ii <- match(impulse, vn); rr <- match(response, vn)
    vapply(0:.irf_steps, function(h) (Phi[[h + 1]] %*% P)[rr, ii], numeric(1))
  }}
}})
cat("Orthogonalized IRF prepared (", .irf_steps, "steps).\\n")',
      steps = steps)
    return(list(r_code = r_code, packages = "vars",
                analysis_type = "Orthogonalized IRF (create)"))
  }

  if (sub == "table") {
    impulse <- opts$impulse %||% ""
    response <- opts$response %||% ""
    if (!nzchar(impulse) || !nzchar(response)) {
      return(list(r_code = "# irf table: missing impulse()/response()",
                  packages = character(0), analysis_type = "Orthogonalized IRF (table)"))
    }
    r_code <- glue::glue('# irf table oirf, impulse({impulse}) response({response})
.tab <- data.frame(Step = 0:.irf_steps, oirf = .oirf("{impulse}", "{response}"))
print(.tab, row.names = FALSE)',
      impulse = impulse, response = response)
    return(list(r_code = r_code, packages = "vars",
                analysis_type = "Orthogonalized IRF (table)"))
  }

  # irf graph (and any other subcommand): cosmetic in Stata (exports a PNG,
  # no numeric output). Skip cleanly -- the oirf table above carries the values.
  list(r_code = paste0("# irf ", sub,
                       " (Stata cosmetic plot) -- skipped; see the irf table for values."),
       packages = character(0), analysis_type = "Orthogonalized IRF (graph, skipped)",
       skip = TRUE)
}

convert_regsave <- function(parsed, dta_info) {
  list(r_code = paste0("# regsave: save regression results to dataset\n",
                       "# R: use broom::tidy(model) to extract coefficients as data frame"),
       packages = "broom", analysis_type = "Save Regression Results")
}

convert_carryforward <- function(parsed, dta_info) {
  list(r_code = paste0("# carryforward: fill missing with last non-missing (LOCF)\n",
                       "# R: data <- data %>% tidyr::fill(variable, .direction = 'down')"),
       packages = "tidyr", analysis_type = "Carry Forward (LOCF)")
}

convert_mmoulton <- function(parsed, dta_info) {
  list(r_code = paste0("# mmoulton: Moulton regression for grouped data\n# Original: ", parsed$raw,
                       "\n# R: use lmtest::coeftest() with cluster-robust SE"),
       packages = c("lmtest", "sandwich"), analysis_type = "Moulton Regression")
}

convert_whitetst <- function(parsed, dta_info) {
  r_code <- 'skedastic::white_lm(model)  # White test for heteroskedasticity'
  list(r_code = r_code, packages = "skedastic", analysis_type = "White Test")
}

convert_marginsplot <- function(parsed, dta_info) {
  r_code <- glue::glue('# marginsplot: plot marginal effects
# R: library(marginaleffects)
# plot_slopes(model) or plot_predictions(model)')
  list(r_code = r_code, packages = "marginaleffects", analysis_type = "Margins Plot")
}

convert_tsfilter <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "tsfilter")
  # tsfilter hp varname = source, trend(trendvar)
  r_code <- glue::glue('# Time series filter (Stata: tsfilter)
# Original: {substr(parsed$raw, 1, 100)}
# R equivalent: use mFilter::hpfilter() for Hodrick-Prescott
# library(mFilter)
# hp_result <- hpfilter(data$variable, freq = 1600)  # freq=1600 for quarterly data
# data$trend <- hp_result$trend
# data$cycle <- hp_result$cycle')

  list(r_code = r_code, packages = "mFilter",
       analysis_type = "Time Series Filter")
}

convert_tssmooth <- function(parsed, dta_info) {
  r_code <- glue::glue('# Time series smoothing (Stata: tssmooth)
# Original: {substr(parsed$raw, 1, 100)}
# R equivalent: stats::filter() or forecast::ma()
# data$smoothed <- stats::filter(data$variable, filter = rep(1/k, k), sides = 2)')

  list(r_code = r_code, packages = character(),
       analysis_type = "Time Series Smoothing")
}

convert_svmat <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "svmat")
  vars <- parse_varlist(body)
  mat_name <- if (length(vars) > 0) vars[1] else "matrix_name"

  r_code <- glue::glue('# svmat: convert matrix to dataset variables
# Original: {parsed$raw}
# R: result_df <- as.data.frame({mat_name})
# data <- bind_cols(data, result_df)')

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Matrix to Variables")
}

convert_lowess <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "lowess")
  vars <- parse_varlist(body)
  yvar <- if (length(vars) > 0) vars[1] else "y"
  xvar <- if (length(vars) > 1) vars[2] else "x"

  r_code <- glue::glue('ggplot(data, aes(x = {xvar}, y = {yvar})) +
  geom_point(alpha = 0.3) +
  geom_smooth(method = "loess", se = TRUE) +
  theme_minimal() +
  labs(x = "{xvar}", y = "{yvar}")')

  list(r_code = r_code, packages = "ggplot2",
       analysis_type = "LOESS Smoothing Plot")
}

# ==============================================================================
# MATRIX / OUTPUT CONVERTERS
# ==============================================================================

convert_matrix <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "matrix")

  # Check for matrix drop
  if (grepl("^drop\\b", body, ignore.case = TRUE)) {
    return(list(r_code = "# matrix drop (skipped -- R handles memory automatically)",
                packages = character(), analysis_type = "Matrix Drop", skip = TRUE))
  }

  # Check for matrix rownames/colnames
  if (grepl("^(rownames|colnames)\\b", body, ignore.case = TRUE)) {
    return(list(
      r_code = paste0("# Matrix naming: ", parsed$raw, "\n# In R, use rownames()/colnames() on the matrix"),
      packages = character(), analysis_type = "Matrix Naming"
    ))
  }

  # Matrix assignment: matrix name = [values]
  # This is complex -- Stata matrix operations include concatenation with \ and ,
  r_code <- paste0("# TODO [STATA]: matrix operation\n# Original: ", parsed$raw,
                   "\n# Stata matrix algebra needs manual conversion to R's matrix()")

  list(r_code = r_code, packages = character(),
       analysis_type = "Matrix Operation")
}

convert_putexcel <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "putexcel")

  if (grepl("^set\\b", body, ignore.case = TRUE)) {
    # putexcel set "filename", replace
    file_match <- regexec('"([^"]+)"', body)
    filename <- if (file_match[[1]][1] > 0) regmatches(body, file_match)[[1]][2] else "output"

    r_code <- glue::glue('# putexcel set -> write results to Excel
# Use writexl::write_xlsx() or openxlsx::write.xlsx() to write results
# Original target: {filename}.xlsx')

    return(list(r_code = r_code, packages = character(),
                analysis_type = "Excel Output Setup"))
  }

  list(
    r_code = paste0("# putexcel: ", parsed$raw, "\n# Use writexl or openxlsx to write to Excel"),
    packages = character(),
    analysis_type = "Excel Output"
  )
}

convert_pctile <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, parsed$command_type)
  vars <- parse_varlist(body)
  var <- if (length(vars) > 0) vars[1] else "var"

  r_code <- glue::glue('# _pctile: compute percentiles
# Stata stores results in r(r1), r(r2), etc.
# R equivalent:
pctile_results <- quantile(data${var}, probs = c(0.01, 0.05, 0.10, 0.25, 0.50, 0.75, 0.90, 0.95, 0.99), na.rm = TRUE)
pctile_results')

  list(r_code = r_code, packages = character(),
       analysis_type = "Percentile Computation")
}

# ==============================================================================
# SUB-SCRIPT / SHELL CONVERTERS
# ==============================================================================

convert_do_command <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, parsed$command_type)
  filename <- gsub('"', '', trimws(body))

  list(
    r_code = paste0('# Stata: do "', filename, '"\n',
                    '# source("', filename, '.R")  # Convert sub-script separately'),
    packages = character(),
    analysis_type = "Execute Sub-Script"
  )
}

convert_shell <- function(parsed, dta_info) {
  body <- remove_command_keyword(parsed$body, "shell")

  list(
    r_code = paste0("# Shell command: ", body, "\n# system('", body, "')"),
    packages = character(),
    analysis_type = "Shell Command"
  )
}

# Q2b: hard-stop guard for `cd` to a path that almost certainly doesn't exist
# on the conversion runner. Stata's `cd` aborts the whole script at r(170)
# when the target directory is missing — none of the analyses below ever run.
# Mirroring that semantics here prevents OURS from cascading "object not
# found" / "Transformation failed" errors against an empty data frame after
# a failed `cd`. The chunk runs at knit time and calls knitr::knit_exit()
# when the directory is absent, so the rendered HTML LOOKS like the original
# Stata behavior: a single explanatory message and no further output.
convert_cd <- function(parsed, dta_info) {
  body <- parsed$body %||% ""
  body <- remove_command_keyword(body, "cd")
  # Strip any trailing options (cd "<path>", chunkname is rare but defensive)
  body <- sub(",.*$", "", body)
  path <- trimws(body)
  # Strip surrounding quotes (single or double)
  path <- gsub('^["\']|["\']$', "", path)
  # Windows paths: emit the path as an R raw-string literal so Windows-style
  # backslashes (`\\fs01\home$\...`) survive parse(text = ...) of the Rmd.
  # Plain string literals would interpret `\h`, `\f`, etc. as invalid escapes.
  path_lit <- r_string_lit(path)

  r_code <- glue::glue('# Stata: cd "{path}"
# Stata aborts at r(170) if this directory does not exist; mirror that
# behavior so subsequent analyses do not run against an empty data frame.
if (!nzchar({path_lit}) || !dir.exists({path_lit})) {{
  cat("> **\\u26a0 Stata `cd` to `", {path_lit}, "` could not be resolved at convert time.**\\n",
      "> The original Stata run would abort here at r(170); to mirror that\\n",
      "> behavior we stop knitting now rather than cascading errors against\\n",
      "> an empty working directory.\\n\\n", sep = "")
  knitr::knit_exit()
}} else {{
  setwd({path_lit})
}}')

  list(
    r_code = r_code,
    packages = character(),
    analysis_type = "Working Directory (cd)",
    is_transformation = TRUE
  )
}

# ==============================================================================
# UNSUPPORTED COMMAND HANDLER
# ==============================================================================

convert_unsupported <- function(parsed, dta_info) {
  # esc_r_comment() puts `# ` in front of EVERY line: an unsupported block
  # (`while ... { ... }`) arrives here with its line breaks.
  list(
    r_code = paste0(esc_r_comment(paste0("TODO [STATA]: ", parsed$command_type)),
                    "\n# Original Stata command:\n", esc_r_comment(parsed$raw),
                    "\n# This command requires manual conversion."),
    packages = character(),
    analysis_type = paste("Unsupported:", parsed$command_type)
  )
}
