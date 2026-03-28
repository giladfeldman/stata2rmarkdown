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
#'   \code{packages}, \code{analysis_type}, and \code{is_transformation}.
#' @export
convert_all_commands <- function(parsed_commands, dta_info = NULL) {
  results <- list()
  # Track stored estimation results for eststo/esttab
  model_store <- list()

  for (i in seq_along(parsed_commands)) {
    cmd <- parsed_commands[[i]]
    result <- convert_stata_to_r(cmd, dta_info)
    result$order <- i
    result$is_transformation <- cmd$command_type %in% DATA_COMMANDS
    results[[i]] <- result
  }

  # Remove NULL / skip results
  results <- results[!sapply(results, is.null)]
  results
}

#' Convert a single Stata command to R code
#'
#' Dispatches a parsed Stata command to the appropriate converter function
#' and returns the generated R code along with metadata.
#'
#' @param parsed_command A parsed command object from \code{\link{parse_do}}.
#' @param dta_info Data info from \code{\link{parse_dta}} (can be \code{NULL}).
#' @return A list with \code{r_code}, \code{packages}, \code{analysis_type}, etc.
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

    # --- Sub-script execution ---
    "do"             = convert_do_command,
    "run"            = convert_do_command,
    "include"        = convert_do_command,

    # --- More SSC packages ---
    "estout"         = convert_esttab,
    "estadd"         = convert_estadd,
    "csdid"          = convert_csdid,
    "dfuller"        = convert_dfuller,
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

  tryCatch(
    converter(parsed_command, dta_info),
    error = function(e) {
      list(
        r_code = paste0("# Error converting: ", cmd_type, "\n# ", e$message,
                        "\n# Original: ", parsed_command$raw),
        packages = character(),
        analysis_type = paste("Error:", cmd_type),
        error = e$message
      )
    }
  )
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

  r_code <- glue::glue('data <- haven::read_dta("{filename}")')

  # If there's an if-qualifier on use, add filter
  if (!is.null(parsed$if_qualifier)) {
    r_if <- convert_if_qualifier(parsed$if_qualifier)
    if (!is.null(r_if)) {
      r_code <- paste0(r_code, '\ndata <- data %>% filter(', r_if, ')')
    }
  }

  list(r_code = r_code, packages = c("haven", "dplyr"),
       analysis_type = "Data Loading", variables = parsed$variables)
}

convert_sysuse <- function(parsed, dta_info) {
  filename <- parsed$variables$filename
  if (is.null(filename)) filename <- parsed$body

  list(
    r_code = paste0('# Stata sysuse: ', filename,
                    '\n# Load equivalent R dataset or download from Stata press'),
    packages = character(),
    analysis_type = "Data Loading",
    skip = TRUE
  )
}

convert_webuse <- function(parsed, dta_info) {
  convert_sysuse(parsed, dta_info)
}

# ==============================================================================
# DATA MANIPULATION CONVERTERS
# ==============================================================================

convert_gen <- function(parsed, dta_info) {
  target <- parsed$variables$target
  expression <- parsed$variables$expression

  if (is.null(target) || nchar(target) == 0) {
    return(list(r_code = "# gen: could not parse target variable",
                packages = "dplyr", analysis_type = "Generate Variable"))
  }

  r_expr <- convert_stata_expr(expression)

  if (!is.null(parsed$if_qualifier)) {
    r_if <- convert_if_qualifier(parsed$if_qualifier)
    r_code <- glue::glue('data <- data %>% mutate({target} = ifelse({r_if}, {r_expr}, NA))')
  } else {
    r_code <- glue::glue('data <- data %>% mutate({target} = {r_expr})')
  }

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Generate Variable", variables = parsed$variables)
}

convert_replace <- function(parsed, dta_info) {
  target <- parsed$variables$target
  expression <- parsed$variables$expression
  r_expr <- convert_stata_expr(expression)

  if (!is.null(parsed$if_qualifier)) {
    r_if <- convert_if_qualifier(parsed$if_qualifier)
    r_code <- glue::glue('data <- data %>% mutate({target} = ifelse({r_if}, {r_expr}, {target}))')
  } else {
    r_code <- glue::glue('data <- data %>% mutate({target} = {r_expr})')
  }

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Replace Variable", variables = parsed$variables)
}

convert_drop <- function(parsed, dta_info) {
  vars <- parsed$variables$all

  if (!is.null(parsed$if_qualifier)) {
    # drop if condition -> filter out rows
    r_if <- convert_if_qualifier(parsed$if_qualifier)
    r_code <- glue::glue('data <- data %>% filter(!({r_if}))')
  } else if (length(vars) > 0) {
    # drop varlist -> remove columns
    vars_str <- paste0('"', vars, '"', collapse = ', ')
    r_code <- glue::glue('data <- data %>% select(-c({vars_str}))')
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
    vars_str <- paste0('"', vars, '"', collapse = ', ')
    r_code <- glue::glue('data <- data %>% select({vars_str})')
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

  # Parse recode rules: (old=new)
  case_whens <- sapply(rules, function(rule) {
    rule <- gsub("[()]", "", rule)
    parts <- strsplit(rule, "=")[[1]]
    if (length(parts) == 2) {
      old_val <- trimws(parts[1])
      new_val <- trimws(parts[2])
      if (tolower(old_val) == "else") {
        paste0("TRUE ~ ", new_val)
      } else if (grepl("/", old_val)) {
        # Range: 1/5 = 1
        range_parts <- strsplit(old_val, "/")[[1]]
        paste0(var, " >= ", range_parts[1], " & ", var, " <= ", range_parts[2], " ~ ", new_val)
      } else {
        paste0(var, " == ", old_val, " ~ ", new_val)
      }
    } else {
      paste0("# Could not parse recode rule: ", rule)
    }
  })

  case_str <- paste(case_whens, collapse = ",\n    ")
  r_code <- glue::glue('data <- data %>% mutate({var} = case_when(\n    {case_str}\n  ))')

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
    "rowmean"  = paste0("rowMeans(across(c(", paste(source_vars, collapse = ", "), ")), na.rm = TRUE)"),
    "rowtotal" = paste0("rowSums(across(c(", paste(source_vars, collapse = ", "), ")), na.rm = TRUE)"),
    "rowmin"   = paste0("pmin(", paste(source_vars, collapse = ", "), ", na.rm = TRUE)"),
    "rowmax"   = paste0("pmax(", paste(source_vars, collapse = ", "), ", na.rm = TRUE)"),
    "rowsd"    = paste0("apply(across(c(", paste(source_vars, collapse = ", "), ")), 1, sd, na.rm = TRUE)"),
    "rowmiss"  = paste0("rowSums(is.na(across(c(", paste(source_vars, collapse = ", "), "))))"),
    "rownonmiss" = paste0("rowSums(!is.na(across(c(", paste(source_vars, collapse = ", "), "))))"),
    "std"      = paste0("(", args, " - mean(", args, ", na.rm = TRUE)) / sd(", args, ", na.rm = TRUE)"),
    "iqr"      = paste0("IQR(", args, ", na.rm = TRUE)"),
    "pctile"   = paste0("quantile(", args, ", na.rm = TRUE)"),  # simplified
    "cut"      = paste0("cut(", args, ", breaks = 'auto')"),  # simplified
    "mode"     = paste0("names(sort(table(", args, "), decreasing = TRUE))[1]"),
    "concat"   = paste0("paste(", args, ", collapse = '')"),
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
  gen_var <- if (!is.null(parsed$options$generate) && is.character(parsed$options$generate)) {
    parsed$options$generate
  } else {
    paste0(var, "_enc")
  }
  r_code <- glue::glue('data <- data %>% mutate({gen_var} = as.integer(factor({var})))')
  list(r_code = r_code, packages = "dplyr", analysis_type = "Encode")
}

convert_decode <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) == 0) return(list(r_code = "# decode: no variable",
                                      packages = "dplyr", analysis_type = "Decode"))
  var <- vars[1]
  gen_var <- if (!is.null(parsed$options$generate) && is.character(parsed$options$generate)) {
    parsed$options$generate
  } else {
    paste0(var, "_str")
  }
  r_code <- glue::glue('data <- data %>% mutate({gen_var} = as.character(haven::as_factor({var})))')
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

  r_code <- glue::glue('
# Load merge dataset
merge_data <- haven::read_dta("{using_file}")

# Perform {merge_type} merge
data <- {join_fn}(data, merge_data, by = {by_str})

# Note: Stata creates _merge variable. To replicate:
# data$_merge <- ifelse(!is.na(data$key_var_from_master) & !is.na(data$key_var_from_using), 3,
#                       ifelse(!is.na(data$key_var_from_master), 1, 2))
')

  list(r_code = r_code, packages = c("dplyr", "haven"),
       analysis_type = "Merge", variables = parsed$variables)
}

convert_append <- function(parsed, dta_info) {
  using_file <- parsed$using
  if (is.null(using_file)) using_file <- "append_data.dta"
  using_file <- gsub('"', '', using_file)

  r_code <- glue::glue('
append_data <- haven::read_dta("{using_file}")
data <- bind_rows(data, append_data)
')

  list(r_code = r_code, packages = c("dplyr", "haven"),
       analysis_type = "Append", variables = parsed$variables)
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

  list(r_code = r_code, packages = "dplyr",
       analysis_type = "Collapse", variables = parsed$variables)
}

convert_reshape <- function(parsed, dta_info) {
  direction <- parsed$variables$direction
  stubs <- parsed$variables$stubs

  i_var <- parsed$options$i
  j_var <- parsed$options$j

  if (is.null(i_var)) i_var <- "id"
  if (is.null(j_var)) j_var <- "time"

  if (direction == "wide") {
    stubs_str <- paste(stubs, collapse = ", ")
    r_code <- glue::glue('data <- data %>% pivot_wider(\n  id_cols = {i_var},\n  names_from = {j_var},\n  values_from = c({stubs_str})\n)')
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
  body <- remove_command_keyword(parsed$body, "count_cmd")
  if_qual <- parsed$if_qualifier

  if (!is.null(if_qual)) {
    r_if <- convert_if_qualifier(if_qual)
    r_code <- glue::glue('cat("Count:", sum({r_if}, na.rm = TRUE), "\\n")')
  } else {
    r_code <- 'cat("Count:", nrow(data), "\\n")'
  }
  list(r_code = r_code, packages = character(), analysis_type = "Count Observations")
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
  panel_var <- if (length(vars) > 0) vars[1] else "id"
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
  r_code <- glue::glue('attr(data${var}, "label") <- "{label}"')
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

  if (is_fe) {
    r_code <- glue::glue('model <- fixest::feols({formula_str} | panel_var,\n  data = data{vcov_arg}\n)\nsummary(model)')
  } else if (is_re) {
    r_code <- glue::glue('# Random effects panel model\nmodel <- plm::plm({formula_str},\n  data = data, index = c(panel_var, time_var), model = "random"\n)\nsummary(model)')
  } else {
    r_code <- glue::glue('model <- fixest::feols({formula_str} | panel_var,\n  data = data{vcov_arg}\n)\nsummary(model)')
  }

  list(r_code = r_code, packages = c("fixest", "plm"),
       analysis_type = "Panel Regression", variables = parsed$variables)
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

  # fixest IV syntax: y ~ exog | endog ~ instruments
  exog_str <- if (length(exog) > 0) paste(exog, collapse = " + ") else "1"
  endog_str <- paste(endog, collapse = " + ")
  inst_str <- paste(instruments, collapse = " + ")

  formula_str <- paste0(depvar, " ~ ", exog_str, " | ", endog_str, " ~ ", inst_str)

  vcov <- get_vcov_spec(parsed$options)
  vcov_arg <- if (!is.null(vcov)) paste0(", ", vcov) else ""

  r_code <- glue::glue('model <- fixest::feols({formula_str},\n  data = data{vcov_arg}\n)\nsummary(model)')

  list(r_code = r_code, packages = "fixest",
       analysis_type = "IV Regression", variables = parsed$variables)
}

convert_ivreg2 <- function(parsed, dta_info) {
  convert_ivregress(parsed, dta_info)
}

# ==============================================================================
# BINARY / MULTINOMIAL CONVERTERS
# ==============================================================================

convert_logit <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  formula_str <- build_formula_str(depvar, indvars)

  r_code <- glue::glue('model <- glm({formula_str},\n  data = data, family = binomial(link = "logit")\n)\nsummary(model)')

  list(r_code = r_code, packages = "stats",
       analysis_type = "Logistic Regression", variables = parsed$variables)
}

convert_probit <- function(parsed, dta_info) {
  depvar <- parsed$variables$dependent
  indvars <- parsed$variables$independent
  formula_str <- build_formula_str(depvar, indvars)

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

convert_summarize <- function(parsed, dta_info) {
  vars <- parsed$variables$all

  if (length(vars) == 0) {
    r_code <- "summary(data)"
  } else {
    vars_str <- make_vars_str(vars)
    # Check for detail option
    if (isTRUE(parsed$options$detail) || isTRUE(parsed$options$d)) {
      r_code <- glue::glue('data %>%\n  select({paste(vars, collapse = ", ")}) %>%\n  summary()\n\n# Detailed percentiles\ndata %>%\n  select({paste(vars, collapse = ", ")}) %>%\n  summarise(across(everything(), list(\n    n = ~sum(!is.na(.)),\n    mean = ~mean(., na.rm = TRUE),\n    sd = ~sd(., na.rm = TRUE),\n    min = ~min(., na.rm = TRUE),\n    p25 = ~quantile(., 0.25, na.rm = TRUE),\n    p50 = ~median(., na.rm = TRUE),\n    p75 = ~quantile(., 0.75, na.rm = TRUE),\n    max = ~max(., na.rm = TRUE)\n  )))')
    } else {
      r_code <- glue::glue('data %>%\n  select({paste(vars, collapse = ", ")}) %>%\n  summary()')
    }
  }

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

convert_correlate <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) < 2) return(list(r_code = "# correlate: need at least 2 variables",
                                     packages = character(), analysis_type = "Correlation"))
  vars_str <- paste0('"', vars, '"', collapse = ', ')
  r_code <- glue::glue('cor(data[, c({vars_str})], use = "pairwise.complete.obs")')
  list(r_code = r_code, packages = character(),
       analysis_type = "Correlation Matrix", variables = parsed$variables)
}

convert_pwcorr <- function(parsed, dta_info) {
  vars <- parsed$variables$all
  if (length(vars) < 2) return(list(r_code = "# pwcorr: need at least 2 variables",
                                     packages = character(), analysis_type = "Correlation"))
  vars_str <- paste0('"', vars, '"', collapse = ', ')

  sig <- isTRUE(parsed$options$sig) || isTRUE(parsed$options$star)

  if (sig) {
    r_code <- glue::glue('Hmisc::rcorr(as.matrix(data[, c({vars_str})]))')
    list(r_code = r_code, packages = "Hmisc",
         analysis_type = "Pairwise Correlations", variables = parsed$variables)
  } else {
    r_code <- glue::glue('cor(data[, c({vars_str})], use = "pairwise.complete.obs")')
    list(r_code = r_code, packages = character(),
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

  if (!is.null(by_var)) {
    r_code <- glue::glue('t.test({var} ~ {by_var}, data = data)')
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
  r_code <- glue::glue('model <- aov({depvar} ~ factor({groupvar}), data = data)\nsummary(model)')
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

  r_code <- glue::glue('data${new_var} <- predict(model, newdata = data)')

  list(r_code = r_code, packages = character(),
       analysis_type = "Predict", variables = parsed$variables)
}

convert_margins <- function(parsed, dta_info) {
  # margins, dydx(x1 x2)
  dydx_vars <- if (!is.null(parsed$options$dydx) && is.character(parsed$options$dydx)) {
    parse_varlist(parsed$options$dydx)
  } else NULL

  if (!is.null(dydx_vars) && length(dydx_vars) > 0) {
    vars_str <- make_vars_str(dydx_vars)
    r_code <- glue::glue('marginaleffects::avg_slopes(model, variables = {vars_str})')
  } else {
    r_code <- 'marginaleffects::avg_slopes(model)'
  }

  list(r_code = r_code, packages = "marginaleffects",
       analysis_type = "Marginal Effects", variables = parsed$variables)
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
  list(
    r_code = '# Store model for later table output\nmodels[[length(models) + 1]] <- model',
    packages = character(),
    analysis_type = "Store Estimates"
  )
}

convert_esttab <- function(parsed, dta_info) {
  r_code <- 'modelsummary::modelsummary(models,\n  stars = c("*" = 0.1, "**" = 0.05, "***" = 0.01),\n  gof_omit = "AIC|BIC|Log",\n  output = "default"\n)'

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

  r_code <- glue::glue('# Dickey-Fuller unit root test
tseries::adf.test(data${var})')

  list(r_code = r_code, packages = "tseries", analysis_type = "Augmented Dickey-Fuller Test")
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

# ==============================================================================
# UNSUPPORTED COMMAND HANDLER
# ==============================================================================

convert_unsupported <- function(parsed, dta_info) {
  list(
    r_code = paste0("# TODO [STATA]: ", parsed$command_type,
                    "\n# Original Stata command:\n# ", parsed$raw,
                    "\n# This command requires manual conversion."),
    packages = character(),
    analysis_type = paste("Unsupported:", parsed$command_type)
  )
}
