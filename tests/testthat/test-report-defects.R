# Regression tests for the 2026-10-31 walkthrough defects
# (summarize prints nothing, false HC1 note, title).

run_chunk_like_rmd <- function(r_code, data) {
  # Knit the code exactly as render_analysis_chunk() wraps it, so only what a
  # real report would show (explicit prints + the last auto-printed value) counts.
  env <- new.env(); env$data <- data
  src <- c("```{r, echo=FALSE}", "suppressMessages(library(dplyr))",
           "tryCatch({", r_code, "}, error = function(e) {",
           "  cat('**Analysis error:**', e$message, '\n')", "})", "```")
  paste(knitr::knit(text = paste(src, collapse = "
"), quiet = TRUE, envir = env),
        collapse = "
")
}

auto_path <- file.path("..", "..", "..", "..", "builtin-datasets", "auto.rds")
if (!file.exists(auto_path)) auto_path <- "builtin-datasets/auto.rds"

test_that("summarize prints a Stata-style table (Obs, Mean, Std. dev., Min, Max)", {
  skip_if_not(file.exists(auto_path))
  auto <- readRDS(auto_path)
  p <- parse_single_stata_command("summarize price mpg weight")
  r <- convert_stata_to_r(p, NULL)
  out <- run_chunk_like_rmd(r$r_code, auto)
  expect_match(out, "Std. dev.", fixed = TRUE)
  expect_match(out, "Obs", fixed = TRUE)
  expect_false(grepl("1st Qu", out))
  # Stata: price N=74 mean=6165.257 sd=2949.496 min=3291 max=15906
  expect_match(out, "6165.257", fixed = TRUE)
  expect_match(out, "2949.496", fixed = TRUE)
  expect_match(out, "15906", fixed = TRUE)
})

test_that("summarize with if-qualifier and saved r() still print", {
  skip_if_not(file.exists(auto_path))
  auto <- readRDS(auto_path)
  r <- convert_stata_to_r(parse_single_stata_command("summarize price if foreign == 1"), NULL)
  out <- run_chunk_like_rmd(r$r_code, auto)
  expect_match(out, "Mean", fixed = TRUE)
})

test_that("General Conversion Notes do not claim HC1 is Stata's default", {
  skip_if_not(file.exists(auto_path))
  tmp <- tempfile(); dir.create(tmp)
  p <- parse_single_stata_command("summarize price")
  conv <- list(convert_stata_to_r(p, NULL)); conv[[1]]$order <- 1L
  res <- generate_rmd(NULL, NULL, list(p), conv, tmp, base_name = "x")
  txt <- paste(readLines(res$rmd_path), collapse = "\n")
  expect_false(grepl("HC1 robust standard errors by default", txt, fixed = TRUE))
  expect_match(txt, "classical (IID)", fixed = TRUE)
})

test_that("report title uses the supplied report_title, not the file base name", {
  tmp <- tempfile(); dir.create(tmp)
  p <- parse_single_stata_command("summarize price")
  conv <- list(convert_stata_to_r(p, NULL)); conv[[1]]$order <- 1L
  res <- generate_rmd(NULL, NULL, list(p), conv, tmp, base_name = "input",
                      report_title = "car_prices")
  txt <- paste(readLines(res$rmd_path), collapse = "\n")
  # The title is written through esc_yaml(esc_markdown()) since the 2026-12-22 audit.
  expect_match(txt, paste0("title: ", esc_yaml(esc_markdown("Stata to R Conversion: car_prices"))), fixed = TRUE)
  expect_true(file.exists(file.path(tmp, "input.Rmd")))
})

test_that("bare summarize prints the Stata-style table for every numeric variable", {
  skip_if_not(file.exists(auto_path))
  out <- run_chunk_like_rmd(convert_stata_to_r(parse_single_stata_command("summarize"), NULL)$r_code,
                            readRDS(auto_path))
  expect_match(out, "Std. dev.", fixed = TRUE)
  expect_match(out, "6165.257", fixed = TRUE)
  expect_false(grepl("1st Qu", out))
})

test_that("summarize, detail tolerates a string variable (skipped, as Stata does)", {
  skip_if_not(file.exists(auto_path))
  d <- readRDS(auto_path); d$s <- "x"
  out <- run_chunk_like_rmd(
    convert_stata_to_r(parse_single_stata_command("summarize price s, detail"), NULL)$r_code, d)
  expect_false(grepl("Analysis error", out))
  expect_match(out, "price_p25", fixed = TRUE)
})

test_that("report title cannot inject inline R code or break the YAML", {
  tmp <- tempfile(); dir.create(tmp)
  p <- parse_single_stata_command("summarize price")
  conv <- list(convert_stata_to_r(p, NULL)); conv[[1]]$order <- 1L
  res <- generate_rmd(NULL, NULL, list(p), conv, tmp, base_name = "input",
                      report_title = "a`r 1+1`b\"c")
  txt <- readLines(res$rmd_path)
  expect_false(any(grepl("^title:.*`", txt)))
})
