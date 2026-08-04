# stata2rmarkdown

Convert Stata `.do` files to reproducible R Markdown reports using the
fixest + modelsummary + tidyverse ecosystem.

## Installation

Install from GitHub:

```r
# install.packages("remotes")
remotes::install_github("giladfeldman/STATA2Rmarkdown", subdir = "pkg/stata2rmarkdown")
```

## Quick Start

```r
library(stata2rmarkdown)

# One-step conversion: .do file to rendered R Markdown
result <- convert_do_to_rmd("analysis.do", dta_path = "data.dta")

# Or use the pipeline step-by-step:
parsed    <- parse_do("analysis.do")
converted <- convert_all_commands(parsed)
rmd       <- generate_rmd(
  dta_data = NULL, dta_path = NULL,
  parsed_syntax = parsed, converted_code = converted,
  output_dir = "output", base_name = "analysis"
)
```

## Features

- **55+ Stata commands** supported: `regress`, `xtreg`, `ivregress`, `logit`,
  `probit`, `egen`, `merge`, `reshape`, and more.
- **Macro expansion**: `local`, `global`, `foreach`, `forvalues` loops are
  resolved before conversion.
- **Expression converter**: Stata operators and functions translated to R
  equivalents (`ln()` -> `log()`, `~=` -> `!=`, `_n` -> `row_number()`, etc.).
- **Self-contained output**: generated `.Rmd` includes original Stata syntax as
  foldable code blocks for easy comparison.
- **Validated**: exact numerical match against Stata MP 19.5 for OLS, robust SE,
  panel FE/RE, IV/2SLS, logit, and probit models.
- **95.9% coverage** across 237 real `.do` files from academic research.

## License

MIT
