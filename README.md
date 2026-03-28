# stata2rmarkdown

Convert Stata `.do` files to reproducible R Markdown reports.

Deterministic converter targeting the **fixest + modelsummary + tidyverse** ecosystem, designed for academic economics and finance research replication.

## Installation

```r
# Install from GitHub
devtools::install_github("giladfeldman/stata2rmarkdown")
```

## Quick Start

```r
library(stata2rmarkdown)

# Convert a .do file to R Markdown
result <- convert_do_to_rmd("analysis.do", dta_path = "data.dta")

# Or step by step:
parsed <- parse_do("analysis.do")
converted <- convert_all_commands(parsed, dta_info = NULL)
```

## What it does

- **Parses** Stata .do files: comments, continuations, `#delimit`, macros, prefixes, 70+ command patterns
- **Expands** macros: `local`, `global`, `foreach`, `forvalues` with static expansion
- **Converts** commands to R: `regress` → `fixest::feols()`, `xtreg` → panel FE/RE, `ivregress` → IV/2SLS, `logit`/`probit` → `glm()`, `egen` → `dplyr::mutate()`, and 60+ more
- **Generates** self-contained R Markdown with original Stata syntax preserved as foldable comments

## Validation

Validated against **Stata MP 19.5** with exact numerical matching:

| Test | Checks | Result |
|------|--------|--------|
| 10-article Stata-vs-R comparison | 196 | 100% pass |
| Wooldridge textbook (15 regressions) | 251 | 100% pass |
| OLS coefficients & robust SE | — | Match to 10+ decimal places |
| Multi-article corpus (237 .do files) | 10,946 commands | 95.9% coverage |

Methods validated: OLS, robust SE (HC1), panel FE/RE, clustered SE, IV/2SLS, probit, logit, LPM.

## Supported Commands

**Regression**: `regress`, `reghdfe`, `xtreg`, `areg`, `ivregress`, `logit`, `probit`, `ologit`, `tobit`, `poisson`

**Data**: `gen`, `replace`, `egen`, `drop`, `keep`, `rename`, `sort`, `merge`, `append`, `collapse`, `reshape`, `recode`, `destring`, `encode`

**Output**: `summarize`, `tabulate`, `describe`, `correlate`, `ttest`, `outreg2`, `esttab`, `estout`

**Post-estimation**: `predict`, `margins`, `test`, `lincom`

**Graphics**: `histogram`, `scatter`, `graph twoway`, `binscatter`, `coefplot`

**SSC packages**: `winsor`, `reghdfe`, `outreg2`, `estout`, `binscatter`, `csdid`

## License

MIT
