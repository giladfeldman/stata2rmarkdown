## R CMD check results

0 errors | 0 warnings | 0 notes

## Test environments

* Windows 11 (local), R 4.4.2
* R CMD check --as-cran

## Downstream dependencies

This is the first CRAN submission of this package. There are no downstream dependencies.

## Package description

stata2rmarkdown converts Stata .do files (statistical analysis scripts) into
reproducible R Markdown reports. It parses 55+ Stata commands, translates them
to equivalent R code using fixest, modelsummary, and tidyverse packages, and
generates formatted R Markdown documents with original Stata syntax preserved.

The package has been validated against Stata MP 19.5 with exact numerical
matching across regression coefficients, standard errors, p-values, and
R-squared values for 251+ Wooldridge textbook regressions and 196 additional
10-article econometric analyses.
