# stata2rmarkdown 0.3.0

## Corrected claims

* Earlier versions said they were "validated against Stata MP 19.5 with exact
  numerical matching" and reached "95.9% command coverage". The comparisons
  with Stata tested the R functions the package uses, mostly with R code written
  by hand, not the converted files, and allowed a small tolerance. The coverage
  counts behind the second figure give 92.5% (13,348 of 14,429 commands).


With the exceptions listed under "Changes
that alter a result" none of them changes the R code written for a command;
they change what the package says about that code.

## The conversion now reports its own status

* `convert_do_to_rmd()` returns `status` (`complete`, `partial`, `unrendered`,
  `failed`, `empty`), `ok` and `conversion`. `coverage` is kept, but it only
  counts commands for which some R code was written.
* Every command, and every weight, `if`, `in`, by-prefix and option on it, is
  entered in a ledger (`build_conversion_ledger()`). A piece that has no effect
  on the generated code is reported as not converted. Example: `regress y x
  [aw=w]` is still computed without the weight, and the report now says so at
  the top and ends as `partial`.
* Known substitutions are reported as approximated: `xtreg` without `fe`/`re`
  (fixed effects are fitted where Stata fits random effects), `margins` without
  `dydx()`, `ivregress liml`/`gmm`, `collapse` with a statistic that has no
  translation, `merge` (no `_merge`, unmatched rows not kept), `round()`,
  `substr()`, `subinstr()`, `max()`/`min()`, `sum()` in `generate`, ordered
  comparisons with missing and extended missing values, `td()`, `xtile`,
  `c.x#c.x`, `tobit` without `ll()`, `recode` with several variables or with
  a range, percentiles (`summarize, detail`, `tabstat`, `winsor`, `centile`,
  `egen pctile()`), `length()`, `inrange()`, `egen rank()`, `mixed` without
  `reml`, `ranksum`/`signrank` p-values, `esttab` (standard errors and other
  stars than asked for), `varsoc`, `pperron`, `var`, `ttest, welch`, `append`
  with several files. These rules also see a command behind `quietly`,
  `capture` or a by-prefix.
* `eststo name: command` is reported as not converted (the command after the
  colon is not run). A sort order in `bysort g (s):` that the R code does not
  apply is reported where the order matters (`_n`, subscripts, running sums).
* When the .do file loads no data file, the report runs every data command
  before every analysis. A data command that follows an analysis in the file
  (also `preserve`/`restore` around a subset, and `eststo` after a model) is
  now reported as a changed order of commands; the order itself is unchanged.
* An option that asks for what the R code does anyway (`xtreg, fe`,
  `tobit, ll(0)`, `destring, force`, `esttab, se`, `mixed, reml`) is no longer
  listed as dropped.
* The report carries a "Conversion status" section at the top and a "Run
  status" section at the end. An analysis that fails while the report is
  rendered is counted; a report that stops before its end (for example because
  the data file could not be loaded) is `failed`.
* New exported functions: `build_conversion_ledger()`, `conversion_outcome()`,
  and the ledger and escaping helpers shared with the other converters.

## Text from the .do file stays text

* The report title, headings, the original syntax blocks and comments written
  into generated code are escaped for the place they are written to.
* `label variable` text is written as one R string, whatever it contains.

## Changes that alter a result

* `use "file.dta"` reads the file when it exists. A bundled dataset of the same
  name is used only when the file is not there (it used to replace the user's
  own file), and that substitution is now counted as a note, so the report
  does not end as `complete`. `sysuse` and `webuse` still read the bundled
  dataset first, as Stata reads its own shipped datasets.
* Data passed through `dta_path` (no `use` in the .do file): a value-labelled
  number stays a number, as it does after `use`. It used to become a factor,
  which lost its mean, gave a regression one coefficient per value and turned a
  labelled 0/1 outcome into all ones.
* A `//` comment that contains `/*` (a banner such as `//*****`) no longer
  opens a block comment. Before, every command up to the next `*/` was dropped.
  The same holds for text after `///`.
* `decode` writes the value labels of the data passed through `dta_path`. A
  variable without known value labels is an error, as in Stata.
* Weights written as `[w=]`, `[weight=]`, `[freq=]` or `[cellsize=]` are read
  as weights (and reported as not applied) instead of being left in the
  variable list.
* `eststo clear` clears the list of stored models.
* A file that `append` cannot load is counted as a note.

## Other fixes

* A .do file with no command no longer stops with "invalid subscript type".
* A `dta_path` that does not exist is an error instead of being ignored.
* `base_name` must be a plain file name.
* The author's ORCID in DESCRIPTION, the README and the package help page.

# stata2rmarkdown 0.2.1

- Stata expression-lexer parity: whitespace-separated name fragments inside
  parenthesized RHS subexpressions now glue into one identifier, as real Stata
  does (`(cd_ed_ con _1 -1)/6` == `(cd_ed_con_1 -1)/6`; verified Stata 19+14).
  Scoped precisely: no gluing at expression top level, in `if` qualifiers,
  varlists, factor/time-series operands, or the LHS — real Stata errors there
  (r(198)), and so does the generated R. Closes the b34jg residual errors
  (YELLOW -> GREEN). Evidence: 2Rmarkdown
  docs/FINDINGS_2026-08-05_reopened_rejections_audit.md §1.

# stata2rmarkdown 0.2.0

First publish since 2026-03-29 — this release carries ~35 commits of fixes
developed in the app repo since 0.1.0. Highlights:

## Numeric correctness

* `ttest x, by(g)` now defaults to `var.equal = TRUE`, matching Stata's pooled
  default rather than R's Welch default — a silent cross-language trap.
* `correlate` honours `if` filters and listwise deletion; `bysort`-relative
  `_n`/`_N`; `logit` binarises its outcome; `expand` implemented.
* `==.` / `!=.` missing-comparisons translate to `is.na()` rather than
  comparing against a literal.
* `predict` residuals for `fixest::feols` no longer come back all-NA.
* `encode`/`recode` `gen()` options, `r()` saved results, and a base-R
  `pwcorr` — the CSI multi-covariate model now reproduces Stata exactly.
* `recode` handles multi-value lists (e.g. `-9 -8 -1 = .`).

## Coverage

* Time-series engine: `varsoc`, `dfuller`, `pperron`, `var`, `irf`.
* Observation subscripting `var[_n±k]` maps to lag/lead.
* Stata date functions (`tm`/`tq`/`tw`/`th`/`ty`/`td` and the `mofd` family).
* Varlists and wildcards translate to valid R in `select`/`egen`/`rename`/`reshape`.
* `xtreg` consumes the `xtset` panel var and emits `plm` with `index=`.
* Mixed models, abbreviated label commands, `grstyle`.
* `split`, nested global-macro paths, multi-expression `display`.

## Output and robustness

* Analysis tables render as real HTML (fixes Unicode box-drawing mojibake),
  with a floating TOC and code folding.
* Per-`use` scoping: each `use` resets `data` and analyses follow in source order.
* Per-scope missing-data and `cd`-target guards; Windows paths emitted as R raw
  strings; weight specs stripped before parsing; string-aware `if`/`in`/`using`
  splitting; block-comment and macro-residue defenses.
* Generated reports link to the correct repository (was a `your-repo`
  placeholder — caught by the new publish guard).
* `R CMD check --as-cran` WARNINGs cleared.

# stata2rmarkdown 0.1.0

* Initial release
* Parse Stata .do files with 55+ command support
* Convert Stata commands to R using fixest + modelsummary + tidyverse
* Expression converter for Stata -> R syntax
* Macro expansion (local, global, foreach, forvalues)
* Generate reproducible R Markdown reports
* 95.9% command coverage across 237 real .do files
* Validated against Stata MP 19.5 -- exact numerical match
