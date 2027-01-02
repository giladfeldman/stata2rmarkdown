# stata2rmarkdown 0.3.2

## Changes that alter a result

* **Missing values in conditions now count as in Stata, in every command.** In
  Stata a missing value is larger than any number and a condition is always
  true or false. `keep if y > 5` now keeps the rows where `y` is missing,
  `regress ... if y > 5` uses them, `replace w = 1 if y > 5` changes them and no
  longer erases `w` where `y` is missing, and `generate d = y > 5` gives 1
  there. In 0.3.1 only `count` did so, and the report was marked `complete`.
  **Convert files again that have a condition on a variable with missing
  values.** 84 conditions in up to 12 commands (675 combinations) were compared
  with Stata 19 and give the same rows.
* **`missing()` and `mi()` count an empty text as missing**, also in rows that
  `set obs` added: after `set obs 4` on two rows, `count if missing(s)` gives 2
  (it gave 0). They take several variables (`missing(y, s)`).
* `inrange()` with a missing value gives 0, and a missing bound is no bound.
  `cond()` inside another expression, and with a fourth argument, works.
* `!d == 1` is read as `(!d) == 1`, as in Stata, and `~` as another sign for
  `!`. `inlist()` with variables in the list (`inlist(1, a, b)`) compares
  within each row; it compared with all values of the columns.
* `in -3/l` selects the last three rows; it selected all of them.
* `egen tag()` gives 0 to a missing value, and `strlen()` of a missing text is 0.
* **`replace y = y[_n-1] if missing(y)`** is listed as approximated. Stata works
  row by row and fills a whole run of missing values; the R code fills one row.
* `if` together with `in` selects the rows that meet both, also when the
  condition contains "or". A condition on one observation (`if y[1] == 1`)
  holds for every row; it used to write the value of the first row into the
  whole column. `y<.` without spaces is read as a missing value.
* `generate a = "x" if ...` gives an empty text, not a missing value, in the
  other rows.
* A comparison inside `egen` (`egen n = total(y > 5)`) counts a missing value as
  Stata does.
* **`expand`** had four faults. A count that is missing, zero or negative
  deleted the row; Stata keeps it once. A count such as 2.7 was cut to 2; Stata
  rounds it to 3. Of an expression (`expand n - 1`) only the first word was
  read, so `n` was used. The copies stood beside their row; Stata puts them
  after the last row, which matters for a later `_n`.
* **`regress ... if y < r(mean)`** is listed as approximated, as are `anova`,
  `mixed` and `glm` with `r()` in the condition. Stata replaces `r()` before it reads the condition of
  these commands and can then compare with a missing value, which selects other
  rows than the number would. The R code uses the number. For `regress` the
  condition used to fail in R.

## Known limits

* Extended missing values (`.a` to `.z`) are not told apart from `.`; a
  comparison with one is listed as approximated.
* `max(a, b)` and `min(a, b)` give a missing value in R when one of them is
  missing; Stata ignores the missing one. Listed as approximated.
* After `generate b = a if ...` with a text variable `a`, the other rows of `b` are
  missing in R and empty in Stata; `if a != b` then selects them in R only.
* A comparison of two comparisons without brackets (`y > 4 == 1`) is no valid R
  code: the report shows an error at that command.

# stata2rmarkdown 0.3.1

## Changes that alter a result

* **`set obs #` now adds rows.** Earlier versions left the command out without
  saying so: with `set obs 4` on two rows, a following `count` printed 2 and
  the report was marked `complete`. **Convert files that use `set obs` again.**
  In the added rows every variable is missing (empty text for text variables);
  variable types, value labels and variable labels stay. A number below the
  current number of rows is an error, as in Stata.
* When `set obs` comes before the first `use`, or the file loads no data, the
  commands before the first `use` run in the order of the .do file.

* **`count` now sets `r(N)`.** With `summarize y`, `count`, `display r(N)` the
  report showed the number from `summarize`. `count if` and `count in` now treat
  a missing value as Stata does, as larger than any number, so `count if y > 5`
  includes the rows where `y` is missing. 68 conditions and ranges were compared with
  Stata 19 and give the same number. A `count` whose condition or range cannot
  be translated is listed as not converted and leaves no `r(N)`. **Other
  commands with `if` follow this rule from 0.3.2 on.**
* **A later command no longer gets an older `r()`, `e()` or model without a
  word, for the commands that were checked.** When the command that sets `r()`
  in Stata has no such value in the R code (`tabulate`, `centile`, `ttest`, a
  user-written command, ...), a later `r(...)` used to get the number of an
  earlier `summarize`. That command now stops with a message and is listed as
  not converted. The same holds for `e(...)`, `_b[...]` and `_se[...]`, and for
  `predict`, `margins`, `test`, `lincom`, `coefplot` and `eststo` after a model
  the R code did not fit (`heckman`, `estimates restore`, `eststo name: regress
  ...`, `version 14: regress ...`, a model inside `quietly { }` or inside a loop
  that could not be expanded): they used the model fitted before it. When the
  command that stops changes the data, later commands work on data it has not
  changed; the report says so.
  Which commands replace `r()` and `e()` was found by running them in Stata 19
  (for eleven user-written commands such as `esttab`, by reading their source).
  A program defined in the .do file counts as what its commands do. Any other
  command that is not on that list, such as a user-written one, counts as
  replacing both, so a value that is still right in Stata can be reported.
* `drop` and `keep` replace `r()` in Stata from version 15.1 on. After
  `summarize y`, `drop if z > 5`, a later `r(mean)` is therefore reported,
  unless the .do file sets an older `version`.
* `xtreg` stops when the data for which `xtset` was given are no longer in use.
  It used the old panel variable.
* `predict, residuals` and the other residual forms stop with a message when
  there is no fitted model. They gave a column of missing values.
* **Nothing passes from one report into the next.** Converting two files in one
  R session could put a mean of the first file into the report of the second.
  Each report now runs in an environment of its own. Within a report, a command
  that fails or is skipped leaves no older result behind.
* `drop _all` and `drop *` empty the data; before, the R code failed and the old
  rows stayed. `drop _all` followed by `set obs 100` now works.
* `append` after `clear`, or before any data are loaded, loads the file.
  `append` after `clear` used to add its rows to the old data.
* `summarize` without variables, with `_all` or with a wildcard now saves the
  results of the last variable, as Stata does.
* `restore, not` leaves the data as they are; it used to bring the preserved
  data back. `restore` also brings back the `xtset` setting of these data.
* `oneway` no longer replaces the fitted model that a later `predict` uses.

## Commands that were left out without a word are now reported

These are listed as not converted, so a file that was `complete` can now end as
`partial`. The R code written for them has not changed:

* `set` with a setting that can change data or results (`set type`,
  `set level`, `set emptycells`, ...) or that is not known. Settings that only
  change the display or limits (`set more off`, `set matsize`) stay unlisted.
* `clear` when the R code of later commands still works on the data loaded
  before, for example because the next command that loads data has no R code.
  This includes data given to the converter together with the .do file.
* `sysuse`, `import` and other loaders without R code: the entry now says that
  the following commands still work on the data loaded before.
* `version #: command`, `display` of a value, and `local ++i` / `local --i`.

## Known limits

* **Missing values in `if`** (fixed in 0.3.2). The R code for every command
  other than `count` leaves out the rows where the variable is missing.
* A .do file without `set obs` and without a data file keeps the earlier
  layout: every data command runs before every analysis. Where that changes
  the order of the .do file, the report marks it as approximated.
* `set obs` takes a whole number, or arithmetic with `_N` such as
  `` `=_N+1' ``. Other forms (`set obs 1e4`, a number computed in another way)
  get no R code and are reported as not converted.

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
