# Style guide for contributors

writR follows one rule above the others: **a result is not finished
until it can be read, seen, tabulated and described**. Every test
returns the same kind of object, every object prints, plots, becomes a
table and a sentence, and every one of those paths is tested. This page
says how, and which checks enforce it. It is meant for anyone who adds
to the package, and it also tells users what they can count on.

## The promise to users

| Every… | …has | Checked by |
|----|----|----|
| exported function | a help page with its value, runnable examples and links to related functions | `test-conventions.R`, `R CMD check` |
| exported function | at least one test that calls it | `test-conventions.R` |
| exported function and article | a place on the website | `test-conventions.R` |
| result | [`print()`](https://rdrr.io/r/base/print.html), [`plot()`](https://rdrr.io/r/graphics/plot.default.html), [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html), [`lablr()`](https://matcasti.github.io/writR/reference/lablr.md), [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md) and [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md) | `test-conventions.R` (the result contract) |
| statistic | agreement with a reference implementation (stats, effectsize, WRS2, PMCMRplus, afex) | `test-*.R` |
| function and method | a warning when an argument is misspelled, with the closest name | `test-conventions.R` |
| line of code | ASCII only, with other characters as `\u` escapes | `test-conventions.R` |

## The result contract

A test returns a list of class `c("writR", "writR.<kind>")` built by one
internal constructor, `.new_result()`, with the same fields in the same
order:

``` r

names(unclass(two_sample(clinic, arm, sbp_post)))
#>  [1] "y"           "x"           "statistic"   "df"          "df.error"   
#>  [6] "p.value"     "method"      "alternative" "estimate"    "conf.level" 
#> [11] "conf.low"    "conf.high"   "effectsize"  "n_obs"
```

`y`, `x`, `statistic`, `df`, `df.error`, `p.value`, `method`,
`alternative`, `estimate`, `conf.level`, `conf.low`, `conf.high`,
`effectsize` and `n_obs`. The data, the assumption checks and the
details a method needs are attributes (`"data"`, `"assumptions"`,
`"info"`); `info$removed` counts the rows or subjects left out for
missing values, which [`print()`](https://rdrr.io/r/base/print.html) and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
report. Tables of results (ANOVA terms, post-hoc comparisons,
correlation matrices) are `data.table`s with the same columns, one row
per term or pair. A new test adds a `kind`, not a new shape, so
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md),
[`plot()`](https://rdrr.io/r/graphics/plot.default.html),
[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md),
[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
and
[`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
keep working.

Functions that take several columns
([`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
[`test_many()`](https://matcasti.github.io/writR/reference/test_many.md),
[`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md),
[`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md))
accept them with or without quotes, in
[`c()`](https://rdrr.io/r/base/c.html) or as a range (`age:bmi`),
through the internal `.select_cols()`. When one of these functions calls
another, it passes the names as strings with
[`do.call()`](https://rdrr.io/r/base/do.call.html).

## Names

- Functions are `snake_case` and say what they do or return:
  [`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
  [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md),
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md).
  Two names from version 1 keep their dots
  ([`is_var.equal()`](https://matcasti.github.io/writR/reference/is_var_equal.md),
  [`style.p()`](https://matcasti.github.io/writR/reference/style_p.md))
  as deprecated aliases so that old scripts still run.
- Arguments follow base R where it has a convention (`conf.level`,
  `alternative`, `p.adjust.method`, `var.equal`) and writR’s own
  elsewhere (`type`, `rowid`, `paired`, `character.only`).
- Every test takes the data first, then the grouping variable `x`, then
  the response `y`, unquoted or quoted.

## Arguments and messages

Inputs are checked at the door with the internal helpers
`.check_scalar()`, `.check_flag()`, `.check_choice()`,
`.check_columns()` and `.check_numeric()`. A message names the argument
in backticks, says what it must be and, when a name was misspelled,
suggests the closest one:

``` r

two_sample(clinic, arm, sbpost)
#> Error:
#> ! `y` names a column that is not in `data`: "sbpost". Did you mean "sbp_post"?
corr_test(clinic, age, sbp_pre, rank.method = "kendal")
#> Error:
#> ! `rank.method` must be one of "spearman", "kendall". Did you mean "kendall"?
```

Functions and methods with `...` call `.check_dots()`, so a misspelled
argument warns instead of being silently ignored:

``` r

res <- two_sample(clinic, arm, sbp_post, effsize_type = "d")
#> Warning: `two_sample()` ignored unknown argument(s): `effsize_type` (did you
#> mean `effsize.type`?).
```

## Numbers

- Statistics, effect sizes and intervals have two decimals; *p* values
  have three and no leading zero, `< .001` below that
  ([`style_p()`](https://matcasti.github.io/writR/reference/style_p.md)).
- Quantities bounded by one (correlations, proportions of variance) drop
  the leading zero, as APA style asks; unbounded ones (*d*, *g*, *t*)
  keep it.
- Exact solutions come before approximations: closed-form formulas are
  used where they exist (Games-Howell, Dunn, Durbin-Conover,
  sphericity), and each is tested against a reference implementation.
- Greek letters go through `.sym()`, which honours
  `options(writR.ascii = TRUE)`.

## Plots

Every plot is a ggplot built from the data of the result, in
[`theme_writr()`](https://matcasti.github.io/writR/reference/theme_writr.md)
(or the theme in `options(writR.theme = ...)`) with the colours of
[`writr_colors()`](https://matcasti.github.io/writR/reference/theme_writr.md),
and has the test in its subtitle. Points are shown, not only summaries.
Users can replace the theme with `+` and the colours with
`options(writR.colors = ...)`.

## Methods text

[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
describes only what was done: the checks that led to an automatic choice
(and only those that mattered), the test, the effect size, the
adjustment for multiplicity and the software. Every method and check it
names adds its reference, with a DOI where one exists. A new method adds
its sentence, its reference keys and a test that the reference appears.

## Tests

- Each statistic is checked against an independent implementation, not
  against itself: [`t.test()`](https://rdrr.io/r/stats/t.test.html),
  [`cor.test()`](https://rdrr.io/r/stats/cor.test.html), effectsize,
  WRS2, PMCMRplus, afex.
- `test-conventions.R` checks the promises in the table above for every
  export and every kind of result. A new export that is not documented,
  tested and on the website makes the suite fail.
- Plots are tested by building them
  ([`ggplot2::ggplot_build()`](https://ggplot2.tidyverse.org/reference/ggplot_build.html)),
  so errors in layers are caught without comparing images.

## Before a pull request

``` r

devtools::document()
devtools::test()
devtools::check()
pkgdown::build_site()
```
