# Write the analyses to a Word, HTML or Markdown document

Puts every analysis given into one document, ready to paste into a
paper: a Methods paragraph with the tests, checks and software (as from
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)),
a Results paragraph with one sentence per finding (as from
[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)),
a numbered table for each analysis, a numbered figure for each analysis
that has a plot, and the references.

## Usage

``` r
write_report(
  ...,
  file,
  title = NULL,
  alpha = 0.05,
  labels = NULL,
  digits = 1,
  figures = TRUE,
  software = TRUE,
  overwrite = FALSE,
  quiet = TRUE,
  lang = getOption("writR.lang", "en")
)
```

## Arguments

- ...:

  The analyses: results of the writR tests,
  [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md),
  [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md),
  [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md),
  [`corr_matrix()`](https://matcasti.github.io/writR/reference/corr_matrix.md),
  [`test_many()`](https://matcasti.github.io/writR/reference/test_many.md),
  [`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
  [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
  or
  [`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md).
  Names, when given, become the captions of their tables and figures.

- file:

  Path of the document to write, ending in `.docx`, `.html` or `.md`.

- title:

  Title of the document. Defaults to "Statistical report" (or "Informe
  estadistico" in Spanish).

- alpha:

  Significance level. Default `0.05`.

- labels:

  A named character vector that replaces variable names in the text,
  such as `c(sbp_post = "systolic pressure at 12 weeks")`. Defaults to
  the option `writR.labels`, so labels set once with
  `options(writR.labels = c(...))` apply to every sentence. Names
  without a label are written exactly as in the data.

- digits:

  Decimals of the descriptive statistics. Default `1`.

- figures:

  `TRUE` (default) adds a figure for each analysis that has a
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method.

- software:

  `TRUE` (default) names R and writR, with their versions, in the
  Methods.

- overwrite:

  `TRUE` replaces `file` if it exists.

- quiet:

  `FALSE` shows the progress of the rendering.

- lang:

  Language of the headings and text: `"en"` (English, the default) or
  `"es"` (Spanish). Defaults to the option `writR.lang`, so
  `options(writR.lang = "es")` sets it once for every call; see
  [writR-lang](https://matcasti.github.io/writR/reference/writR-lang.md).

## Value

The path of the document, invisibly.

## Details

The format follows the extension of `file`: `.docx` (Word), `.html` or
`.md` (GitHub Markdown, with the figures in a folder beside it). Writing
the document needs the packages rmarkdown and knitr and the program
pandoc, which comes with RStudio.

## See also

[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md),
[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md),
[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md).

## Examples

``` r
# \donttest{
if (rmarkdown::pandoc_available()) {
  f <- file.path(tempdir(), "report.docx")
  write_report(
    "Baseline characteristics" = table_one(clinic, arm, c(age, sex, bmi)),
    "Blood pressure after training" = two_sample(clinic, arm, sbp_post),
    file = f, overwrite = TRUE
  )
}
# }
```
