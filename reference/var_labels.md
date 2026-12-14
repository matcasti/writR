# Variable labels for text, tables and figures

Reads the labels stored in the columns of a data frame (the `"label"`
attribute that haven, labelled and Hmisc set when data come from SPSS,
Stata or SAS), so that they can be used as the words of the paper:
`options(writR.labels = var_labels(data))` makes
[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
[`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
and the figures use them.

## Usage

``` r
var_labels(data, ...)
```

## Arguments

- data:

  A data frame.

- ...:

  Extra labels, as `name = "label"`, that are added to (or replace)
  those stored in the columns.

## Value

A named character vector: names are column names, values are labels.
Columns without a label are left out.

## See also

[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
[`write_report()`](https://matcasti.github.io/writR/reference/write_report.md).

## Examples

``` r
d <- clinic
attr(d$sbp_post, "label") <- "systolic pressure after 12 weeks"
var_labels(d)
#>                           sbp_post 
#> "systolic pressure after 12 weeks" 
var_labels(d, arm = "group")
#>                           sbp_post                                arm 
#> "systolic pressure after 12 weeks"                            "group" 

old <- options(writR.labels = var_labels(d))
results_text(two_sample(d, arm, sbp_post))
#> Systolic pressure after 12 weeks was significantly higher in control (M
#> = 148.6, SD = 17.0) than in exercise (M = 141.0, SD = 13.6), t(118) =
#> 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85].
options(old)
```
