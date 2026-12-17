# The same comparison for several response variables

Runs [`autest()`](https://matcasti.github.io/writR/reference/autest.md)
on every variable of `vars`: numeric variables are compared across the
levels of `x` (or against `test.value` with no `x`) and categorical
variables are tested for association with `x` (or for equal proportions
with no `x`). Each test is chosen from its own assumption checks unless
`type` is set, or unless `consistent = TRUE`, which keeps one family of
tests for all the numeric variables. Optionally, the p values are
adjusted for the number of variables.

## Usage

``` r
test_many(
  data,
  x = NULL,
  vars = NULL,
  rowid = NULL,
  paired = FALSE,
  type = "auto",
  p.adjust.method = "holm",
  consistent = FALSE,
  character.only = FALSE,
  ...
)

# S3 method for class 'writR_many'
print(x, ...)
```

## Arguments

- data:

  A data frame.

- x:

  The grouping variable, with or without quotes, or `NULL`.

- vars:

  The response variables, with or without quotes: `c(age, bmi)`,
  `c("age", "bmi")` or a range such as `age:bmi`. Defaults to every
  column except `x`, `rowid` and identifiers (text columns, or columns
  named `id`, with a different value in each row).

- rowid:

  The subject identifier for paired designs, with or without quotes.

- paired:

  `TRUE` for repeated measures (the same subjects in both levels).
  Default `FALSE`.

- type:

  Test family: `"auto"` (default), `"p"` (parametric), `"np"`
  (non-parametric) or `"r"` (robust). Longer spellings such as
  `"parametric"` are accepted.

- p.adjust.method:

  Method of [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html)
  across the variables. Default `"holm"`, as in the other functions that
  make several tests; use `"none"` for unadjusted p values.

- consistent:

  With `type = "auto"`, `TRUE` uses one family of tests for all the
  numeric variables: rank-based tests for all of them when the checks
  lead away from the parametric test for any one, parametric tests
  otherwise. A table then describes every numeric variable in the same
  way (median and IQR, or mean and SD). The checks are kept with each
  result. Default `FALSE`: each test is chosen from its own checks.

- character.only:

  If `TRUE`, `y` is taken as a character string. Useful inside functions
  and loops.

- ...:

  Further arguments for the tests, such as `test.value` or `conf.level`.

## Value

A `writR_many` table (a `data.table`) with one row per variable:
`variable`, the fields of a [writR
result](https://matcasti.github.io/writR/reference/writR-result.md),
`p.adjusted` and `p.adjust.method`. The full results are in
`attr(, "results")`; a row of the table, such as `tm[variable == "y1"]`,
keeps the adjusted p value in
[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
while `attr(tm, "results")$y1` is the single test without the
adjustment. Variables left out are listed, with the reason, in
`attr(, "info")$dropped`, and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
mentions them.

## Details

A variable that cannot be tested (with no values in a level of `x`, say)
is left out with a message that names it and gives the reason, and the
other variables are still tested.

## See also

[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
for the descriptive table with these tests,
[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
to format it,
[`autest()`](https://matcasti.github.io/writR/reference/autest.md) for
one variable.

## Examples

``` r
tm <- test_many(clinic, x = "arm", vars = c("age", "sex", "bmi", "sbp_pre", "steps"))
tm
#> <writR> 5 variables compared by arm 
#>  variable test                                                        
#>  age      Two Sample t-test                                           
#>  sex      Pearson's Chi-squared test with Yates' continuity correction
#>  bmi      Two Sample t-test                                           
#>  sbp_pre  Two Sample t-test                                           
#>  steps    Wilcoxon rank sum test with continuity correction           
#>  result                                                    p.adjusted
#>  t(118) = -1.37, p = .173, g = -0.25, 95% CI [-0.61, 0.11] .692      
#>  χ²(1) = 1.68, p = .195, V = .10, 95% CI [.00, .30]        .692      
#>  t(118) = 0.28, p = .778, g = 0.05, 95% CI [-0.30, 0.41]   > .999    
#>  t(118) = -0.26, p = .796, g = -0.05, 95% CI [-0.40, 0.31] > .999    
#>  ln(W) = 7.23, p = .029, r = -.23, 95% CI [-.42, -.03]     .144      
report_table(tm)
#>  Effect  Test                                 Statistic      p (Holm)
#>  age     Two-sample t-test                    t(118) = -1.37 .692    
#>  sex     Chi-squared test (Yates' correction) χ²(1) = 1.68   .692    
#>  bmi     Two-sample t-test                    t(118) = 0.28  > .999  
#>  sbp_pre Two-sample t-test                    t(118) = -0.26 > .999  
#>  steps   Wilcoxon rank sum test               ln(W) = 7.23   .144    
#>  Effect size 95% CI       
#>  g = -0.25   [-0.61, 0.11]
#>  V = .10     [.00, .30]   
#>  g = 0.05    [-0.30, 0.41]
#>  g = -0.05   [-0.40, 0.31]
#>  r = -.23    [-.42, -.03] 

# One family of tests for every numeric variable
test_many(clinic, arm, c(age, bmi, steps), consistent = TRUE)
#> <writR> 3 variables compared by arm 
#>  variable test                                             
#>  age      Wilcoxon rank sum test with continuity correction
#>  bmi      Wilcoxon rank sum test with continuity correction
#>  steps    Wilcoxon rank sum test with continuity correction
#>  result                                                p.adjusted
#>  ln(W) = 7.32, p = .122, r = -.16, 95% CI [-.36, .04]  .244      
#>  ln(W) = 7.51, p = .908, r = .01, 95% CI [-.19, .22]   .908      
#>  ln(W) = 7.23, p = .029, r = -.23, 95% CI [-.42, -.03] .086      

# The text of one variable, with its adjusted p value, and the single test
tm <- test_many(clinic, arm, c(age, bmi, sbp_post))
results_text(tm[variable == "bmi"])
#> bmi did not differ significantly between control (M = 28.8, SD = 4.1)
#> and exercise (M = 28.6, SD = 3.1), t(118) = 0.28, p = .778, g = 0.05,
#> 95% CI [-0.30, 0.41] (Holm-adjusted p = .778).
results_text(attr(tm, "results")$bmi)
#> bmi did not differ significantly between control (M = 28.8, SD = 4.1)
#> and exercise (M = 28.6, SD = 3.1), t(118) = 0.28, p = .778, g = 0.05,
#> 95% CI [-0.30, 0.41].
```
