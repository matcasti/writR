# The same comparison for several response variables

Runs [`autest()`](https://matcasti.github.io/writR/reference/autest.md)
on every variable of `vars`: numeric variables are compared across the
levels of `x` (or against `test.value` with no `x`) and categorical
variables are tested for association with `x` (or for equal proportions
with no `x`). Each test is chosen from its own assumption checks unless
`type` is set. Optionally, the p values are adjusted for the number of
variables.

## Usage

``` r
test_many(
  data,
  x = NULL,
  vars = NULL,
  rowid = NULL,
  paired = FALSE,
  type = "auto",
  p.adjust.method = "none",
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
  across the variables. Default `"none"`, as usual for a descriptive
  table; use `"holm"` when the variables answer one question together.

- ...:

  Further arguments for the tests, such as `test.value` or `conf.level`.

## Value

A `writR_many` table (a `data.table`) with one row per variable:
`variable`, the fields of a [writR
result](https://matcasti.github.io/writR/reference/writR-result.md),
`p.adjusted` and `p.adjust.method`. The full results are in
`attr(, "results")`.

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
#>  result                                                   
#>  t(118) = -1.37, p = .173, g = -0.25, 95% CI [-0.61, 0.11]
#>  χ²(1) = 1.68, p = .195, V = .10, 95% CI [.00, .30]       
#>  t(118) = 0.28, p = .778, g = 0.05, 95% CI [-0.30, 0.41]  
#>  t(118) = -0.26, p = .796, g = -0.05, 95% CI [-0.40, 0.31]
#>  ln(W) = 7.23, p = .029, r = -.23, 95% CI [-.42, -.03]    
report_table(tm)
#>  Effect  Test                                 Statistic      p    Effect size
#>  age     Two-sample t-test                    t(118) = -1.37 .173 g = -0.25  
#>  sex     Chi-squared test (Yates' correction) χ²(1) = 1.68   .195 V = .10    
#>  bmi     Two-sample t-test                    t(118) = 0.28  .778 g = 0.05   
#>  sbp_pre Two-sample t-test                    t(118) = -0.26 .796 g = -0.05  
#>  steps   Wilcoxon rank sum test               ln(W) = 7.23   .029 r = -.23   
#>  CI           
#>  [-0.61, 0.11]
#>  [.00, .30]   
#>  [-0.30, 0.41]
#>  [-0.40, 0.31]
#>  [-.42, -.03] 
```
