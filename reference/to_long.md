# Wide data to long format

Repeated measures are often stored one column per occasion (`pre`,
`post`). The paired tests of writR take one row per measurement, so
`to_long()` stacks those columns, keeping a subject identifier.

## Usage

``` r
to_long(data, cols, id = NULL, names_to = "time", values_to = "value")
```

## Arguments

- data:

  A data frame with one row per subject.

- cols:

  The columns to stack, with or without quotes: `c(pre, post)`,
  `c("pre", "post")` or a range such as `pre:post`.

- id:

  The subject identifier, with or without quotes. `NULL` (default)
  numbers the rows.

- names_to:

  Name of the new column that holds the occasion (the names of `cols`,
  as a factor in the order given).

- values_to:

  Name of the new column that holds the values.

## Value

A `data.table` with the columns `id` (or the name given), `names_to` and
`values_to`, plus every column of `data` that was not stacked.

## See also

[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
and
[`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md)
with `paired = TRUE`,
[`clean_data()`](https://matcasti.github.io/writR/reference/clean_data.md)
for the reverse with `wide = TRUE`.

## Examples

``` r
w <- data.frame(subject = 1:20, pre = rnorm(20, 140, 15), post = rnorm(20, 135, 15))
long <- to_long(w, c(pre, post), id = subject)
head(long)
#>    subject   time    value
#>      <int> <fctr>    <num>
#> 1:       1    pre 103.2397
#> 2:       2    pre 122.3754
#> 3:       3    pre 153.8613
#> 4:       4    pre 154.2816
#> 5:       5    pre 154.9481
#> 6:       6    pre 146.0631
two_sample(long, time, value, rowid = subject, paired = TRUE)
#> <writR> Paired t-test 
#>   value by time, n = 20 subjects
#>   t(19) = 0.99, p = .333, g = 0.21, 95% CI [-0.22, 0.64] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```
