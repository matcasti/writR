# Presidential approval in two surveys of the same voters

Approval of the US president by the same 1600 voters in two surveys a
month apart: the classic example of McNemar's test.

## Usage

``` r
approval
```

## Format

A data frame with 1600 rows and 3 columns:

- voter:

  Voter identifier.

- first:

  Opinion in the first survey: `approve` or `disapprove`.

- second:

  Opinion in the second survey.

## Source

Agresti, A. (2007). *An introduction to categorical data analysis* (2nd
ed., table 8.1). Wiley.
[doi:10.1002/0470114754](https://doi.org/10.1002/0470114754)

## See also

[`contingency()`](https://matcasti.github.io/writR/reference/contingency.md).

## Examples

``` r
table(approval$first, approval$second)
#>             
#>              approve disapprove
#>   approve        794        150
#>   disapprove      86        570
contingency(approval, first, second, paired = TRUE)
#> <writR> McNemar's Chi-squared test with continuity correction 
#>   first then second, n = 1600 subjects
#>   χ²(1) = 16.82, p < .001, g = .14, 95% CI [.07, .19] 
```
