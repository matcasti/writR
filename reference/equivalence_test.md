# Equivalence test with two one-sided tests (TOST)

Tests whether a mean difference is small enough to be ignored: inside
the equivalence bounds that you set before seeing the data. A
non-significant t-test does not show that two means are equal; an
equivalence test can. Two one-sided t-tests check that the difference is
above the lower bound and below the upper bound; equivalence is declared
when both are significant, which is the same as the \\1 - 2\alpha\\
confidence interval (90% for alpha = .05) lying inside the bounds.

## Usage

``` r
equivalence_test(
  data,
  x = NULL,
  y,
  rowid = NULL,
  paired = FALSE,
  bounds,
  bounds.type = "raw",
  test.value = 0,
  var.equal = FALSE,
  alpha = 0.05,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  A data frame.

- x:

  Grouping variable with two levels, or `NULL` for a one-sample test.

- y:

  Name of the numeric response, quoted or not.

- rowid:

  Name of the subject identifier, for paired data. If `NULL`, values are
  paired by their order within each level of `x`.

- paired:

  `TRUE` for repeated measures (the same subjects in both levels).
  Default `FALSE`.

- bounds:

  Equivalence bounds: one positive number for symmetric bounds
  (`-bounds`, `bounds`), or two numbers (lower, upper).

- bounds.type:

  `"raw"` (default; units of `y`) or `"d"` (standardized, multiplied by
  the SD of the data).

- test.value:

  For one sample: the value the mean is compared with. Default `0`.

- var.equal:

  For the parametric test on independent groups: `TRUE` for Student's
  t-test, `FALSE` (default) for Welch's. With `type = "auto"` Levene's
  test decides.

- alpha:

  Level of each one-sided test. Default `0.05`, which gives a 90%
  confidence interval.

- character.only:

  If `TRUE`, `y` is taken as a character string. Useful inside functions
  and loops.

- ...:

  Not used; unknown arguments give a warning.

## Value

A [writR
result](https://matcasti.github.io/writR/reference/writR-result.md)
whose `estimate` is the mean difference with its \\1 - 2\alpha\\
confidence interval, `statistic` and `df` are those of the one-sided
test with the larger p value, and `p.value` is that larger p value.
`attr(, "info")` holds the bounds, both one-sided tests and the
decision.

## Details

Designs:

- one sample (`x = NULL`): the mean of `y` against `test.value`;

- paired (`paired = TRUE`): the mean of the paired differences;

- two independent groups: Welch's t (default) or Student's t with
  `var.equal = TRUE`.

With `bounds.type = "d"` the bounds are standardized and multiplied by
the standard deviation of the data (the pooled SD for two groups, the SD
of the differences for paired data, the SD of `y` for one sample).
Bounds in the units of the response (`"raw"`, default) are easier to
justify, and are fixed before the data are seen.

## References

Schuirmann, D. J. (1987). A comparison of the two one-sided tests
procedure and the power approach for assessing the equivalence of
average bioavailability. *Journal of Pharmacokinetics and
Biopharmaceutics*, 15(6), 657-680.
[doi:10.1007/BF01068419](https://doi.org/10.1007/BF01068419)

Lakens, D. (2017). Equivalence tests: A practical primer for t tests,
correlations, and meta-analyses. *Social Psychological and Personality
Science*, 8(4), 355-362.
[doi:10.1177/1948550617697177](https://doi.org/10.1177/1948550617697177)

## See also

[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md)
for the usual test of a difference,
[`plot.writR()`](https://matcasti.github.io/writR/reference/plot.writR.md)
for the equivalence plot.

## Examples

``` r
# Are the two supplements equivalent within 3 units of tooth length?
eq <- equivalence_test(ToothGrowth, supp, len, bounds = 3)
eq
#> <writR> Two-sample TOST equivalence test (Welch) 
#>   len by supp, n = 60
#>   t(55.31) = 0.36, p = .641, MD = 3.70, 90% CI [0.47, 6.93] 
#>   Equivalence not shown: the 90% CI is not inside the bounds [-3.00, 3.00].
plot(eq)


# Paired: did the score change less than half a standard deviation?
st <- stroop[stroop$time != "post", ]
equivalence_test(st, time, score, rowid = subject, paired = TRUE,
                 bounds = 0.5, bounds.type = "d")
#> <writR> Paired TOST equivalence test 
#>   score by time, n = 60 subjects
#>   t(59) = 1.72, p = .046, MD = -5.18, 90% CI [-9.20, -1.17] 
#>   Equivalent: the 90% CI lies inside the bounds [-9.31, 9.31].
```
