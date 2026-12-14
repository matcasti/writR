# Plot a writR result

Draws the data behind a test with the result as subtitle: a histogram
with the reference value for one sample, points and boxes per group
(with a line per subject for paired data), and bars of counts for
categorical tests. The mean of each group is a diamond (the trimmed mean
for robust tests, the median for rank tests).

## Usage

``` r
# S3 method for class 'writR_models'
plot(x, title = NULL, subtitle = NULL, ...)

# S3 method for class 'writR_reg'
plot(x, title = NULL, subtitle = NULL, ...)

# S3 method for class 'writR'
plot(x, title = NULL, subtitle = NULL, ...)

# S3 method for class 'writR_aov'
plot(x, title = NULL, subtitle = NULL, ...)
```

## Arguments

- x:

  A `writR` result, or a `writR_aov` table from
  [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md).

- title:

  Plot title. Default: the name of the test.

- subtitle:

  Plot subtitle. Default: the result from
  [`lablr()`](https://matcasti.github.io/writR/reference/lablr.md).

- ...:

  Not used; unknown arguments give a warning.

## Value

A ggplot object, drawn when printed, so it can be changed with `+`
before.

## See also

[`theme_writr()`](https://matcasti.github.io/writR/reference/theme_writr.md)
and
[`writr_colors()`](https://matcasti.github.io/writR/reference/theme_writr.md)
for the look,
[writR-result](https://matcasti.github.io/writR/reference/writR-result.md)
for the other methods.

## Examples

``` r
plot(two_sample(ToothGrowth, supp, len))

plot(k_sample(stroop, time, score, rowid = subject, paired = TRUE))

plot(contingency(mtcars, am, vs))


# Cell means with 95% confidence intervals of a factorial ANOVA
plot(aov_r(ToothGrowth, len, between = c("supp", "dose")))
```
