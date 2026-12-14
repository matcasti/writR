# Visual tour

Every result in writR has a
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) method. The
figures show the data, not only the summaries, and put the test in the
subtitle, so a figure can go in a paper or a slide as it is. They are
ggplot2 objects, so anything can be changed with the usual `+`.

## One group against a value

``` r

plot(one_sample(clinic, sbp_pre, test.value = 140))
```

![](visual-tour_files/figure-html/unnamed-chunk-2-1.svg)

## Two groups

``` r

plot(two_sample(clinic, arm, sbp_post))
```

![](visual-tour_files/figure-html/unnamed-chunk-3-1.svg)

## Paired measures

Lines join the two measures of each person:

``` r

plot(two_sample(subset(stroop, time != "mid"), time, score,
                rowid = subject, paired = TRUE))
```

![](visual-tour_files/figure-html/unnamed-chunk-4-1.svg)

## Three or more groups

``` r

plot(k_sample(clinic, activity, steps))
```

![](visual-tour_files/figure-html/unnamed-chunk-5-1.svg)

## Repeated measures

``` r

plot(k_sample(stroop, time, score, rowid = subject, paired = TRUE))
```

![](visual-tour_files/figure-html/unnamed-chunk-6-1.svg)

## Factorial designs

Cell means with 95% confidence intervals:

``` r

plot(aov_r(stroop, score, between = gender, within = time, rowid = subject))
```

![](visual-tour_files/figure-html/unnamed-chunk-7-1.svg)

## Contingency tables

``` r

plot(contingency(clinic, activity, arm))
```

![](visual-tour_files/figure-html/unnamed-chunk-8-1.svg)

## Correlations

``` r

plot(corr_test(clinic, sbp_pre, sbp_post))
```

![](visual-tour_files/figure-html/unnamed-chunk-9-1.svg)

``` r

plot(corr_matrix(clinic, c("age", "bmi", "sbp_pre", "sbp_post", "steps")))
```

![](visual-tour_files/figure-html/unnamed-chunk-9-2.svg)

## Regression and models

A line, or lines by group, with its confidence band; the coefficients
when there is no single line to draw:

``` r

plot(linear_reg(clinic, c(sbp_pre, arm), sbp_post))
```

![](visual-tour_files/figure-html/unnamed-chunk-10-1.svg)

``` r

plot(linear_reg(clinic, c(sbp_pre, age, activity), sbp_post))
```

![](visual-tour_files/figure-html/unnamed-chunk-10-2.svg)

A mixed model: the line of the fixed effects with the fitted line of
each subject:

``` r

plot(mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject, random = "slope"))
#> Warning: the 'findbars' function has moved to the reformulas package. Please
#> update your imports, or ask an upstream package maintainer to do so.
```

![](visual-tour_files/figure-html/unnamed-chunk-11-1.svg)

A nonlinear curve, and several models of the same data:

``` r

treated <- Puromycin[Puromycin$state == "treated", ]
plot(nonlinear_reg(treated, conc, rate, model = "michaelis-menten"))
```

![](visual-tour_files/figure-html/unnamed-chunk-12-1.svg)

``` r

plot(compare_models(line = linear_reg(mtcars, hp, mpg),
                    quadratic = linear_reg(mtcars, hp, mpg, degree = 2),
                    exponential = nonlinear_reg(mtcars, hp, mpg, model = "exponential")))
```

![](visual-tour_files/figure-html/unnamed-chunk-12-2.svg)

## Equivalence

``` r

plot(equivalence_test(clinic, arm, age, bounds = 5))
```

![](visual-tour_files/figure-html/unnamed-chunk-13-1.svg)

## Descriptives

``` r

plot(desc_table(clinic, c("age", "bmi", "sbp_pre"), by = "arm"))
```

![](visual-tour_files/figure-html/unnamed-chunk-14-1.svg)

## Changing a figure

The figures use
[`theme_writr()`](https://matcasti.github.io/writR/reference/theme_writr.md)
and the colours of
[`writr_colors()`](https://matcasti.github.io/writR/reference/theme_writr.md).
Both can be replaced:

``` r

library(ggplot2)
plot(two_sample(clinic, arm, sbp_post)) +
  theme_minimal() +
  labs(x = NULL, y = "Systolic pressure after 12 weeks (mmHg)")
```

![](visual-tour_files/figure-html/unnamed-chunk-15-1.svg)

and used in your own figures:

``` r

ggplot(clinic, aes(sbp_pre, sbp_post, colour = arm)) +
  geom_point() +
  scale_colour_manual(values = unname(writr_colors()[c("groups1", "groups2")])) +
  theme_writr()
```

![](visual-tour_files/figure-html/unnamed-chunk-16-1.svg)

To change the colours of every writR figure at once, set the option
`writR.colors` with the names you want to replace:

``` r

options(writR.colors = list(groups1 = "#1B7837", groups2 = "#762A83"))
plot(two_sample(clinic, arm, sbp_post))
```

![](visual-tour_files/figure-html/unnamed-chunk-17-1.svg)

``` r

options(writR.colors = NULL)
```
