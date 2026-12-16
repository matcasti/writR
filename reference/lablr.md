# Inline results in APA style

Writes the result of a test as the text that goes in a paper: the
statistic with its degrees of freedom, the p value, the effect size and
its confidence interval, for example
`t(98) = 2.51, p = .014, g = 0.50, 95% CI [0.10, 0.89]`. With
`markdown = TRUE` the symbols are written for R Markdown or Quarto, with
italics and LaTeX math.

## Usage

``` r
lablr(t, markdown = FALSE)
```

## Arguments

- t:

  A result of
  [`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md),
  [`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
  [`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md),
  [`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md),
  [`contingency()`](https://matcasti.github.io/writR/reference/contingency.md),
  [`autest()`](https://matcasti.github.io/writR/reference/autest.md),
  [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) or
  [`pairs_two_sample()`](https://matcasti.github.io/writR/reference/pairs_two_sample.md),
  or a data frame or list with the same fields.

- markdown:

  Logical. `TRUE` writes the labels with Markdown and LaTeX (for inline
  code in R Markdown or Quarto); the default `FALSE` writes plain text.
  With `options(writR.math = "unicode")`, `TRUE` writes Markdown italics
  with Unicode symbols instead of LaTeX (`*r*`, `*chi*` with a
  superscript two, `ln(*W*)`), which need no MathJax and read well when
  copied into a word processor. The option applies to every function
  with a `markdown` argument.

## Value

A list of class `writR_label` with the character elements `stats`
(statistic and degrees of freedom), `p`, `es` (effect size), `ci` (its
confidence interval) and `full` (all of them, separated by commas), each
with one value per row of `t`. For
[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) results
it is a `data.table` with one row per term and a column `x` naming the
term.

## Details

Following APA style, p values have no leading zero and are shown as
`p < .001` when smaller than that, effect sizes that cannot exceed one
(r, eta and omega squared, W, V) also have no leading zero, and degrees
of freedom are shown with decimals only when a correction (Welch,
Greenhouse-Geisser, Huynh-Feldt) makes them fractional.

## References

American Psychological Association (2020). *Publication manual of the
American Psychological Association* (7th ed.).
[doi:10.1037/0000165-000](https://doi.org/10.1037/0000165-000)

## See also

[`style_p()`](https://matcasti.github.io/writR/reference/style_p.md) for
the p values,
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
for the methods section, and the article *Reporting in R Markdown and
Quarto* on the package website.

## Examples

``` r
res <- two_sample(ToothGrowth, supp, len)
lablr(res)
#>           stats        p      es                 ci
#>          <char>   <char>  <char>             <char>
#> 1: ln(W) = 6.36 p = .064 r = .28 95% CI [-.01, .52]
#>                                                   full
#>                                                 <char>
#> 1: ln(W) = 6.36, p = .064, r = .28, 95% CI [-.01, .52]
lablr(res)$full
#> [1] "ln(W) = 6.36, p = .064, r = .28, 95% CI [-.01, .52]"
lablr(res, markdown = TRUE)$full
#> [1] "$\\ln(W)$ = 6.36, *p* = .064, $\\widehat{r}_{biserial}$ = .28, 95% CI [-.01, .52]"

# Every term of a factorial ANOVA
lablr(aov_r(stroop, score, between = gender, within = time, rowid = subject))
#>              x             stats        p       es                ci
#>         <char>            <char>   <char>   <char>            <char>
#> 1:      gender  F(1, 58) = 18.78 p < .001 ω² = .23 95% CI [.07, .40]
#> 2:        time  F(2, 116) = 5.99 p = .003 ω² = .01 95% CI [.00, .06]
#> 3: gender:time F(2, 116) = 41.93 p < .001 ω² = .08 95% CI [.01, .18]
#>                                                        full
#>                                                      <char>
#> 1:  F(1, 58) = 18.78, p < .001, ω² = .23, 95% CI [.07, .40]
#> 2:  F(2, 116) = 5.99, p = .003, ω² = .01, 95% CI [.00, .06]
#> 3: F(2, 116) = 41.93, p < .001, ω² = .08, 95% CI [.01, .18]
```
