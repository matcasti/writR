![writR logo](logo.png)

From the data frame to the results section

writR checks the assumptions of the usual inferential tests, runs the
one that fits (or the one you choose), and writes the result the way a
journal expects it: the numbers in APA style, an effect size with its
confidence interval, a figure, a table and a methods paragraph with
references.

[Get started](https://matcasti.github.io/writR/articles/writR.md)
[Visual tour](https://matcasti.github.io/writR/articles/visual-tour.md)
[Which function do I
need?](https://matcasti.github.io/writR/articles/function-guide.md)
[FAQ](https://matcasti.github.io/writR/articles/faq.md)

[![CRAN
status](https://www.r-pkg.org/badges/version/writR)](https://CRAN.R-project.org/package=writR)
[![R-CMD-check](https://github.com/matcasti/writR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/matcasti/writR/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/matcasti/writR/graph/badge.svg)](https://app.codecov.io/gh/matcasti/writR)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.4603838.svg)](https://doi.org/10.5281/zenodo.4603838)

## What it does

[Choose the test Normality, equal variances, sphericity and expected
counts checked; the parametric, rank-based or robust test chosen from
them, or named by
you.](https://matcasti.github.io/writR/articles/choosing-a-test.md)
[Compare groups One, two or many groups, independent or repeated, with
*t* tests, ANOVA, Welch, Wilcoxon, Kruskal-Wallis, Friedman and trimmed
means.](https://matcasti.github.io/writR/articles/two-groups.md)
[Factorial designs Between, within and mixed ANOVA with partial omega
squared and the sphericity correction each term
needs.](https://matcasti.github.io/writR/articles/factorial-anova.md)
[Post-hoc tests Games-Howell, Dunn, Durbin-Conover and paired
comparisons, matched to the omnibus test and adjusted for
multiplicity.](https://matcasti.github.io/writR/articles/k-groups.md)
[Relate variables Pearson, Spearman, Kendall and robust correlations,
correlation matrices, chi-squared, Fisher and McNemar
tests.](https://matcasti.github.io/writR/articles/correlations.md) [Show
equivalence Two one-sided tests for differences too small to matter,
with bounds in raw units or standard
deviations.](https://matcasti.github.io/writR/articles/equivalence.md)
[Tables for papers Descriptives, the first table of a clinical paper,
many outcomes with one correction and any result as a
table.](https://matcasti.github.io/writR/articles/tables.md) [Write it
up Inline results for R Markdown and Quarto, and a methods paragraph
that names every check, test and
reference.](https://matcasti.github.io/writR/articles/reporting.md)

## Gallery

[![Two groups compared with a t
test](gallery/two-groups.svg)](https://matcasti.github.io/writR/articles/two-groups.md)

Two groups, every point shown

[![Repeated measures with lines per
subject](gallery/repeated.svg)](https://matcasti.github.io/writR/articles/k-groups.md)

Repeated measures, one line per person

[![Cell means of a mixed
ANOVA](gallery/factorial.svg)](https://matcasti.github.io/writR/articles/factorial-anova.md)

Interaction in a mixed ANOVA

[![Scatter plot with regression
line](gallery/correlation.svg)](https://matcasti.github.io/writR/articles/correlations.md)

A correlation with its interval

[![Correlation matrix heat
map](gallery/matrix.svg)](https://matcasti.github.io/writR/articles/correlations.md)

Correlation matrix, Holm-adjusted

[![Equivalence test with
bounds](gallery/equivalence.svg)](https://matcasti.github.io/writR/articles/equivalence.md)

Equivalence within set bounds

## Installation

``` r

install.packages("writR")                    # CRAN release
# install.packages("remotes")
remotes::install_github("matcasti/writR")    # development version
```

## A first example

``` r

library(writR)
res <- two_sample(clinic, arm, sbp_post)
res
#> <writR> Two Sample t-test
#>   sbp_post by arm, n = 120
#>   t(118) = 2.70, p = .008, g = 0.49, 95% CI [0.13, 0.85]

lablr(res)$full      # the result as text
plot(res)            # the figure
methods_text(res)    # a methods paragraph with references
```

## Citation

If writR helps your work, please cite it: `citation("writR")`.
