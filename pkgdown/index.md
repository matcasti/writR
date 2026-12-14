
<div class="wr-hero">
<img src="logo.png" class="wr-hero-logo" alt="writR logo">
<div>
<p class="wr-hero-title">From the data frame to the results section</p>
<p class="wr-hero-lead">writR checks the assumptions of the usual inferential
tests, runs the one that fits (or the one you choose), and writes the result
the way a journal expects it: the numbers in APA style, an effect size with its
confidence interval, a figure, a table and a methods paragraph with
references.</p>
<p class="wr-hero-buttons">
<a class="btn wr-btn-solid btn-lg" href="articles/writR.html">Get started</a>
<a class="btn wr-btn-ghost btn-lg" href="articles/visual-tour.html">Visual tour</a>
<a class="btn wr-btn-ghost btn-lg" href="articles/function-guide.html">Which function do I need?</a>
<a class="btn wr-btn-ghost btn-lg" href="articles/faq.html">FAQ</a>
</p>
</div>
</div>

<div class="wr-badges">

[![CRAN status](https://www.r-pkg.org/badges/version/writR)](https://CRAN.R-project.org/package=writR)
[![R-CMD-check](https://github.com/matcasti/writR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/matcasti/writR/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/matcasti/writR/graph/badge.svg)](https://app.codecov.io/gh/matcasti/writR)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.4603838.svg)](https://doi.org/10.5281/zenodo.4603838)

</div>

## What it does

<div class="wr-cards">
<a class="wr-card" href="articles/choosing-a-test.html">
<span class="wr-card-step">Choose the test</span>
<span class="wr-card-text">Normality, equal variances, sphericity and expected counts checked; the parametric, rank-based or robust test chosen from them, or named by you.</span>
</a>
<a class="wr-card" href="articles/two-groups.html">
<span class="wr-card-step">Compare groups</span>
<span class="wr-card-text">One, two or many groups, independent or repeated, with <i>t</i> tests, ANOVA, Welch, Wilcoxon, Kruskal-Wallis, Friedman and trimmed means.</span>
</a>
<a class="wr-card" href="articles/factorial-anova.html">
<span class="wr-card-step">Factorial designs</span>
<span class="wr-card-text">Between, within and mixed ANOVA with partial omega squared and the sphericity correction each term needs.</span>
</a>
<a class="wr-card" href="articles/k-groups.html">
<span class="wr-card-step">Post-hoc tests</span>
<span class="wr-card-text">Games-Howell, Dunn, Durbin-Conover and paired comparisons, matched to the omnibus test and adjusted for multiplicity.</span>
</a>
<a class="wr-card" href="articles/correlations.html">
<span class="wr-card-step">Relate variables</span>
<span class="wr-card-text">Pearson, Spearman, Kendall and robust correlations, correlation matrices, chi-squared, Fisher and McNemar tests.</span>
</a>
<a class="wr-card" href="articles/equivalence.html">
<span class="wr-card-step">Show equivalence</span>
<span class="wr-card-text">Two one-sided tests for differences too small to matter, with bounds in raw units or standard deviations.</span>
</a>
<a class="wr-card" href="articles/tables.html">
<span class="wr-card-step">Tables for papers</span>
<span class="wr-card-text">Descriptives, the first table of a clinical paper, many outcomes with one correction and any result as a table.</span>
</a>
<a class="wr-card" href="articles/reporting.html">
<span class="wr-card-step">Write it up</span>
<span class="wr-card-text">Inline results for R Markdown and Quarto, and a methods paragraph that names every check, test and reference.</span>
</a>
</div>

## Gallery

<div class="wr-gallery">
<figure><a href="articles/two-groups.html"><img src="gallery/two-groups.svg" alt="Two groups compared with a t test"></a><figcaption>Two groups, every point shown</figcaption></figure>
<figure><a href="articles/k-groups.html"><img src="gallery/repeated.svg" alt="Repeated measures with lines per subject"></a><figcaption>Repeated measures, one line per person</figcaption></figure>
<figure><a href="articles/factorial-anova.html"><img src="gallery/factorial.svg" alt="Cell means of a mixed ANOVA"></a><figcaption>Interaction in a mixed ANOVA</figcaption></figure>
<figure><a href="articles/correlations.html"><img src="gallery/correlation.svg" alt="Scatter plot with regression line"></a><figcaption>A correlation with its interval</figcaption></figure>
<figure><a href="articles/correlations.html"><img src="gallery/matrix.svg" alt="Correlation matrix heat map"></a><figcaption>Correlation matrix, Holm-adjusted</figcaption></figure>
<figure><a href="articles/equivalence.html"><img src="gallery/equivalence.svg" alt="Equivalence test with bounds"></a><figcaption>Equivalence within set bounds</figcaption></figure>
</div>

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
