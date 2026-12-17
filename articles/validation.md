# Validation against reference implementations

A results sentence is only as good as the numbers inside it. writR
computes its tests either by calling base R and well established
packages, or with its own code where that is faster or where no package
reports what a paper needs. Either way, every number has to match the
implementation that defines it.

This article recomputes, each time the website is built, the results of
every statistical function in writR with the reference implementation
and prints both values side by side. The references are the functions
that the literature and the R community already rely on: **stats** (base
R), **afex** and **emmeans** for ANOVA, **effectsize** for effect sizes
and their intervals, **WRS2** for robust methods, **PMCMRplus** for
rank-based post hoc tests, **sandwich**, **lmtest** and **car** for
regression diagnostics, and **lme4**, **lmerTest** and **pbkrtest** for
mixed models.

## Summary

All **226 of 226** values agree with their reference. The largest
absolute difference is 1.1e-12, which is rounding error in the last
digits of double precision arithmetic: none of them would change a
single printed digit.

| Function | Comparisons | Agree | Largest difference |
|:---|---:|---:|---:|
| [`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md) | 8 | 8 | 0 |
| [`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md) | 20 | 20 | 1.5e-16 |
| [`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md) | 18 | 18 | 0 |
| [`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md) | 8 | 8 | 8.9e-16 |
| [`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) | 18 | 18 | 0 |
| [`aov_pairs()`](https://matcasti.github.io/writR/reference/aov_pairs.md) | 9 | 9 | 0 |
| [`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md) | 15 | 15 | 5.9e-14 |
| [`equivalence_test()`](https://matcasti.github.io/writR/reference/equivalence_test.md) | 3 | 3 | 8.9e-16 |
| [`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md) | 15 | 15 | 5.0e-17 |
| [`contingency()`](https://matcasti.github.io/writR/reference/contingency.md) | 9 | 9 | 0 |
| [`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md) | 7 | 7 | 1.1e-12 |
| [`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md) | 36 | 36 | 3.2e-14 |
| [`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md) | 12 | 12 | 0 |
| [`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md) | 6 | 6 | 0 |
| [`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md) | 42 | 42 | 5.6e-17 |

Each section below lists the values that were compared. The difference
is the absolute difference between the two numbers; `0` means they are
identical to the last bit.

## One and two samples

[`one_sample()`](https://matcasti.github.io/writR/reference/one_sample.md)
and
[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md)
reproduce [`t.test()`](https://rdrr.io/r/stats/t.test.html),
[`wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html) and the
robust tests of WRS2, with the effect sizes and intervals of effectsize.
The Yuen test is compared on the absolute value of t, because WRS2
reports it without sign.

| Case | Quantity | writR | Reference | Difference | Compared with |
|:---|:---|---:|---:|---:|:---|
| Student t | t | -1.201661 | -1.201661 | 0 | stats::t.test(), effectsize::hedges_g() |
|  | df | 59 | 59 | 0 |  |
|  | p | 0.2342964 | 0.2342964 | 0 |  |
|  | Hedges’ g | -0.1531519 | -0.1531519 | 0 |  |
|  | CI low | -0.4038269 | -0.4038269 | 0 |  |
|  | CI high | 0.09880323 | 0.09880323 | 0 |  |
| Wilcoxon signed-rank | V | 753.5 | 753.5 | 0 | stats::wilcox.test() |
|  | p | 0.3226788 | 0.3226788 | 0 |  |
| Welch t | t | 1.915268 | 1.915268 | 0 | stats::t.test() |
|  | df | 55.30943 | 55.30943 | 0 |  |
|  | p | 0.06063451 | 0.06063451 | 0 |  |
|  | t | 1.915268 | 1.915268 | 0 |  |
|  | df | 58 | 58 | 0 |  |
|  | p | 0.06039337 | 0.06039337 | 0 |  |
|  | Hedges’ g | 0.4880931 | 0.4880931 | 0 |  |
|  | CI low | -0.02123055 | -0.02123055 | 0 |  |
|  | CI high | 0.9933411 | 0.9933411 | 0 |  |
| Paired t | t | -2.156274 | -2.156274 | 0 | stats::t.test() |
|  | df | 59 | 59 | 0 |  |
|  | p | 0.03514988 | 0.03514988 | 0 |  |
| Mann-Whitney | W | 575.5 | 575.5 | 0 | stats::wilcox.test(), effectsize::rank_biserial() |
|  | p | 0.06366221 | 0.06366221 | 0 |  |
|  | rank-biserial r | 0.2788889 | 0.2788889 | 0 |  |
| Yuen trimmed means | \|t\| | 2.287342 | 2.287342 | 0 | WRS2::yuen() |
|  | df | 33.49113 | 33.49113 | 0 |  |
|  | p | 0.02862135 | 0.02862135 | 1.5e-16 |  |
| Paired Yuen | t | -1.820056 | -1.820056 | 0 | WRS2::yuend() |
|  | p | 0.07731154 | 0.07731154 | 4.2e-17 |  |

The robust one-sample test is the Tukey-McLaughlin trimmed t, which WRS2
does not export as a test of its own; its standard error is checked in
the test suite against
[`WRS2::trimse()`](https://rdrr.io/pkg/WRS2/man/trimse.html).

## Three or more groups

[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
reproduces Welch’s and Fisher’s one-way ANOVA, the Kruskal-Wallis and
Friedman tests, and the trimmed-means ANOVAs of WRS2.

| Case | Quantity | writR | Reference | Difference | Compared with |
|:---|:---|---:|---:|---:|:---|
| Welch ANOVA | F | 138.9083 | 138.9083 | 0 | stats::oneway.test() |
|  | df | 2 | 2 | 0 |  |
|  | df error | 92.21115 | 92.21115 | 0 |  |
|  | p | 1.505059e-28 | 1.505059e-28 | 0 |  |
| Fisher ANOVA | F | 119.2645 | 119.2645 | 0 | stats::oneway.test(), effectsize::F_to_omega2() |
|  | p | 1.669669e-31 | 1.669669e-31 | 0 |  |
|  | omega squared | 0.6119308 | 0.6119308 | 0 |  |
| Kruskal-Wallis | H | 96.93744 | 96.93744 | 0 | stats::kruskal.test(), effectsize::rank_epsilon_squared() |
|  | df | 2 | 2 | 0 |  |
|  | p | 8.918734e-22 | 8.918734e-22 | 0 |  |
|  | epsilon squared | 0.6505868 | 0.6505868 | 0 |  |
| Friedman | chi-squared | 4.133333 | 4.133333 | 0 | stats::friedman.test() |
|  | df | 2 | 2 | 0 |  |
|  | p | 0.1266071 | 0.1266071 | 0 |  |
| Trimmed-means ANOVA | F | 111.9502 | 111.9502 | 0 | WRS2::t1way() |
|  | p | 0 | 0 | 0 |  |
| Repeated trimmed means | F | 2.647106 | 2.647106 | 0 | WRS2::rmanova() |
|  | p | 0.0905361 | 0.0905361 | 0 |  |

## Repeated measures and factorial ANOVA

[`rm_anova()`](https://matcasti.github.io/writR/reference/rm_anova.md)
is compared with the univariate repeated-measures ANOVA of
[`aov()`](https://rdrr.io/r/stats/aov.html) and with the
Greenhouse-Geisser and Huynh-Feldt corrections of afex.
[`aov_r()`](https://matcasti.github.io/writR/reference/aov_r.md) is
compared with
[`afex::aov_ez()`](https://rdrr.io/pkg/afex/man/aov_car.html) (type III
sums of squares) and the partial omega squared of effectsize, and the
mixed design uses the same sphericity correction that writR chose.
[`aov_pairs()`](https://matcasti.github.io/writR/reference/aov_pairs.md)
is compared with the estimated marginal means of emmeans.

| Case | Quantity | writR | Reference | Difference | Compared with |
|:---|:---|---:|---:|---:|:---|
| Uncorrected | F | 3.538217 | 3.538217 | 8.9e-16 | stats::aov() with Error() |
|  | df | 2 | 2 | 0 |  |
|  | df error | 118 | 118 | 0 |  |
|  | p | 0.03218729 | 0.03218729 | 1.4e-17 |  |
| Sphericity corrections | GG epsilon | 0.8700334 | 0.8700334 | 6.7e-16 | afex::aov_ez() |
|  | p (GG) | 0.03870899 | 0.03870899 | 3.4e-16 |  |
|  | p (HF) | 0.03740351 | 0.03740351 | 3.3e-16 |  |
|  | Mauchly p | 0.009168835 | 0.009168835 | 2.4e-16 |  |
| Two-way between, type III | F supp | 15.57198 | 15.57198 | 0 | afex::aov_ez(), effectsize::omega_squared() |
|  | F dose | 91.99996 | 91.99996 | 0 |  |
|  | F supp:dose | 4.106991 | 4.106991 | 0 |  |
|  | p supp | 0.0002311828 | 0.0002311828 | 0 |  |
|  | p dose | 4.046291e-18 | 4.046291e-18 | 0 |  |
|  | p supp:dose | 0.02186027 | 0.02186027 | 0 |  |
|  | partial omega squared supp | 0.1954082 | 0.1954082 | 0 |  |
|  | partial omega squared dose | 0.752066 | 0.752066 | 0 |  |
|  | partial omega squared supp:dose | 0.09384698 | 0.09384698 | 0 |  |
| Mixed design | F gender | 18.77588 | 18.77588 | 0 | afex::aov_ez() |
|  | F time | 5.992616 | 5.992616 | 0 |  |
|  | F gender:time | 41.92726 | 41.92726 | 0 |  |
|  | df error gender | 58 | 58 | 0 |  |
|  | df error time | 116 | 116 | 0 |  |
|  | df error gender:time | 116 | 116 | 0 |  |
|  | p gender | 5.915169e-05 | 5.915169e-05 | 0 |  |
|  | p time | 0.003336502 | 0.003336502 | 0 |  |
|  | p gender:time | 1.982219e-14 | 1.982219e-14 | 0 |  |
| Dose contrasts (Holm) | difference | -9.13 | -9.13 | 0 | emmeans::emmeans(), pairs() |
|  | difference | -15.495 | -15.495 | 0 |  |
|  | difference | -6.365 | -6.365 | 0 |  |
|  | t | -7.950516 | -7.950516 | 0 |  |
|  | t | -13.49324 | -13.49324 | 0 |  |
|  | t | -5.54272 | -5.54272 | 0 |  |
|  | p adjusted | 2.371194e-10 | 2.371194e-10 | 0 |  |
|  | p adjusted | 1.852002e-18 | 1.852002e-18 | 0 |  |
|  | p adjusted | 9.121089e-07 | 9.121089e-07 | 0 |  |

## Post hoc comparisons

[`pairwise_test()`](https://matcasti.github.io/writR/reference/pairwise_test.md)
is compared with
[`pairwise.t.test()`](https://rdrr.io/r/stats/pairwise.t.test.html),
with the Games-Howell, Dunn and Durbin-Conover tests of PMCMRplus, and
with the robust linear contrasts of
[`WRS2::lincon()`](https://rdrr.io/pkg/WRS2/man/t1way.html).

| Case | Quantity | writR | Reference | Difference | Compared with |
|:---|:---|---:|---:|---:|:---|
| Games-Howell | p | 2.861547e-10 | 2.862135e-10 | 5.9e-14 | PMCMRplus::gamesHowellTest() |
|  | p | 0 | 0 | 0 |  |
|  | p | 5.577371e-07 | 5.577371e-07 | 5.0e-15 |  |
| Pooled t (Holm) | p | 1.754039e-15 | 1.754039e-15 | 0 | stats::pairwise.t.test() |
|  | p | 6.644464e-32 | 6.644464e-32 | 0 |  |
|  | p | 2.765638e-09 | 2.765638e-09 | 0 |  |
| Dunn | p | 1.019504e-09 | 1.019504e-09 | 0 | PMCMRplus::kwAllPairsDunnTest() |
|  | p | 2.000099e-22 | 2.000099e-22 | 0 |  |
|  | p | 0.0002774866 | 0.0002774866 | 0 |  |
| Durbin-Conover | p | 0.1996661 | 0.1996661 | 0 | PMCMRplus::durbinAllPairsTest() |
|  | p | 0.04494518 | 0.04494518 | 0 |  |
|  | p | 0.4625918 | 0.4625918 | 0 |  |
| Trimmed-means contrasts | p | 5.089262e-12 | 5.089262e-12 | 0 | WRS2::lincon() |
|  | p | 0 | 0 | 0 |  |
|  | p | 7.411997e-06 | 7.411997e-06 | 0 |  |

## Equivalence

[`equivalence_test()`](https://matcasti.github.io/writR/reference/equivalence_test.md)
runs two one-sided tests (TOST). Its p value is the larger of the two
one-sided [`t.test()`](https://rdrr.io/r/stats/t.test.html) p values,
and its interval is the `(1 - 2 * alpha)` interval of the difference.

| Case | Quantity | writR | Reference | Difference | Compared with |
|:---|:---|---:|---:|---:|:---|
| Welch TOST | p | 0.6407636 | 0.6407636 | 1.1e-16 | two one-sided stats::t.test() |
|  | 90% CI low | 0.4682687 | 0.4682687 | 6.1e-16 |  |
|  | 90% CI high | 6.931731 | 6.931731 | 8.9e-16 |  |

## Correlation

[`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md)
reproduces [`cor.test()`](https://rdrr.io/r/stats/cor.test.html) for
Pearson, Spearman and Kendall, and
[`WRS2::pbcor()`](https://rdrr.io/pkg/WRS2/man/pbcor.html) for the
percentage bend correlation.

| Case | Quantity | writR | Reference | Difference | Compared with |
|:---|:---|---:|---:|---:|:---|
| Pearson | t | -9.559044 | -9.559044 | 0 | stats::cor.test() |
|  | df | 30 | 30 | 0 |  |
|  | p | 1.293959e-10 | 1.293959e-10 | 0 |  |
|  | r | -0.8676594 | -0.8676594 | 0 |  |
|  | CI low | -0.9338264 | -0.9338264 | 0 |  |
|  | CI high | -0.7440872 | -0.7440872 | 0 |  |
| Spearman | S | 10292.32 | 10292.32 | 0 | stats::cor.test() |
|  | p | 1.487595e-11 | 1.487595e-11 | 0 |  |
|  | rho | -0.886422 | -0.886422 | 0 |  |
| Kendall | z | -5.798132 | -5.798132 | 0 | stats::cor.test() |
|  | p | 6.70577e-09 | 6.70577e-09 | 0 |  |
|  | tau | -0.7278321 | -0.7278321 | 0 |  |
| Percentage bend | t | -5.284906 | -5.284906 | 0 | WRS2::pbcor() |
|  | p | 1.041926e-05 | 1.041926e-05 | 5.0e-17 |  |
|  | r | -0.6943599 | -0.6943599 | 0 |  |

The confidence interval of Spearman’s rho, which
[`cor.test()`](https://rdrr.io/r/stats/cor.test.html) does not give,
uses Fisher’s z with the Bonett and Wright (2000) standard error; the
test suite checks it against that formula.

## Categorical data

[`contingency()`](https://matcasti.github.io/writR/reference/contingency.md)
reproduces [`chisq.test()`](https://rdrr.io/r/stats/chisq.test.html),
[`fisher.test()`](https://rdrr.io/r/stats/fisher.test.html) and
[`mcnemar.test()`](https://rdrr.io/r/stats/mcnemar.test.html), and the
bias-corrected Cramer’s V of effectsize.

| Case | Quantity | writR | Reference | Difference | Compared with |
|:---|:---|---:|---:|---:|:---|
| Goodness of fit | chi-squared | 1.5 | 1.5 | 0 | stats::chisq.test() |
|  | df | 2 | 2 | 0 |  |
|  | p | 0.4723666 | 0.4723666 | 0 |  |
| Independence | chi-squared | 91.6096 | 91.6096 | 0 | stats::chisq.test(), effectsize::cramers_v() |
|  | p | 1.055797e-21 | 1.055797e-21 | 0 |  |
|  | Cramer’s V | 0.1419712 | 0.1419712 | 0 |  |
| Fisher exact | p | 0.0719697 | 0.0719697 | 0 | stats::fisher.test() |
| McNemar | chi-squared | 16.8178 | 16.8178 | 0 | stats::mcnemar.test() |
|  | p | 4.114562e-05 | 4.114562e-05 | 0 |  |

## Assumption checks

The checks that decide which test `"auto"` runs are compared with their
definitions: Shapiro-Wilk per group, the Brown-Forsythe (median-centred
Levene) test, which is the one-way ANOVA of the absolute deviations from
each group’s median, and Mauchly’s test of sphericity.

| Case | Quantity | writR | Reference | Difference | Compared with |
|:---|:---|---:|---:|---:|:---|
| Brown-Forsythe (Levene) | F | 1.119186 | 1.119186 | 0 | stats::anova() on absolute deviations |
|  | p | 0.3412266 | 0.3412266 | 0 |  |
| Shapiro-Wilk per group | p ctrl | 0.7474734 | 0.7474734 | 0 | stats::shapiro.test() |
|  | p trt1 | 0.451944 | 0.451944 | 0 |  |
|  | p trt2 | 0.5642519 | 0.5642519 | 0 |  |
| Mauchly sphericity | W | 0.8506188 | 0.8506188 | 1.1e-12 | stats::mauchly.test() |
|  | p | 0.009168835 | 0.009168835 | 3.3e-13 |  |

## Regression and model comparison

[`linear_reg()`](https://matcasti.github.io/writR/reference/linear_reg.md)
computes its coefficients, standard errors and checks from a single QR
decomposition, without the n-by-n matrices that some packages form, so
it is compared carefully with [`lm()`](https://rdrr.io/r/stats/lm.html),
[`confint()`](https://rdrr.io/r/stats/confint.html),
[`AIC()`](https://rdrr.io/r/stats/AIC.html) and
[`BIC()`](https://rdrr.io/r/stats/AIC.html), with HC3 standard errors
from sandwich, the studentized Breusch-Pagan test of lmtest, variance
inflation factors from car and Cook’s distances.
[`nonlinear_reg()`](https://matcasti.github.io/writR/reference/nonlinear_reg.md)
is compared with [`nls()`](https://rdrr.io/r/stats/nls.html) and
[`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md)
with [`anova()`](https://rdrr.io/r/stats/anova.html).

[`mixed_reg()`](https://matcasti.github.io/writR/reference/mixed_reg.md)
fits its models with lme4 and takes its tests from lmerTest and
pbkrtest, so the comparison checks that each number reaches the right
column: coefficients, Satterthwaite and Kenward-Roger degrees of
freedom, confidence intervals, F tests of each term, standard deviations
and correlations of the random effects, and the likelihood-ratio test of
[`compare_models()`](https://matcasti.github.io/writR/reference/compare_models.md)
after refitting by maximum likelihood. Its marginal and conditional R
squared and ICC are computed by writR itself, from the variance
components, and are compared with their definitions (and with
performance where it is installed).

| Case | Quantity | writR | Reference | Difference | Compared with |
|:---|:---|---:|---:|---:|:---|
| Coefficients | b (Intercept) | 34.00288 | 34.00288 | 0 | stats::lm(), summary(), confint() |
|  | b wt | -2.878575 | -2.878575 | 0 |  |
|  | b hp | -0.03747873 | -0.03747873 | 0 |  |
|  | b am \[manual\] | 2.08371 | 2.08371 | 0 |  |
|  | SE (Intercept) | 2.642659 | 2.642659 | 4.4e-16 |  |
|  | SE wt | 0.9049705 | 0.9049705 | 0 |  |
|  | SE hp | 0.009605422 | 0.009605422 | 1.7e-18 |  |
|  | SE am \[manual\] | 1.37642 | 1.37642 | 0 |  |
|  | t (Intercept) | 12.86692 | 12.86692 | 3.6e-15 |  |
|  | t wt | -3.18085 | -3.18085 | 0 |  |
|  | t hp | -3.90183 | -3.90183 | 8.9e-16 |  |
|  | t am \[manual\] | 1.513862 | 1.513862 | 0 |  |
|  | p (Intercept) | 2.82403e-13 | 2.82403e-13 | 2.0e-27 |  |
|  | p wt | 0.003574031 | 0.003574031 | 0 |  |
|  | p hp | 0.0005464023 | 0.0005464023 | 3.1e-18 |  |
|  | p am \[manual\] | 0.1412682 | 0.1412682 | 0 |  |
|  | CI low (Intercept) | 28.58963 | 28.58963 | 3.6e-15 |  |
|  | CI low wt | -4.732324 | -4.732324 | 0 |  |
|  | CI low hp | -0.05715454 | -0.05715454 | 0 |  |
|  | CI low am \[manual\] | -0.7357587 | -0.7357587 | 0 |  |
|  | CI high (Intercept) | 39.41612 | 39.41612 | 0 |  |
|  | CI high wt | -1.024827 | -1.024827 | 0 |  |
|  | CI high hp | -0.01780291 | -0.01780291 | 3.5e-18 |  |
|  | CI high am \[manual\] | 4.903179 | 4.903179 | 0 |  |
| Model fit | F | 48.96003 | 48.96003 | 7.1e-15 | stats::lm(), AIC(), BIC() |
|  | R squared | 0.8398903 | 0.8398903 | 0 |  |
|  | adjusted R squared | 0.8227357 | 0.8227357 | 0 |  |
|  | AIC | 156.1348 | 156.1348 | 2.8e-14 |  |
|  | BIC | 163.4635 | 163.4635 | 2.8e-14 |  |
| Breusch-Pagan | statistic | 5.534048 | 5.534048 | 3.2e-14 | lmtest::bptest() |
|  | p | 0.1366163 | 0.1366163 | 1.9e-15 |  |
| Cook’s distance | largest D | 0.3339169 | 0.3339169 | 9.4e-16 | stats::cooks.distance() |
| Collinearity | largest VIF | 7.324517 | 7.324517 | 1.8e-15 | car::vif() |
| HC3 standard errors | SE (Intercept) | 2.229805 | 2.229805 | 1.3e-15 | sandwich::vcovHC() |
|  | SE wt | 0.7685191 | 0.7685191 | 1.2e-15 |  |
|  | SE hp | 0.009385138 | 0.009385138 | 0 |  |
| Michaelis-Menten | estimate Vm | 212.6837 | 212.6837 | 0 | stats::nls(), AIC() |
|  | estimate K | 0.06412123 | 0.06412123 | 0 |  |
|  | SE Vm | 6.947153 | 6.947153 | 0 |  |
|  | SE K | 0.008280944 | 0.008280944 | 0 |  |
|  | t Vm | 30.61451 | 30.61451 | 0 |  |
|  | t K | 7.743227 | 7.743227 | 0 |  |
|  | p Vm | 3.24116e-11 | 3.24116e-11 | 0 |  |
|  | p K | 1.565136e-05 | 1.565136e-05 | 0 |  |
|  | AIC | 95.27097 | 95.27097 | 0 |  |
| Logistic | estimate Asym | 937.0303 | 937.0303 | 0 | stats::nls() |
|  | estimate xmid | 35.22297 | 35.22297 | 0 |  |
|  | estimate scal | 11.40521 | 11.40521 | 0 |  |
| Nested F | F | 18.27261 | 18.27261 | 0 | stats::anova() |
|  | p | 0.000188924 | 0.000188924 | 0 |  |
| Random slopes, Satterthwaite | b (Intercept) | 251.4051 | 251.4051 | 0 | lmerTest::lmer(), contest() |
|  | b Days | 10.46729 | 10.46729 | 0 |  |
|  | SE (Intercept) | 6.824597 | 6.824597 | 0 |  |
|  | SE Days | 1.54579 | 1.54579 | 0 |  |
|  | df (Intercept) | 16.99973 | 16.99973 | 0 |  |
|  | df Days | 16.99998 | 16.99998 | 0 |  |
|  | t (Intercept) | 36.83809 | 36.83809 | 0 |  |
|  | t Days | 6.771481 | 6.771481 | 0 |  |
|  | p (Intercept) | 1.171558e-17 | 1.171558e-17 | 0 |  |
|  | p Days | 3.263824e-06 | 3.263824e-06 | 0 |  |
|  | CI low (Intercept) | 237.0064 | 237.0064 | 0 |  |
|  | CI low Days | 7.205955 | 7.205955 | 0 |  |
|  | CI high (Intercept) | 265.8038 | 265.8038 | 0 |  |
|  | CI high Days | 13.72862 | 13.72862 | 0 |  |
| Random slopes, model | F | 45.85296 | 45.85296 | 0 | lmerTest::anova(), lme4::VarCorr() |
|  | denominator df | 16.99998 | 16.99998 | 0 |  |
|  | AIC | 1755.628 | 1755.628 | 0 |  |
|  | BIC | 1774.786 | 1774.786 | 0 |  |
|  | SD intercept | 24.74066 | 24.74066 | 0 |  |
|  | SD slope | 5.922138 | 5.922138 | 0 |  |
|  | correlation | 0.06555124 | 0.06555124 | 0 |  |
|  | SD residual | 25.5918 | 25.5918 | 0 |  |
| Variance explained | marginal R squared | 0.2786511 | 0.2786511 | 5.6e-17 | performance::r2_nakagawa() |
|  | conditional R squared | 0.7992199 | 0.7992199 | 0 |  |
| Random intercepts, terms | F time | 5.992616 | 5.992616 | 0 | lmerTest::anova(type = 3) |
|  | F gender | 18.77588 | 18.77588 | 0 |  |
|  | F time:gender | 41.92727 | 41.92727 | 0 |  |
|  | denominator df time | 116 | 116 | 0 |  |
|  | denominator df gender | 58 | 58 | 0 |  |
|  | denominator df time:gender | 116 | 116 | 0 |  |
|  | p time | 0.003336502 | 0.003336502 | 0 |  |
|  | p gender | 5.915176e-05 | 5.915176e-05 | 0 |  |
|  | p time:gender | 1.982218e-14 | 1.982218e-14 | 0 |  |
| Random intercepts, variance explained | marginal R squared | 0.2736252 | 0.2736252 | 0 | definitions of Nakagawa et al. (2017) |
|  | conditional R squared | 0.8616536 | 0.8616536 | 0 |  |
|  | ICC | 0.8095386 | 0.8095386 | 0 |  |
| Kenward-Roger | SE (Intercept) | 4.913738 | 4.913738 | 0 | pbkrtest::vcovAdj(), KRmodcomp() |
|  | SE time \[mid\] | 2.818357 | 2.818357 | 0 |  |
|  | SE time \[post\] | 2.818357 | 2.818357 | 0 |  |
|  | SE gender \[female\] | 6.556998 | 6.556998 | 0 |  |
|  | F gender | 18.77588 | 18.77588 | 0 |  |
|  | denominator df gender | 58 | 58 | 0 |  |
| Likelihood-ratio test of mixed models | AIC (ML) intercepts | 1802.079 | 1802.079 | 0 | lme4::anova() |
|  | AIC (ML) slopes | 1763.939 | 1763.939 | 0 |  |
|  | chi-squared | 42.1393 | 42.1393 | 0 |  |
|  | p | 7.072413e-10 | 7.072413e-10 | 0 |  |

The test suite repeats the HC3 and Cook’s distance comparisons on a
million rows, to show that the fast computation stays exact at that
size.

## What else is checked

The comparisons above are a subset of the package’s test suite, which
runs on Linux, macOS and Windows and on several versions of R each time
the code changes. The suite also checks what this page cannot show in a
table:

- Bootstrap intervals of robust effect sizes, with the same random seed
  as [`WRS2::akp.effect()`](https://rdrr.io/pkg/WRS2/man/yuen.html).
- One-sided alternatives, and paired data given in any row order.
- Mixed models: the published R squared values for the sleep-deprivation
  data (marginal .279, conditional .799, ICC .722), the F tests of a
  balanced mixed design against the repeated-measures ANOVA of afex,
  nested and crossed groups, missing visits, singular fits and a model
  with 200,000 rows.
- The text of
  [`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
  [`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
  and [`lablr()`](https://matcasti.github.io/writR/reference/lablr.md),
  and the tables of
  [`report_table()`](https://matcasti.github.io/writR/reference/report_table.md),
  so that each number is printed where it belongs.

To run the whole suite on your own machine:

``` r

# install.packages(c("testthat", "PMCMRplus", "lmtest", "sandwich", "car"))
testthat::test_package("writR")
```

## Code

This is the code that produced the tables above.

``` r

rows <- list()
# One comparison: what writR reports next to what the reference reports.
check <- function(fun, case, quantity, writr, reference, against) {
  writr <- unname(as.numeric(writr))
  reference <- unname(as.numeric(reference))
  stopifnot(length(writr) == length(reference))
  rows[[length(rows) + 1L]] <<- data.frame(
    fun = fun, case = case, quantity = quantity, writr = writr,
    reference = reference, against = against)
}
pick3 <- function(m) c(m[1, 1], m[2, 1], m[2, 2]) # lower triangle of a 3 x 3 p matrix
oj <- ToothGrowth$len[ToothGrowth$supp == "OJ"]
vc <- ToothGrowth$len[ToothGrowth$supp == "VC"]
wide <- function(d) {
  w <- reshape(d[c("subject", "time", "score")], idvar = "subject", timevar = "time",
               direction = "wide")
  as.matrix(w[, -1])
}

## One sample
r <- one_sample(ToothGrowth, len, type = "p", test.value = 20)
ref <- t.test(ToothGrowth$len, mu = 20)
g <- effectsize::hedges_g(ToothGrowth$len, mu = 20, verbose = FALSE)
check("one_sample()", "Student t", c("t", "df", "p", "Hedges' g", "CI low", "CI high"),
      c(r$statistic, r$df, r$p.value, r$estimate, r$conf.low, r$conf.high),
      c(ref$statistic, ref$parameter, ref$p.value, g$Hedges_g, g$CI_low, g$CI_high),
      "stats::t.test(), effectsize::hedges_g()")
r <- one_sample(ToothGrowth, len, type = "np", test.value = 20)
ref <- suppressWarnings(wilcox.test(ToothGrowth$len, mu = 20))
check("one_sample()", "Wilcoxon signed-rank", c("V", "p"),
      c(r$statistic, r$p.value), c(ref$statistic, ref$p.value), "stats::wilcox.test()")

## Two samples
r <- two_sample(ToothGrowth, supp, len, type = "p")
ref <- t.test(oj, vc)
check("two_sample()", "Welch t", c("t", "df", "p"),
      c(r$statistic, r$df, r$p.value), c(ref$statistic, ref$parameter, ref$p.value),
      "stats::t.test()")
r <- two_sample(ToothGrowth, supp, len, type = "p", var.equal = TRUE)
ref <- t.test(oj, vc, var.equal = TRUE)
g <- effectsize::hedges_g(oj, vc, verbose = FALSE)
check("two_sample()", "Student t", c("t", "df", "p", "Hedges' g", "CI low", "CI high"),
      c(r$statistic, r$df, r$p.value, r$estimate, r$conf.low, r$conf.high),
      c(ref$statistic, ref$parameter, ref$p.value, g$Hedges_g, g$CI_low, g$CI_high),
      "stats::t.test(), effectsize::hedges_g()")
st <- stroop[stroop$time != "post", ]
m <- wide(st)
r <- two_sample(st, time, score, rowid = subject, paired = TRUE, type = "p")
ref <- t.test(m[, 1], m[, 2], paired = TRUE)
check("two_sample()", "Paired t", c("t", "df", "p"),
      c(r$statistic, r$df, r$p.value), c(ref$statistic, ref$parameter, ref$p.value),
      "stats::t.test()")
r <- two_sample(ToothGrowth, supp, len, type = "np")
ref <- suppressWarnings(wilcox.test(oj, vc))
rb <- effectsize::rank_biserial(oj, vc, verbose = FALSE)
check("two_sample()", "Mann-Whitney", c("W", "p", "rank-biserial r"),
      c(r$statistic, r$p.value, r$estimate),
      c(ref$statistic, ref$p.value, rb$r_rank_biserial),
      "stats::wilcox.test(), effectsize::rank_biserial()")
r <- two_sample(ToothGrowth, supp, len, type = "r", nboot = 50)
ref <- WRS2::yuen(len ~ supp, data = ToothGrowth)
check("two_sample()", "Yuen trimmed means", c("|t|", "df", "p"),
      c(abs(r$statistic), r$df, r$p.value), c(ref$test, ref$df, ref$p.value), "WRS2::yuen()")
r <- two_sample(st, time, score, rowid = subject, paired = TRUE, type = "r", nboot = 50)
ref <- WRS2::yuend(m[, 1], m[, 2])
check("two_sample()", "Paired Yuen", c("t", "p"),
      c(r$statistic, r$p.value), c(ref$test, ref$p.value), "WRS2::yuend()")

## k samples
r <- k_sample(iris, Species, Sepal.Length, type = "p")
ref <- oneway.test(Sepal.Length ~ Species, iris)
check("k_sample()", "Welch ANOVA", c("F", "df", "df error", "p"),
      c(r$statistic, r$df, r$df.error, r$p.value),
      c(ref$statistic, ref$parameter, ref$p.value), "stats::oneway.test()")
r <- k_sample(iris, Species, Sepal.Length, type = "p", var.equal = TRUE)
ref <- oneway.test(Sepal.Length ~ Species, iris, var.equal = TRUE)
om <- effectsize::F_to_omega2(ref$statistic, ref$parameter[1], ref$parameter[2],
                              alternative = "two.sided")
check("k_sample()", "Fisher ANOVA", c("F", "p", "omega squared"),
      c(r$statistic, r$p.value, r$estimate),
      c(ref$statistic, ref$p.value, om$Omega2_partial),
      "stats::oneway.test(), effectsize::F_to_omega2()")
r <- k_sample(iris, Species, Sepal.Length, type = "np")
ref <- kruskal.test(Sepal.Length ~ Species, iris)
eps <- effectsize::rank_epsilon_squared(Sepal.Length ~ Species, data = iris,
                                        alternative = "two.sided", verbose = FALSE)
check("k_sample()", "Kruskal-Wallis", c("H", "df", "p", "epsilon squared"),
      c(r$statistic, r$df, r$p.value, r$estimate),
      c(ref$statistic, ref$parameter, ref$p.value, eps$rank_epsilon_squared),
      "stats::kruskal.test(), effectsize::rank_epsilon_squared()")
r <- k_sample(stroop, time, score, rowid = subject, paired = TRUE, type = "np")
ref <- friedman.test(score ~ time | subject, stroop)
check("k_sample()", "Friedman", c("chi-squared", "df", "p"),
      c(r$statistic, r$df, r$p.value), c(ref$statistic, ref$parameter, ref$p.value),
      "stats::friedman.test()")
r <- k_sample(iris, Species, Sepal.Length, type = "r", nboot = 20)
ref <- WRS2::t1way(Sepal.Length ~ Species, iris)
check("k_sample()", "Trimmed-means ANOVA", c("F", "p"),
      c(r$statistic, r$p.value), c(ref$test, ref$p.value), "WRS2::t1way()")
r <- k_sample(stroop, time, score, rowid = subject, paired = TRUE, type = "r")
ref <- WRS2::rmanova(stroop$score, stroop$time, stroop$subject)
check("k_sample()", "Repeated trimmed means", c("F", "p"),
      c(r$statistic, r$p.value), c(ref$test, ref$p.value), "WRS2::rmanova()")

## Repeated measures
r <- rm_anova(stroop, time, score, rowid = subject, sphericity = "none")
tab <- summary(aov(score ~ time + Error(subject / time), data = stroop))[["Error: subject:time"]][[1]]
check("rm_anova()", "Uncorrected", c("F", "df", "df error", "p"),
      c(r$statistic, r$df, r$df.error, r$p.value),
      c(tab[["F value"]][1], tab$Df, tab[["Pr(>F)"]][1]), "stats::aov() with Error()")
an <- summary(afex::aov_ez("subject", "score", stroop, within = "time"))
gg <- rm_anova(stroop, time, score, rowid = subject, sphericity = "GG")
hf <- rm_anova(stroop, time, score, rowid = subject, sphericity = "HF")
check("rm_anova()", "Sphericity corrections",
      c("GG epsilon", "p (GG)", "p (HF)", "Mauchly p"),
      c(attr(gg, "info")$epsilon[["GG"]], gg$p.value, hf$p.value, attr(gg, "info")$mauchly["p.value"]),
      c(an$pval.adjustments[1, "GG eps"], an$pval.adjustments[1, "Pr(>F[GG])"],
        an$pval.adjustments[1, "Pr(>F[HF])"], an$sphericity.tests[1, "p-value"]),
      "afex::aov_ez()")

## Factorial ANOVA
tg <- transform(ToothGrowth, id = seq_len(nrow(ToothGrowth)), dose = factor(dose))
r <- aov_r(tg, len, between = c(supp, dose), rowid = id)
fm <- afex::aov_ez("id", "len", tg, between = c("supp", "dose"), type = 3)
om <- effectsize::omega_squared(fm, partial = TRUE, alternative = "two.sided", verbose = FALSE)
check("aov_r()", "Two-way between, type III",
      paste(rep(c("F", "p", "partial omega squared"), each = 3), r$x),
      c(r$statistic, r$p.value, r$estimate),
      c(fm$anova_table$F, fm$anova_table[["Pr(>F)"]], om$Omega2_partial),
      "afex::aov_ez(), effectsize::omega_squared()")
mx <- aov_r(stroop, score, between = gender, within = time, rowid = subject)
fm <- afex::aov_ez("subject", "score", stroop, between = "gender", within = "time",
                   anova_table = list(correction = attr(mx, "info")$correction))
check("aov_r()", "Mixed design", paste(rep(c("F", "df error", "p"), each = nrow(mx)), mx$x),
      c(mx$statistic, mx$df.error, mx$p.value),
      c(fm$anova_table$F, fm$anova_table$`den Df`, fm$anova_table[["Pr(>F)"]]),
      "afex::aov_ez()")
p <- aov_pairs(r, "dose")
em <- afex::aov_ez("id", "len", tg, between = c("supp", "dose"), type = 3)
em <- as.data.frame(pairs(emmeans::emmeans(em, ~ dose), adjust = "holm"))
check("aov_pairs()", "Dose contrasts (Holm)",
      paste(rep(c("difference", "t", "p adjusted"), each = 3), p$x),
      c(p$estimate, p$statistic, p$p.adjusted), c(em$estimate, em$t.ratio, em$p.value),
      "emmeans::emmeans(), pairs()")

## Post hoc
r <- pairwise_test(iris, Species, Sepal.Length, type = "p")
ref <- PMCMRplus::gamesHowellTest(Sepal.Length ~ Species, iris)
check("pairwise_test()", "Games-Howell", paste("p", r$x), r$p.adjusted, pick3(ref$p.value),
      "PMCMRplus::gamesHowellTest()")
r <- pairwise_test(iris, Species, Sepal.Length, type = "p", var.equal = TRUE)
ref <- pairwise.t.test(iris$Sepal.Length, iris$Species, p.adjust.method = "holm")
check("pairwise_test()", "Pooled t (Holm)", paste("p", r$x), r$p.adjusted, pick3(ref$p.value),
      "stats::pairwise.t.test()")
r <- pairwise_test(iris, Species, Sepal.Length, type = "np", p.adjust.method = "none")
ref <- suppressWarnings(PMCMRplus::kwAllPairsDunnTest(Sepal.Length ~ Species, iris,
                                                      p.adjust.method = "none"))
check("pairwise_test()", "Dunn", paste("p", r$x), r$p.value, pick3(ref$p.value),
      "PMCMRplus::kwAllPairsDunnTest()")
r <- pairwise_test(stroop, time, score, rowid = subject, paired = TRUE, type = "np",
                   p.adjust.method = "none")
ref <- PMCMRplus::durbinAllPairsTest(wide(stroop), p.adjust.method = "none")
check("pairwise_test()", "Durbin-Conover", paste("p", r$x), r$p.value, pick3(ref$p.value),
      "PMCMRplus::durbinAllPairsTest()")
r <- pairwise_test(iris, Species, Sepal.Length, type = "r", p.adjust.method = "none")
ref <- WRS2::lincon(Sepal.Length ~ Species, iris)
check("pairwise_test()", "Trimmed-means contrasts", paste("p", r$x), r$p.value,
      ref$comp[, "p.value"], "WRS2::lincon()")

## Equivalence
r <- equivalence_test(ToothGrowth, supp, len, bounds = 3)
lo <- t.test(oj, vc, mu = -3, alternative = "greater")$p.value
up <- t.test(oj, vc, mu = 3, alternative = "less")$p.value
ci <- t.test(oj, vc, conf.level = 0.9)$conf.int
check("equivalence_test()", "Welch TOST", c("p", "90% CI low", "90% CI high"),
      c(r$p.value, r$conf.low, r$conf.high), c(max(lo, up), ci),
      "two one-sided stats::t.test()")

## Correlation
r <- corr_test(mtcars, wt, mpg, type = "p")
ref <- cor.test(mtcars$wt, mtcars$mpg)
check("corr_test()", "Pearson", c("t", "df", "p", "r", "CI low", "CI high"),
      c(r$statistic, r$df, r$p.value, r$estimate, r$conf.low, r$conf.high),
      c(ref$statistic, ref$parameter, ref$p.value, ref$estimate, ref$conf.int),
      "stats::cor.test()")
r <- corr_test(mtcars, wt, mpg, type = "np")
ref <- suppressWarnings(cor.test(mtcars$wt, mtcars$mpg, method = "spearman"))
check("corr_test()", "Spearman", c("S", "p", "rho"),
      c(r$statistic, r$p.value, r$estimate), c(ref$statistic, ref$p.value, ref$estimate),
      "stats::cor.test()")
r <- corr_test(mtcars, wt, mpg, type = "np", rank.method = "kendall")
ref <- suppressWarnings(cor.test(mtcars$wt, mtcars$mpg, method = "kendall"))
check("corr_test()", "Kendall", c("z", "p", "tau"),
      c(r$statistic, r$p.value, r$estimate), c(ref$statistic, ref$p.value, ref$estimate),
      "stats::cor.test()")
r <- corr_test(mtcars, hp, qsec, type = "r", nboot = 50)
ref <- WRS2::pbcor(mtcars$hp, mtcars$qsec)
check("corr_test()", "Percentage bend", c("t", "p", "r"),
      c(r$statistic, r$p.value, r$estimate), c(ref$test, ref$p.value, ref$cor),
      "WRS2::pbcor()")

## Categorical
r <- contingency(mtcars, cyl, ratio = c(0.25, 0.25, 0.5))
ref <- chisq.test(table(mtcars$cyl), p = c(0.25, 0.25, 0.5))
check("contingency()", "Goodness of fit", c("chi-squared", "df", "p"),
      c(r$statistic, r$df, r$p.value), c(ref$statistic, ref$parameter, ref$p.value),
      "stats::chisq.test()")
big <- as.data.frame(UCBAdmissions)
big <- big[rep(seq_len(nrow(big)), big$Freq), c("Admit", "Gender")]
r <- contingency(big, Admit, Gender, type = "p")
tb <- table(big$Admit, big$Gender)
ref <- chisq.test(tb)
cv <- effectsize::cramers_v(tb, alternative = "two.sided")
check("contingency()", "Independence", c("chi-squared", "p", "Cramer's V"),
      c(r$statistic, r$p.value, r$estimate),
      c(ref$statistic, ref$p.value, cv$Cramers_v_adjusted),
      "stats::chisq.test(), effectsize::cramers_v()")
small <- data.frame(a = rep(c("x", "y"), c(7, 5)), b = c(rep("u", 6), "v", "u", rep("v", 4)))
r <- contingency(small, a, b)
check("contingency()", "Fisher exact", "p", r$p.value,
      fisher.test(table(small$a, small$b))$p.value, "stats::fisher.test()")
r <- contingency(approval, first, second, paired = TRUE)
ref <- mcnemar.test(table(approval$first, approval$second))
check("contingency()", "McNemar", c("chi-squared", "p"),
      c(r$statistic, r$p.value), c(ref$statistic, ref$p.value), "stats::mcnemar.test()")

## Assumption checks
y <- PlantGrowth$weight; g <- PlantGrowth$group
a <- check_assumptions(PlantGrowth, group, weight)
ref <- anova(lm(abs(y - ave(y, g, FUN = median)) ~ g))
check("check_assumptions()", "Brown-Forsythe (Levene)", c("F", "p"),
      unlist(a[a$check == "variance", c("statistic", "p.value")]),
      c(ref[["F value"]][1], ref[["Pr(>F)"]][1]),
      "stats::anova() on absolute deviations")
sw <- vapply(split(y, g), function(v) shapiro.test(v)$p.value, 0)
check("check_assumptions()", "Shapiro-Wilk per group", paste("p", names(sw)),
      a$p.value[a$check == "normality"], sw, "stats::shapiro.test()")
sp <- check_assumptions(stroop, time, score, rowid = subject, paired = TRUE)
sp <- sp[sp$check == "sphericity", ]
ref <- mauchly.test(lm(wide(stroop) ~ 1), X = ~1)
check("check_assumptions()", "Mauchly sphericity", c("W", "p"),
      c(sp$statistic, sp$p.value), c(ref$statistic, ref$p.value), "stats::mauchly.test()")

## Regression
mt <- transform(mtcars, am = factor(am, labels = c("automatic", "manual")))
fit <- linear_reg(mt, formula = mpg ~ wt + hp + am)
lmf <- lm(mpg ~ wt + hp + am, mt)
s <- summary(lmf)
check("linear_reg()", "Coefficients",
      paste(rep(c("b", "SE", "t", "p", "CI low", "CI high"), each = 4), fit$x),
      c(fit$estimate, fit$std.error, fit$statistic, fit$p.value, fit$conf.low, fit$conf.high),
      c(coef(lmf), s$coefficients[, 2:4], confint(lmf)), "stats::lm(), summary(), confint()")
info <- attr(fit, "info")$fit
check("linear_reg()", "Model fit", c("F", "R squared", "adjusted R squared", "AIC", "BIC"),
      c(info$statistic, info$r2, info$adj.r2, info$aic, info$bic),
      c(s$fstatistic[1], s$r.squared, s$adj.r.squared, AIC(lmf), BIC(lmf)),
      "stats::lm(), AIC(), BIC()")
as <- attr(fit, "assumptions")
bp <- lmtest::bptest(lmf)
check("linear_reg()", "Breusch-Pagan", c("statistic", "p"),
      unlist(as[as$check == "variance", c("statistic", "p.value")]), c(bp$statistic, bp$p.value),
      "lmtest::bptest()")
check("linear_reg()", "Cook's distance", "largest D",
      as$statistic[as$check == "influence"], max(cooks.distance(lmf)), "stats::cooks.distance()")
vf <- linear_reg(mtcars, formula = mpg ~ wt + hp + disp)
check("linear_reg()", "Collinearity", "largest VIF",
      with(attr(vf, "assumptions"), statistic[check == "multicollinearity"]),
      max(car::vif(lm(mpg ~ wt + hp + disp, mtcars))), "car::vif()")
hc <- linear_reg(mtcars, formula = mpg ~ wt + hp, type = "r")
lm2 <- lm(mpg ~ wt + hp, mtcars)
check("linear_reg()", "HC3 standard errors", paste("SE", hc$x), hc$std.error,
      sqrt(diag(sandwich::vcovHC(lm2, type = "HC3"))), "sandwich::vcovHC()")
tr <- Puromycin[Puromycin$state == "treated", ]
nl <- nonlinear_reg(tr, conc, rate, model = "michaelis-menten")
nm <- nls(rate ~ SSmicmen(conc, Vm, K), tr)
ns <- summary(nm)$coefficients
check("nonlinear_reg()", "Michaelis-Menten",
      c(paste(rep(c("estimate", "SE", "t", "p"), each = 2), nl$x), "AIC"),
      c(nl$estimate, nl$std.error, nl$statistic, nl$p.value, attr(nl, "info")$fit$aic),
      c(ns, AIC(nm)), "stats::nls(), AIC()")
lg <- nonlinear_reg(ChickWeight[ChickWeight$Chick == 1, ], Time, weight, model = "logistic")
nm2 <- nls(weight ~ SSlogis(Time, Asym, xmid, scal), ChickWeight[ChickWeight$Chick == 1, ])
check("nonlinear_reg()", "Logistic", paste("estimate", lg$x), lg$estimate, coef(nm2),
      "stats::nls()")
m1 <- linear_reg(mtcars, hp, mpg); m2 <- linear_reg(mtcars, hp, mpg, degree = 2)
cm <- compare_models(line = m1, quadratic = m2)
av <- anova(lm(mpg ~ hp, mtcars), lm(mpg ~ hp + I(hp^2), mtcars))
check("compare_models()", "Nested F", c("F", "p"),
      c(cm$statistic[2], cm$p.value[2]), c(av$F[2], av[["Pr(>F)"]][2]), "stats::anova()")

## Mixed models
sl <- mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject, random = "slope")
lt <- lmerTest::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
cs <- coef(summary(lt))
ci <- lmerTest::contest(lt, diag(2), joint = FALSE, confint = TRUE)
check("mixed_reg()", "Random slopes, Satterthwaite",
      paste(rep(c("b", "SE", "df", "t", "p", "CI low", "CI high"), each = 2), sl$x),
      c(sl$estimate, sl$std.error, sl$df, sl$statistic, sl$p.value, sl$conf.low, sl$conf.high),
      c(cs, ci$lower, ci$upper), "lmerTest::lmer(), contest()")
fi <- attr(sl, "info")
vc <- as.data.frame(lme4::VarCorr(lt))
check("mixed_reg()", "Random slopes, model",
      c("F", "denominator df", "AIC", "BIC", "SD intercept", "SD slope", "correlation",
        "SD residual"),
      c(fi$fit$statistic, fi$fit$df.error, fi$fit$aic, fi$fit$bic, fi$random$sd[1:2],
        fi$correlations$r, fi$random$sd[3]),
      c(anova(lt)[["F value"]], anova(lt)$DenDF, AIC(lt), BIC(lt), vc$sdcor[c(1, 2, 3, 4)]),
      "lmerTest::anova(), lme4::VarCorr()")
if (requireNamespace("performance", quietly = TRUE) &&
    requireNamespace("reformulas", quietly = TRUE)) {
  r2 <- performance::r2_nakagawa(lt)
  check("mixed_reg()", "Variance explained", c("marginal R squared", "conditional R squared"),
        c(fi$fit$r2, fi$fit$r2c), c(r2$R2_marginal, r2$R2_conditional),
        "performance::r2_nakagawa()")
}
ri <- mixed_reg(stroop, formula = score ~ time * gender + (1 | subject))
lr <- lmerTest::lmer(score ~ time * gender + (1 | subject), stroop)
ar <- anova(lr, type = 3)
check("mixed_reg()", "Random intercepts, terms",
      paste(rep(c("F", "denominator df", "p"), each = 3), attr(ri, "info")$anova$term),
      unlist(attr(ri, "info")$anova[, c("statistic", "df.error", "p.value")]),
      c(ar[["F value"]], ar$DenDF, ar[["Pr(>F)"]]), "lmerTest::anova(type = 3)")
vu <- as.numeric(lme4::VarCorr(lr)$subject)
vf <- var(drop(model.matrix(lr) %*% lme4::fixef(lr)))
s2 <- sigma(lr)^2
check("mixed_reg()", "Random intercepts, variance explained",
      c("marginal R squared", "conditional R squared", "ICC"),
      unlist(attr(ri, "info")$fit[c("r2", "r2c", "icc")]),
      c(vf / (vf + vu + s2), (vf + vu) / (vf + vu + s2), vu / (vu + s2)),
      "definitions of Nakagawa et al. (2017)")
kr <- mixed_reg(stroop, c(time, gender), score, group = subject, df.method = "kenward-roger")
lk <- lme4::lmer(score ~ time + gender + (1 | subject), stroop)
km <- pbkrtest::KRmodcomp(lk, lme4::lmer(score ~ time + (1 | subject), stroop))
ak <- attr(kr, "info")$anova
check("mixed_reg()", "Kenward-Roger",
      c(paste("SE", kr$x), "F gender", "denominator df gender"),
      c(kr$std.error, ak$statistic[2], ak$df.error[2]),
      c(sqrt(diag(as.matrix(pbkrtest::vcovAdj(lk)))), km$test["Ftest", c("stat", "ddf")]),
      "pbkrtest::vcovAdj(), KRmodcomp()")
ia <- mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject)
cl <- compare_models(intercepts = ia, slopes = sl)
al <- suppressMessages(anova(lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy), lt))
check("compare_models()", "Likelihood-ratio test of mixed models",
      c("AIC (ML) intercepts", "AIC (ML) slopes", "chi-squared", "p"),
      c(cl$aic, cl$statistic[2], cl$p.value[2]),
      c(al$AIC, al$Chisq[2], al[["Pr(>Chisq)"]][2]), "lme4::anova()")

res <- do.call(rbind, rows)
res$diff <- abs(res$writr - res$reference)
# Agreement: equal to within 1e-8, relative to the size of the value (or
# absolute below 1), the default tolerance of all.equal() and testthat.
res$agree <- res$diff <= 1.5e-8 * pmax(1, abs(res$reference))
```

## References

Bonett, D. G., & Wright, T. A. (2000). Sample size requirements for
estimating Pearson, Kendall and Spearman correlations. *Psychometrika,
65*(1), 23-28. <https://doi.org/10.1007/BF02294183>
