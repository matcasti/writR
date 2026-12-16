---
title: 'writR: Inferential statistics that check their assumptions and report themselves in APA style'
tags:
  - R
  - statistics
  - reproducibility
  - APA style
  - statistical reporting
  - teaching
authors:
  - name: Matías Castillo-Aguilar
    orcid: 0000-0001-7291-247X
    corresponding: true
    affiliation: 1
affiliations:
  - name: Universidad de Magallanes, Punta Arenas, Chile
    index: 1
date: 16 December 2026
bibliography: paper.bib
---

# Summary

Most quantitative studies in health, education and the social sciences end with the same tasks: compare groups, relate variables, fit a model, and then write the results the way journals expect them. In the style of the American Psychological Association [@apa2020], that means the statistic, its degrees of freedom, the *p* value, an effect size and its confidence interval, plus a methods paragraph that says which test was run and why. Researchers usually do these tasks by hand, copying numbers from the output of a statistics program into a word processor.

`writR` is an R [@rcore2024] package that does both parts. It checks the assumptions of the usual tests, runs the test that fits the data (or the one the user chooses), and writes the result as the sentence of a results section, a methods paragraph with references, a figure and a table. Several analyses can be gathered in one Word, HTML or Markdown report. Every result keeps the checks that led to it, so the choice of test can be audited later.

``` r
library(writR)
res <- two_sample(clinic, arm, sbp_post)  # checks, chooses and runs the test
results_text(res)
#> sbp_post was significantly higher in control (M = 148.6, SD = 17.0) than in
#> exercise (M = 141.0, SD = 13.6), t(118) = 2.70, p = .008, g = 0.49,
#> 95% CI [0.13, 0.85].
methods_text(res)   # the checks, the test, the effect size and references
plot(res)           # Figure 1
```

![The figure `writR` draws for a two-sample comparison of a simulated trial that ships with the package, with the result in APA style as its subtitle.](figures/two-sample.png){width="80%"}

# Statement of need

Moving numbers by hand from software output to a manuscript causes errors. Around half of the psychology articles checked by @nuijten2016 contained at least one *p* value that did not match its test statistic and degrees of freedom, and about one in eight contained an error large enough to change the conclusion; @bakker2011 found similar rates earlier. Other problems are harder to detect: the assumption checks that decided between a parametric and a rank-based test are rarely reported, and effect sizes and confidence intervals are often missing, although the APA manual asks for them [@apa2020].

`writR` addresses these problems at their source. The numbers in the text, the table and the figure come from the same object, so they cannot disagree. The checks behind an automatic choice (Shapiro-Wilk, Levene, Mauchly, expected counts) are stored with the result and described in the methods paragraph. Every test reports an effect size with a two-sided confidence interval. The methods paragraph names each procedure with its reference, the correction for multiplicity, the rows dropped for missing values, and the versions of R and the package.

The package is meant for researchers, clinicians and students who know which question they want to ask but are not fluent in R, and for teachers of statistics. It covers one-sample, two-sample and *k*-sample designs, independent or repeated, with parametric, rank-based and robust tests on trimmed means [@yuen1974; @mair2020]; post-hoc comparisons; factorial ANOVA with comparisons of estimated marginal means [@searle1980]; equivalence tests [@schuirmann1987]; correlations and contingency tables; linear regression with heteroscedasticity-consistent standard errors when needed [@long2000]; nonlinear regression; and linear mixed models [@bates2015] with Kenward-Roger or Satterthwaite tests [@kenward1997; @kuznetsova2017; @halekoh2014] and marginal and conditional $R^2$ [@nakagawa2017]. `read_data()` reads spreadsheets and SPSS, Stata and SAS files, with decimal commas and missing-value codes, and simulated data with a known truth support teaching.

# State of the field

Several R packages format statistical results. `statsExpressions` [@patil2021expressions] returns tidy data frames and expressions with statistical details, which `ggstatsplot` [@patil2021ggstatsplot] places on plots. `report` [@makowski2023report] writes natural-language descriptions of models and tests fitted with other packages. `papaja` [@aust2024papaja] provides APA manuscript templates for R Markdown and formats existing results for inline use. `apaTables` [@stanley2018], `rempsyc` [@theriault2023] and `gtsummary` [@sjoberg2021] produce tables for publication, and `jmv` [@selker2022jmv] exposes the analyses of the jamovi program in R.

These packages start after the analysis: they format a result that the user has already chosen and computed. `writR` covers the step before, the choice of test from the assumption checks, and keeps that decision in the result so that it reaches the methods paragraph. Contributing this to an existing package would have meant changing its central object: `report` and `papaja` take objects from many other packages, which do not carry the checks or the data they were fitted on, and `statsExpressions` returns expressions for plots rather than results to be reported in several forms. `writR` does not repeat their computational work: it calls the packages that define each method, such as `effectsize` [@benshachar2020], `afex` [@singmann2024afex], `emmeans` [@lenth2024emmeans], `WRS2` [@mair2020], `lme4`, `lmerTest` and `pbkrtest`, and adds the layer that chooses, records and writes.

# Software design

**One kind of result.** Version 2.0.0 rewrote the package around a single result class. Every test returns a list with the same fields (statistic, degrees of freedom, *p* value, effect size and its interval, sample size) and three attributes: the data the test used, the assumption checks, and how the test was chosen. Linear, mixed and nonlinear regressions return a `data.table` of coefficients that carries, in the same way, the fitted model, its checks and how it was fitted. Methods for printing, plotting, tables, the inline text (`lablr()`), the results sentence (`results_text()`), the methods paragraph (`methods_text()`) and the report (`write_report()`) are written once against this structure. The cost is a breaking change from version 1, which kept a different output per test; the gain is that every new test is reportable in all forms at once.

**Reference implementations, then validation.** Where an established package defines a method, `writR` calls it; it uses its own code only where that is faster or where no package reports what a paper needs, for instance the exact Greenhouse-Geisser and Huynh-Feldt corrections of repeated-measures ANOVA. To make this trustworthy, a validation article recomputes 180 results of the package with base R, `afex`, `emmeans`, `effectsize`, `WRS2`, `PMCMRplus`, `sandwich`, `lmtest`, `car`, `lme4`, `lmerTest` and `pbkrtest` at every build of the website and shows each difference. Heavy dependencies are the price of this choice; packages needed only for optional features or for validation are in Suggests.

**An interface for people new to R.** Columns are given unquoted, as in `two_sample(clinic, arm, sbp_post)`, and `data$col` is also accepted. Errors explain the usual slips: numbers stored as text, group and value columns swapped, a formula where two columns were expected. Variable labels from SPSS, Stata or SAS files, or set once with an option, replace column names in text and tables.

**Output for real manuscripts.** Figures are `ggplot2` objects [@wickham2016] with the APA result as subtitle. Tables can be exported to Word with `write_report()`, and `options(writR.ascii = TRUE)` writes Greek letters as names for pdfLaTeX. Data handling uses `data.table` [@barrett2024datatable] so that large data sets stay fast.

**Tested conventions.** The test suite (145 tests in 26 files) checks the statistics and also the conventions of the package: every exported function has examples, a documented value and a test, and misspelled arguments produce a warning instead of being ignored.

# Research impact statement

`writR` has been public on GitHub since 2021 and archived on Zenodo [@castillo2026writr]; its first version, 1.0.1, dates from that year. Version 2.0.0, a rewrite, was submitted to CRAN in December 2026, with checks on Linux, macOS and Windows and test coverage reported by Codecov. Its website has 19 articles, among them a guide to choosing a test, an introduction that goes from a spreadsheet to a Word document for readers new to R, a teaching module with simulated data, and the validation article.

# AI usage disclosure

Generative AI (Claude, Anthropic) was used to assist with the writing of this paper, in drafting the text and improving its wording. The author reviewed and edited the text, checked every statement, figure and reference against the software and its documentation, and takes full responsibility for the content.

# Acknowledgements

This work was supported by the Agencia Nacional de Investigación y Desarrollo (ANID, Chile) through FONDECYT Regular grant 1250474.

# References
