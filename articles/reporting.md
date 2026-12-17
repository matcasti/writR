# Reporting in R Markdown and Quarto

writR was written so that no number in a paper has to be typed by hand.
When the data change, the document is knitted again and every result
follows.

## Inline results

Run the test in a chunk, then write the sentence with inline R code:

``` r

res <- two_sample(clinic, arm, sbp_post)
lab <- lablr(res, markdown = TRUE)
```

``` markdown
After 12 weeks, systolic pressure was lower in the exercise arm
(`r lab$full`).
```

After 12 weeks, systolic pressure was lower in the exercise arm
($`t_{~Student}`$(118) = 2.70, *p* = .008, $`g_{~Hedges}`$ = 0.49, 95%
CI \[0.13, 0.85\]).

The parts can be used on their own: `lab$stats` is the statistic,
`lab$p` the *p* value, `lab$es` the effect size and `lab$ci` its
interval.

``` markdown
The difference was large enough to matter (`r lab$es`, `r lab$ci`).
```

The difference was large enough to matter ($`g_{~Hedges}`$ = 0.49, 95%
CI \[0.13, 0.85\]).

## Descriptive statistics and p values

[`cent_disp()`](https://matcasti.github.io/writR/reference/cent_disp.md)
writes a mean and SD, or a median and IQR, and
[`style_p()`](https://matcasti.github.io/writR/reference/style_p.md)
writes a *p* value the APA way:

``` r

ctrl <- clinic$sbp_post[clinic$arm == "control"]
cent_disp(ctrl)
#> [1] "*M* = 148.6, *SD* = 17.0"
cent_disp(ctrl, type = "np")
#> [1] "*Mdn* = 152.5, *IQR* = 23.2"
style_p(c(0.0004, 0.0312, 0.9996))
#> [1] "< .001" "= .031" "> .999"
```

``` markdown
The control arm ended at `r cent_disp(ctrl)` mmHg.
```

The control arm ended at *M* = 148.6, *SD* = 17.0 mmHg.

## The methods paragraph

[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
writes the statistical analysis paragraph and lists the references of
everything it mentions, including the checks behind an automatic choice
and the software used:

``` r

mt <- methods_text(res)
mt$text
#> [1] "Normality of each group was checked with the Shapiro-Wilk test (not rejected). Homogeneity of variances was checked with Levene's test centred on the median (not rejected). Assumptions were judged at alpha = .05. Therefore, the response sbp_post was compared across the levels of arm with the two-sample t-test. The effect size was Hedges' g (bias-corrected standardized mean difference), with its 95% confidence interval. Analyses were run in R (version 4.6.2) with the writR package (version 2.2.1)."
mt$references
#> [1] "Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815"
#> [2] "Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. Journal of the American Statistical Association, 69(346), 364-367. https://doi.org/10.1080/01621459.1974.10482955"               
#> [3] "Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style (R package version 2.2.1). https://doi.org/10.5281/zenodo.4603838"                                                             
#> [4] "Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size and related estimators. Journal of Educational Statistics, 6(2), 107-128. https://doi.org/10.3102/10769986006002107"                  
#> [5] "R Core Team. (2026). R: A language and environment for statistical computing (Version 4.6.2). R Foundation for Statistical Computing. https://www.R-project.org/"                                                    
#> [6] "Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591"                                        
#> [7] "Student. (1908). The probable error of a mean. Biometrika, 6(1), 1-25. https://doi.org/10.1093/biomet/6.1.1"
```

In a document, print the text with `results = "asis"`:

```` markdown
```{r, results = "asis", echo = FALSE}
cat(methods_text(res)$text)
```
````

## Tables

[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md),
[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
and
[`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
return data frames that
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) renders;
see [Tables for
papers](https://matcasti.github.io/writR/articles/tables.md).

``` r

knitr::kable(report_table(res, markdown = TRUE))
```

| Effect | Test | Statistic | p | Effect size | 95% CI |
|:---|:---|:---|:---|:---|:---|
| sbp_post by arm | Two-sample t-test | $`t_{~Student}`$(118) = 2.70 | .008 | $`g_{~Hedges}`$ = 0.49 | \[0.13, 0.85\] |

## PDF output and Greek letters

Symbols such as chi-squared, omega squared or epsilon squared use
Unicode letters. HTML, Word and PDF built with XeLaTeX or LuaLaTeX show
them; the older pdfLaTeX engine and the
[`pdf()`](https://rdrr.io/r/grDevices/pdf.html) graphics device do not.
For those, `options(writR.ascii = TRUE)` writes the names instead:

``` r

options(writR.ascii = TRUE)
lablr(k_sample(iris, Species, Sepal.Length))$full
#> [1] "F(2, 92.21) = 138.91, p < .001, omega2 = .74, 95% CI [.65, .80]"
options(writR.ascii = FALSE)
```

With `markdown = TRUE` the symbols are written in LaTeX math, which
every PDF engine renders.

## Markdown without LaTeX

LaTeX math needs MathJax in HTML and does not survive copying into a
word processor. `options(writR.math = "unicode")` writes the same labels
with Markdown italics and Unicode letters instead:

``` r

options(writR.math = "unicode")
lablr(k_sample(iris, Species, Sepal.Length), markdown = TRUE)$full
#> [1] "*F*(2, 92.21) = 138.91, *p* < .001, *ω*² = .74, 95% CI [.65, .80]"
options(writR.math = NULL)
```

## A results section, start to finish

```` markdown
---
title: "Exercise and blood pressure"
format: html
---

```{r, include = FALSE}
library(writR)
bp <- two_sample(clinic, arm, sbp_post)
steps <- two_sample(clinic, arm, steps)
```

## Methods

`r methods_text(bp)$text`

## Results

Systolic pressure after 12 weeks was lower in the exercise arm
(`r lablr(bp, markdown = TRUE)$full`), and participants in that arm walked
more (`r lablr(steps, markdown = TRUE)$full`).
````
