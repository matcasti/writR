# Language of the text

[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md),
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md),
[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
[`report_table()`](https://matcasti.github.io/writR/reference/report_table.md)
and
[`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
write English (`"en"`, the default) or Spanish (`"es"`). Each takes a
`lang` argument, which defaults to the option `writR.lang`, so
`options(writR.lang = "es")` once at the top of a script or document
sets the language of every sentence and table that follows. The
descriptive statistics follow the language too (`M`, `DE`, `Mdn`, `RIC`
in Spanish), and so do the confidence intervals (`IC 95%`).

## Details

Symbols of the statistics (`t`, `F`, `r`, `p`) and the references of
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
are the same in both languages, as in the Spanish editions of the APA
style; numbers keep the decimal point.

## See also

[`var_labels()`](https://matcasti.github.io/writR/reference/var_labels.md)
to name the variables in the words of the paper.

## Examples

``` r
res <- two_sample(clinic, arm, sbp_post)
results_text(res, lang = "es")
#> sbp_post fue significativamente mayor en control (M = 148.6, DE = 17.0)
#> que en exercise (M = 141.0, DE = 13.6), t(118) = 2.70, p = .008, g =
#> 0.49, IC 95% [0.13, 0.85].
methods_text(res, lang = "es")
#> La normalidad de cada grupo se evaluó con la prueba de Shapiro-Wilk (no
#> se rechazó). La homogeneidad de varianzas se evaluó con la prueba de
#> Levene centrada en la mediana (no se rechazó). Los supuestos se
#> evaluaron con alfa = .05. Por lo tanto, la respuesta sbp_post se
#> comparó entre los niveles de arm con la prueba t de Student para dos
#> muestras. El tamaño del efecto fue la g de Hedges (diferencia de medias
#> estandarizada con corrección de sesgo), con su intervalo de confianza
#> del 95%. Los análisis se realizaron en R (versión 4.6.2) con el paquete
#> writR (versión 2.2.1).
#> 
#> References
#> - Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815
#> - Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. Journal of the American Statistical Association, 69(346), 364-367. https://doi.org/10.1080/01621459.1974.10482955
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style (R package version 2.2.1). https://doi.org/10.5281/zenodo.4603838
#> - Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size and related estimators. Journal of Educational Statistics, 6(2), 107-128. https://doi.org/10.3102/10769986006002107
#> - R Core Team. (2026). R: A language and environment for statistical computing (Version 4.6.2). R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
#> - Student. (1908). The probable error of a mean. Biometrika, 6(1), 1-25. https://doi.org/10.1093/biomet/6.1.1

old <- options(writR.lang = "es")
table_one(clinic, arm, c(age, sex))
#>  Variable Nivel  control (n = 60)   exercise (n = 60) 
#>  age             M = 57.2, DE = 9.9 M = 59.4, DE = 8.1
#>  sex      female 39 (65.0%)         31 (51.7%)        
#>           male   21 (35.0%)         29 (48.3%)        
#>  Prueba                                                 Estadístico    p (Holm)
#>  Prueba t de Student para dos muestras                  t(118) = -1.37 .346    
#>  Prueba chi cuadrado de Pearson con corrección de Yates χ²(1) = 1.68   .346    
#>                                                                                
#>  Tamaño del efecto
#>  g = -0.25        
#>  V = .10          
#>                   
options(old)
```
