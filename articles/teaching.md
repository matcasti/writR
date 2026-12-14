# Teaching with simulated data

Real data are the best teachers, but they have one flaw in class: nobody
knows the right answer. With simulated data the answer is known, so
students can run a test and then check what it found against the truth
that made the data.

| Function | What it makes | The truth that comes with it |
|----|----|----|
| [`simulate_groups()`](https://matcasti.github.io/writR/reference/simulate.md) | groups or repeated measures with a set standardized difference | the mean of each group, `attr(x, "truth")` |
| [`simulate_correlation()`](https://matcasti.github.io/writR/reference/simulate.md) | two variables with a set correlation | the correlation you asked for |
| `clinic` | a whole two-arm trial, ready to describe and test | exercise lowers systolic pressure by about 6 mmHg more than usual care |

The `seed` argument makes the data reproducible, so every student gets
the same numbers, without changing the random numbers of the rest of the
session.

## Exercise 1: an effect you know

Two groups half a standard deviation apart:

``` r

d <- simulate_groups(n = 40, effect = 0.5, seed = 1)
attr(d, "truth")$means
#>  A  B 
#> 50 55
res <- two_sample(d, group, y)
res
#> <writR> Two Sample t-test 
#>   y by group, n = 80
#>   t(78) = -2.61, p = .011, g = -0.58, 95% CI [-1.02, -0.13] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
plot(res)
```

![](teaching_files/figure-html/unnamed-chunk-2-1.svg)

Questions for students: does the confidence interval of *g* contain 0.5?
Run it with `seed = 2`, `3`, `4`… How often does it?

## Exercise 2: when the *t* test is the wrong tool

The same difference, with skewed errors:

``` r

s <- simulate_groups(n = 40, effect = 0.5, distribution = "skewed", seed = 1)
two_sample(s, group, y)
#> <writR> Wilcoxon rank sum exact test 
#>   y by group, n = 80
#>   ln(W) = 5.91, p < .001, r = -.54, 95% CI [-.69, -.33] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
summary(two_sample(s, group, y))
#> <writR> Wilcoxon rank sum exact test 
#> 
#>         y      x statistic      p.value                       method
#>    <char> <char>     <num>        <num>                       <char>
#> 1:      y  group     370.5 2.084808e-05 Wilcoxon rank sum exact test
#>    alternative  estimate conf.level   conf.low  conf.high
#>         <char>     <num>      <num>      <num>      <num>
#> 1:   two.sided -0.536875       0.95 -0.6933412 -0.3320655
#>                   effectsize n_obs
#>                       <char> <int>
#> 1: rank-biserial correlation    80
#> 
#> Assumption checks
#> Index: <check>
#>        check  group                                  test statistic
#>       <char> <char>                                <char>     <num>
#> 1: normality      A                          Shapiro-Wilk 0.7696452
#> 2: normality      B                          Shapiro-Wilk 0.8539177
#> 3:  variance   <NA> Levene's test (centred on the median) 0.3240667
#>         p.value    met   note
#>           <num> <lgcl> <char>
#> 1: 1.672429e-06  FALSE   <NA>
#> 2: 1.121468e-04  FALSE   <NA>
#> 3: 5.708097e-01   TRUE   <NA>
#> 
#> Report: ln(W) = 5.91, p < .001, r = -.54, 95% CI [-.69, -.33] 
#> 
#> Methods: Normality of each group was checked with the Shapiro-Wilk test (rejected in at least one group). Assumptions were judged at alpha = .05. Therefore, the response y was compared across the levels of group with the Wilcoxon rank sum exact test. The effect size was the rank-biserial correlation, with its 95% confidence interval.
```

The checks reject normality, so writR moves to the Wilcoxon test.
Compare the three families on the same data:

``` r

two_sample(s, group, y, type = "p")
#> <writR> Welch Two Sample t-test 
#>   y by group, n = 80
#>   t(77.83) = -3.24, p = .002, g = -0.72, 95% CI [-1.16, -0.27]
two_sample(s, group, y, type = "np")
#> <writR> Wilcoxon rank sum exact test 
#>   y by group, n = 80
#>   ln(W) = 5.91, p < .001, r = -.54, 95% CI [-.69, -.33]
two_sample(s, group, y, type = "r")
#> <writR> Yuen's test on trimmed means for independent samples 
#>   y by group, n = 80
#>   t(41.49) = -3.95, p < .001, dR = -0.95, 95% CI [-1.48, -0.50]
```

## Exercise 3: error rates and power by simulation

With `effect = 0` the null hypothesis is true, and the share of
significant results estimates the type I error rate. With an effect, it
estimates power. A few hundred repetitions take seconds:

``` r

reject <- function(effect, distribution, type, reps = 300) {
  p <- vapply(seq_len(reps), function(i) {
    d <- simulate_groups(n = 20, effect = effect, distribution = distribution)
    two_sample(d, group, y, type = type)$p.value
  }, numeric(1))
  mean(p < 0.05)
}
set.seed(10)
rates <- expand.grid(distribution = c("normal", "heavy"), type = c("p", "np"),
                     stringsAsFactors = FALSE)
rates$type_I <- mapply(reject, 0, rates$distribution, rates$type)
rates$power  <- mapply(reject, 0.8, rates$distribution, rates$type)
rates
#>   distribution type     type_I     power
#> 1       normal    p 0.05333333 0.7200000
#> 2        heavy    p 0.04333333 0.7333333
#> 3       normal   np 0.04000000 0.6600000
#> 4        heavy   np 0.04333333 0.9133333
```

With normal data both tests keep close to their 5% error rate and have
similar power; with heavy tails the *t* test loses power that the rank
test keeps. The robust test (`type = "r"`) can join the comparison too;
it is slower, because its effect size is bootstrapped.

## Exercise 4: repeated measures

``` r

r <- simulate_groups(n = 25, k = 3, effect = 0.3, paired = TRUE, rho = 0.7, seed = 5)
k_sample(r, group, y, rowid = subject, paired = TRUE)
#> <writR> Repeated measures ANOVA 
#>   y by group, n = 25 subjects
#>   F(2, 48) = 9.74, p < .001, ω² = .26, 95% CI [.06, .43] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
pairwise_test(r, group, y, rowid = subject, paired = TRUE)
#> <writR> Pairwise comparisons: Paired t-test 
#>   y by group, p values adjusted: holm
#>  group1 group2 estimate statistic    df p.value p.adjusted
#>  <char> <char>    <num>     <num> <num>  <char>     <char>
#>      T1     T2   -1.417    -0.927    24    .363       .363
#>      T1     T3   -5.803    -4.158    24  < .001       .001
#>      T2     T3   -4.386    -3.775    24  < .001       .002
```

Lower `rho` and the same effect becomes harder to detect: a good way to
show why repeated measures are efficient.

## Exercise 5: correlation and its pitfalls

``` r

m <- simulate_correlation(n = 50, rho = 0.7, distribution = "monotonic", seed = 3)
corr_test(m, x, y, type = "p")
#> <writR> Pearson's product-moment correlation 
#>   x and y (pairs), n = 50
#>   t(48) = 4.67, p < .001, r = .56, 95% CI [.33, .72]
corr_test(m, x, y, type = "np")
#> <writR> Spearman's rank correlation rho 
#>   x and y (pairs), n = 50
#>   S = 6198.98, p < .001, ρ = .70, 95% CI [.50, .83]
plot(corr_test(m, x, y, type = "np"))
```

![](teaching_files/figure-html/unnamed-chunk-7-1.svg)

The relation is perfectly ordered but not straight, so Spearman’s rho
sees it more fully than Pearson’s *r*. With `distribution = "outliers"`,
a few points can create or hide a correlation; the percentage bend
correlation (`type = "r"`) resists them.

## Exercise 6: a whole study

The `clinic` trial has everything a first analysis needs: baseline
characteristics to compare, a primary outcome, a skewed secondary
outcome and categorical variables.

``` r

table_one(clinic, "arm", c("age", "sex", "bmi", "smoker", "sbp_pre"))
#>  Variable Level  control              exercise            
#>  age             M = 57.2, SD = 9.9   M = 59.4, SD = 8.1  
#>  sex      female 39 (65.0%)           31 (51.7%)          
#>           male   21 (35.0%)           29 (48.3%)          
#>  bmi             M = 28.8, SD = 4.1   M = 28.6, SD = 3.1  
#>  smoker   no     46 (76.7%)           51 (85.0%)          
#>           yes    14 (23.3%)           9 (15.0%)           
#>  sbp_pre         M = 151.3, SD = 14.0 M = 151.9, SD = 11.2
#>  Test                                                         Statistic     
#>  Two Sample t-test                                            t(118) = -1.37
#>  Pearson's Chi-squared test with Yates' continuity correction χ²(1) = 1.68  
#>                                                                             
#>  Two Sample t-test                                            t(118) = 0.28 
#>  Pearson's Chi-squared test with Yates' continuity correction χ²(1) = 0.86  
#>                                                                             
#>  Two Sample t-test                                            t(118) = -0.26
#>  p    Effect size
#>  .173 g = -0.25  
#>  .195 V = .10    
#>                  
#>  .778 g = 0.05   
#>  .354 V = .05    
#>                  
#>  .796 g = -0.05
clinic$change <- clinic$sbp_post - clinic$sbp_pre
two_sample(clinic, arm, change)
#> <writR> Two Sample t-test 
#>   change by arm, n = 120
#>   t(118) = 6.58, p < .001, g = 1.19, 95% CI [0.80, 1.58] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```

Students can then write the methods and results sections with
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
and [`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) and
compare them with what writR wrote.
