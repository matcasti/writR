# Simulated two-arm trial of an exercise programme

120 simulated adults with high blood pressure, randomised to usual care
or a 12-week exercise programme. It has numeric and categorical baseline
variables for a "Table 1", a before-after outcome and a skewed count, so
that most functions of the package can be tried on it. The programme
lowers systolic pressure by about 6 mmHg more than usual care. Made with
`data-raw/clinic.R`; no real patient is included.

## Usage

``` r
clinic
```

## Format

A data frame with 120 rows and 10 columns:

- id:

  Patient identifier.

- arm:

  `control` (usual care) or `exercise`.

- sex:

  `female` or `male`.

- age:

  Age in years.

- bmi:

  Body mass index, kg/m^2 (slightly right-skewed).

- smoker:

  Current smoker: `no` or `yes`.

- activity:

  Physical activity at baseline: `low`, `moderate` or `high`.

- sbp_pre, sbp_post:

  Systolic blood pressure (mmHg) before and after the 12 weeks.

- steps:

  Daily steps at the end of the programme (right-skewed, higher with
  more reported activity and in the exercise arm).

## Source

Simulated for writR.

## See also

[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md),
[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
[`equivalence_test()`](https://matcasti.github.io/writR/reference/equivalence_test.md),
[`corr_test()`](https://matcasti.github.io/writR/reference/corr_test.md)
and
[`contingency()`](https://matcasti.github.io/writR/reference/contingency.md)
use it in their examples.

## Examples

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
