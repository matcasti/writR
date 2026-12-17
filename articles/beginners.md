# From a spreadsheet to your thesis

This article is for you if your supervisor asked you to analyse your
data with R and writR, and you have never used R. It follows one small
study from the spreadsheet to a Word document with the methods, the
results, a table and a figure. Each step is a line or two of code that
you can copy.

The study: 120 adults with high blood pressure, half in an exercise
programme and half in usual care. The question is whether systolic blood
pressure at the end differs between the two groups.

## 1. Install R, RStudio and writR

Install two programs, in this order:

- **R**, the language, from <https://cran.r-project.org>.
- **RStudio**, the window in which you write and run R, from
  <https://posit.co/download/rstudio-desktop/>.

Open RStudio. The panel at the bottom left is the *console*: type a line
there and press Enter to run it. Install writR once, with these two
lines:

``` r

install.packages("remotes")
remotes::install_github("matcasti/writR")
```

If R asks whether to update other packages, answer `3` (none): it is not
needed. You install a package once, but you load it every time you open
RStudio:

``` r

library(writR)
```

## 2. Make a project folder

In RStudio, choose *File \> New Project \> New Directory \> New
Project*, give it a name such as `thesis` and create it. Put your data
file in that folder. Then open a script with *File \> New File \> R
Script* and save it in the same folder: the script is where you keep
your analysis, so that you (and your supervisor) can run it again. Run a
line of the script with *Ctrl + Enter* (*Cmd + Enter* on a Mac).

Working in a project means that R looks for files in that folder, so you
can write `"study.xlsx"` instead of a long path.

## 3. Get the spreadsheet ready

R reads a spreadsheet best when it is a plain table:

- one row per participant (or per measurement), and one column per
  variable;
- the names of the variables in the first row, and nothing above them;
- no merged cells, no totals, no notes in the cells; colours are
  ignored;
- a missing value is an empty cell. If you used a code such as `999` or
  a mark such as `-`,
  [`read_data()`](https://matcasti.github.io/writR/reference/read_data.md)
  can handle it (step 4);
- groups written as words (`control`, `exercise`) rather than numbers.
  If they are numbers, see the end of step 4.

Names with spaces, accents or units, such as *Systolic pressure (mmHg)*,
are fine:
[`read_data()`](https://matcasti.github.io/writR/reference/read_data.md)
turns them into names that are easy to type and keeps the original ones
for your tables and text.

## 4. Read the data

[`read_data()`](https://matcasti.github.io/writR/reference/read_data.md)
reads Excel (`.xlsx`, `.xls`), csv and text files, and SPSS, Stata and
SAS files. It takes care of decimal commas, of the usual marks for
missing values and of the names of the columns, and it tells you what it
did. writR comes with a copy of this study as a csv file; with your own
file, write its name in quotes, such as `read_data("study.xlsx")`.

``` r

file <- system.file("extdata", "study.csv", package = "writR")
d <- read_data(file)
#> Read 120 rows and 8 columns from study.csv.
#> Renamed 5 columns so that they are easy to type (the original names are kept as labels): Age (years) -> Age_years, BMI (kg/m2) -> BMI_kg_m2, Systolic pressure before (mmHg) -> Systolic_pressure_before_mmHg, Systolic pressure (mmHg) -> Systolic_pressure_mmHg, Physical activity -> Physical_activity.
#> Read numbers written with a decimal comma in BMI_kg_m2.
#> Treated as missing: Systolic_pressure_mmHg (2 cells).
#> Check: Age_years has the value 999 in 3 rows, far from the rest. If it means a missing value, read the file again with na = c("", "NA", "-", 999).
```

The last line of that message points to something worth checking: three
participants have an age of 999, which in this study means “unknown”.
Read the file again and tell
[`read_data()`](https://matcasti.github.io/writR/reference/read_data.md)
that 999 means missing:

``` r

d <- read_data(file, na = c("", "NA", "-", 999))
#> Read 120 rows and 8 columns from study.csv.
#> Renamed 5 columns so that they are easy to type (the original names are kept as labels): Age (years) -> Age_years, BMI (kg/m2) -> BMI_kg_m2, Systolic pressure before (mmHg) -> Systolic_pressure_before_mmHg, Systolic pressure (mmHg) -> Systolic_pressure_mmHg, Physical activity -> Physical_activity.
#> Read numbers written with a decimal comma in BMI_kg_m2.
#> Treated as missing: Systolic_pressure_mmHg (2 cells).
#> Treated the codes 999 as missing in Age_years (3).
```

`d` is now your data in R. The arrow `<-` gives a name to what is on its
right, so that you can use it later. To see the data as a spreadsheet,
run `View(d)`; to see the names of the columns, run `names(d)`:

``` r

names(d)
#> [1] "ID"                            "Group"                        
#> [3] "Sex"                           "Age_years"                    
#> [5] "BMI_kg_m2"                     "Systolic_pressure_before_mmHg"
#> [7] "Systolic_pressure_mmHg"        "Physical_activity"
```

If your groups are numbers, such as 1 and 2, give them their names
before the analysis, so that the tables and the text say *control* and
*exercise*:

``` r

d$Group <- factor(d$Group, levels = c(1, 2), labels = c("control", "exercise"))
```

## 5. Look at the data

Before any test, look at the data.
[`summary()`](https://rdrr.io/r/base/summary.html) shows the minimum and
the maximum of each numeric column: check that they make sense, because
an age of 999 or a pressure of 1600 is an error in the spreadsheet, not
a finding.

``` r

summary(d)
#>          ID            Group            Sex        Age_years    
#>  Length   :120   Length   :120   Length   :120   Min.   :40.00  
#>  N.unique :120   N.unique :  2   N.unique :  2   1st Qu.:52.00  
#>  N.blank  :  0   N.blank  :  0   N.blank  :  0   Median :58.00  
#>  Min.nchar:  4   Min.nchar:  7   Min.nchar:  4   Mean   :58.59  
#>  Max.nchar:  4   Max.nchar:  8   Max.nchar:  6   3rd Qu.:65.00  
#>                                                  Max.   :82.00  
#>                                                  NAs    :3      
#>    BMI_kg_m2     Systolic_pressure_before_mmHg Systolic_pressure_mmHg
#>  Min.   :19.60   Min.   :119.0                 Min.   :114.0         
#>  1st Qu.:26.30   1st Qu.:143.5                 1st Qu.:134.0         
#>  Median :28.20   Median :152.0                 Median :145.0         
#>  Mean   :28.75   Mean   :151.6                 Mean   :144.9         
#>  3rd Qu.:30.85   3rd Qu.:160.2                 3rd Qu.:156.0         
#>  Max.   :38.00   Max.   :185.0                 Max.   :186.0         
#>  NAs    :1                                     NAs    :2             
#>  Physical_activity
#>  Length   :120    
#>  N.unique :  3    
#>  N.blank  :  0    
#>  Min.nchar:  3    
#>  Max.nchar:  8    
#>                   
#> 
```

Then describe each variable by group, as the results will:

``` r

desc_table(d, by = Group)
#> <writR> Descriptive statistics by Group 
#>                       variable    level    group  n missing
#>                            Sex   female  control 39       0
#>                            Sex     male  control 21       0
#>                            Sex   female exercise 31       0
#>                            Sex     male exercise 29       0
#>                      Age_years           control 58       2
#>                      Age_years          exercise 59       1
#>                      BMI_kg_m2           control 59       1
#>                      BMI_kg_m2          exercise 60       0
#>  Systolic_pressure_before_mmHg           control 60       0
#>  Systolic_pressure_before_mmHg          exercise 60       0
#>         Systolic_pressure_mmHg           control 59       1
#>         Systolic_pressure_mmHg          exercise 59       1
#>              Physical_activity     high  control  8       0
#>              Physical_activity      low  control 28       0
#>              Physical_activity moderate  control 24       0
#>              Physical_activity     high exercise 12       0
#>              Physical_activity      low exercise 27       0
#>              Physical_activity moderate exercise 21       0
#>                  text
#>            39 (65.0%)
#>            21 (35.0%)
#>            31 (51.7%)
#>            29 (48.3%)
#>    M = 57.6, SD = 9.8
#>    M = 59.6, SD = 8.1
#>    M = 28.9, SD = 4.1
#>    M = 28.6, SD = 3.1
#>  M = 151.3, SD = 14.0
#>  M = 151.9, SD = 11.2
#>  M = 148.6, SD = 17.1
#>  M = 141.2, SD = 13.6
#>             8 (13.3%)
#>            28 (46.7%)
#>            24 (40.0%)
#>            12 (20.0%)
#>            27 (45.0%)
#>            21 (35.0%)
#> Left out ID (a different value in each row); name it in `vars` to include it.
```

## 6. Choose the analysis

Write your question in plain words and find it below. The article [Which
function do I
need?](https://matcasti.github.io/writR/articles/function-guide.md) has
the full list.

| Your question | Function |
|----|----|
| Do two groups differ in a numeric variable? | `two_sample(d, group, variable)` |
| Do three or more groups differ? | `k_sample(d, group, variable)` |
| Did a measure change between two times, in the same people? | `two_sample(d, time, variable, rowid = id, paired = TRUE)` |
| Are two numeric variables related? | `corr_test(d, variable1, variable2)` |
| Are two categorical variables related (such as sex and group)? | `contingency(d, variable1, variable2)` |
| Does one variable predict another, adjusting for others? | `linear_reg(d, outcome ~ predictor + covariate)` |
| I am not sure which test fits | `autest(d, group, variable)` |

In every function, `x` is the column that makes the groups and `y` is
the column with the values. You do not choose between a *t*-test and a
Mann-Whitney test: writR checks the assumptions and chooses the test
that fits, and tells you why.

## 7. Run the test and read the result

``` r

bp <- two_sample(d, Group, Systolic_pressure_mmHg)
bp
#> <writR> Two Sample t-test 
#>   Systolic_pressure_mmHg by Group, n = 118 (2 rows with missing values left out)
#>   t(116) = 2.58, p = .011, g = 0.47, 95% CI [0.11, 0.83] 
#>   Test chosen from the assumption checks: see summary() or methods_text().
```

The result says which test was used, the size of the difference (the
*effect size*, here Hedges’ *g*) with its 95% confidence interval, and
the *p* value. The effect size and its interval answer “how big is the
difference?”, which matters more than whether *p* is below .05. To see
the assumption checks behind the choice of the test, run `summary(bp)`.

## 8. Write the results and the methods

[`results_text()`](https://matcasti.github.io/writR/reference/results_text.md)
writes the sentence for the results section, and
[`methods_text()`](https://matcasti.github.io/writR/reference/methods_text.md)
the paragraph for the statistical analysis. To use the original names of
the columns, the ones in your spreadsheet, set the labels once:

``` r

options(writR.labels = var_labels(d))
results_text(bp)
#> Systolic pressure (mmHg) was significantly higher in control (M =
#> 148.6, SD = 17.1) than in exercise (M = 141.2, SD = 13.6), t(116) =
#> 2.58, p = .011, g = 0.47, 95% CI [0.11, 0.83].
methods_text(bp)
#> Normality of each group was checked with the Shapiro-Wilk test (not
#> rejected). Homogeneity of variances was checked with Levene's test
#> centred on the median (not rejected). Assumptions were judged at alpha
#> = .05. Therefore, the response Systolic pressure (mmHg) was compared
#> across the levels of Group with the two-sample t-test. Rows with
#> missing values were left out of the analysis (n = 2). The effect size
#> was Hedges' g (bias-corrected standardized mean difference), with its
#> 95% confidence interval. Analyses were run in R (version 4.6.2) with
#> the writR package (version 2.2.1).
#> 
#> References
#> - Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815
#> - Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. Journal of the American Statistical Association, 69(346), 364-367. https://doi.org/10.1080/01621459.1974.10482955
#> - Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style (R package version 2.2.1). https://doi.org/10.5281/zenodo.4603838
#> - Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size and related estimators. Journal of Educational Statistics, 6(2), 107-128. https://doi.org/10.3102/10769986006002107
#> - R Core Team. (2026). R: A language and environment for statistical computing (Version 4.6.2). R Foundation for Statistical Computing. https://www.R-project.org/
#> - Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591
#> - Student. (1908). The probable error of a mean. Biometrika, 6(1), 1-25. https://doi.org/10.1093/biomet/6.1.1
```

Read the text before you paste it: it reports the numbers correctly, but
only you and your supervisor know whether the test answers the question
of your study.

## 9. Tables and figures

The first table of a thesis or paper compares the groups at the start:

``` r

table_one(d, Group, c(Sex, Age_years, BMI_kg_m2, Systolic_pressure_before_mmHg))
#>  Variable                        Level  control (n = 60)    
#>  Sex                             female 39 (65.0%)          
#>                                  male   21 (35.0%)          
#>  Age (years)                            M = 57.6, SD = 9.8  
#>  BMI (kg/m2)                            M = 28.9, SD = 4.1  
#>  Systolic pressure before (mmHg)        M = 151.3, SD = 14.0
#>  exercise (n = 60)    Test                                 Statistic     
#>  31 (51.7%)           Chi-squared test (Yates' correction) χ²(1) = 1.68  
#>  29 (48.3%)                                                              
#>  M = 59.6, SD = 8.1   Two-sample t-test                    t(115) = -1.18
#>  M = 28.6, SD = 3.1   Two-sample t-test                    t(117) = 0.36 
#>  M = 151.9, SD = 11.2 Two-sample t-test                    t(118) = -0.26
#>  p (Holm) Effect size
#>  .780     V = .10    
#>                      
#>  .780     g = -0.22  
#>  > .999   g = 0.07   
#>  > .999   g = -0.05
```

And every result has its figure:

``` r

plot(bp)
```

![Systolic pressure by group, with the test result in the
subtitle](beginners_files/figure-html/unnamed-chunk-13-1.png)

## 10. Take everything to Word

[`write_report()`](https://matcasti.github.io/writR/reference/write_report.md)
puts the methods, the results, the tables and the figures of every
analysis you give it into one Word document, ready to edit:

``` r

t1 <- table_one(d, Group, c(Sex, Age_years, BMI_kg_m2, Systolic_pressure_before_mmHg))
write_report(t1, bp, file = "results.docx")
```

The file appears in your project folder. If you change the data or the
analysis, run the script again and the document is written again with
the new numbers (add `overwrite = TRUE` to replace the old file).

## 11. When R complains

An error message is R asking for something. These are the ones you are
most likely to meet:

| R says | What it means and what to do |
|----|----|
| `could not find function "read_data"` | writR is not loaded: run [`library(writR)`](https://matcasti.github.io/writR/). |
| `object 'study.xlsx' not found` | A file name needs quotes: `read_data("study.xlsx")`. |
| `There is no file "study.xlsx" in the folder R is working in` | The file is not in the project folder, or its name or extension is different. Check with [`list.files()`](https://rdrr.io/r/base/list.files.html). |
| `names a column that is not in data ... Did you mean ...?` | A typo in a column name; R tells you the closest name. Upper and lower case count. |
| `The response "..." must be numeric ... It holds numbers stored as text` | The column has numbers mixed with text, such as `-` or `25,1`. Read the file with [`read_data()`](https://matcasti.github.io/writR/reference/read_data.md), and add the odd entries to `na`. |
| `` `x` and `y` look swapped `` | The group column goes first and the values second: `two_sample(d, Group, Systolic_pressure_mmHg)`. |
| `writR takes the names of the columns, not a formula` | Write the two columns separately, as the message shows. |
| `must have two levels, not 3. Use k_sample()` | With three or more groups, use [`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md). |
| A `+` at the start of the console line | A parenthesis or a quote is not closed. Press *Esc* and run the line again. |

## 12. Cite what you used

The methods paragraph names the tests and the packages. To cite writR
and R in your reference list, run:

``` r

citation("writR")
citation()
```
