# Descriptive statistics for several variables, by group

Summarises every variable of `vars`, overall or for each level of `by`.
Numeric variables get the number of values and missing values, mean, SD,
median, interquartile range, minimum, maximum and the text of
[`cent_disp()`](https://matcasti.github.io/writR/reference/cent_disp.md);
categorical variables (factor, character or logical) get the count and
percentage of each level, with percentages of the non-missing values.

## Usage

``` r
desc_table(
  data,
  vars = NULL,
  by = NULL,
  type = "auto",
  digits = 1,
  lang = getOption("writR.lang", "en"),
  character.only = FALSE,
  ...
)

# S3 method for class 'writR_desc'
print(x, ...)

# S3 method for class 'writR_desc'
plot(x, title = NULL, subtitle = NULL, ...)
```

## Arguments

- data:

  A data frame.

- vars:

  The columns to describe, with or without quotes: `c(age, bmi)`,
  `c("age", "bmi")` or a range such as `age:bmi`. Defaults to every
  column except `by` and identifiers (text columns, or columns named
  `id`, with a different value in each row).

- by:

  A grouping column, with or without quotes, or `NULL` (default) for no
  grouping.

- type:

  How the `text` column describes numeric variables: `"auto"` (default;
  mean and SD when the Shapiro-Wilk test does not reject normality in
  any group, median and IQR otherwise, the same for every group of a
  variable), `"p"`, `"np"` or `"r"`. See
  [`cent_disp()`](https://matcasti.github.io/writR/reference/cent_disp.md).

- digits:

  Decimals of the `text` column. Default `1`.

- lang:

  Language of the `text` column (`M`, `SD` or `M`, `DE`) and of the
  group of all rows: `"en"` (default) or `"es"`. See
  [writR-lang](https://matcasti.github.io/writR/reference/writR-lang.md).

- character.only:

  `TRUE` to give `vars` and `by` as strings held in variables; names
  with or without quotes are read either way.

- ...:

  Not used; misspelled arguments are reported.

- x:

  A `writR_desc` table.

- title, subtitle:

  Plot labels.

## Value

A `writR_desc` table (a `data.table`) with one row per variable (and
level, for categorical variables) and group: `variable`, `level`,
`group`, `n`, `missing`, `mean`, `sd`, `median`, `iqr`, `min`, `max`,
`percent` and `text`.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws the
numeric variables.

## See also

[`table_one()`](https://matcasti.github.io/writR/reference/table_one.md)
for a table of groups with tests,
[`cent_disp()`](https://matcasti.github.io/writR/reference/cent_disp.md)
for one vector.

## Examples

``` r
desc_table(iris, by = "Species")
#> <writR> Descriptive statistics by Species 
#>      variable      group  n missing                 text
#>  Sepal.Length     setosa 50       0    M = 5.0, SD = 0.4
#>  Sepal.Length versicolor 50       0    M = 5.9, SD = 0.5
#>  Sepal.Length  virginica 50       0    M = 6.6, SD = 0.6
#>   Sepal.Width     setosa 50       0    M = 3.4, SD = 0.4
#>   Sepal.Width versicolor 50       0    M = 2.8, SD = 0.3
#>   Sepal.Width  virginica 50       0    M = 3.0, SD = 0.3
#>  Petal.Length     setosa 50       0    M = 1.5, SD = 0.2
#>  Petal.Length versicolor 50       0    M = 4.3, SD = 0.5
#>  Petal.Length  virginica 50       0    M = 5.6, SD = 0.6
#>   Petal.Width     setosa 50       0 Mdn = 0.2, IQR = 0.1
#>   Petal.Width versicolor 50       0 Mdn = 1.3, IQR = 0.3
#>   Petal.Width  virginica 50       0 Mdn = 2.0, IQR = 0.5

# Categorical and numeric variables together
desc_table(clinic, c("age", "sex", "steps"), by = "arm")
#> <writR> Descriptive statistics by arm 
#>  variable  level    group  n missing                       text
#>       age         control 60       0         M = 57.2, SD = 9.9
#>       age        exercise 60       0         M = 59.4, SD = 8.1
#>       sex female  control 39       0                 39 (65.0%)
#>       sex   male  control 21       0                 21 (35.0%)
#>       sex female exercise 31       0                 31 (51.7%)
#>       sex   male exercise 29       0                 29 (48.3%)
#>     steps         control 60       0 Mdn = 5741.0, IQR = 4338.0
#>     steps        exercise 60       0 Mdn = 7176.0, IQR = 6308.2
```
