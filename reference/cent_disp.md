# Centre and dispersion as text

Writes the centre and spread of a numeric vector as report-ready text,
for example `M = 5.8, SD = 0.8`.

## Usage

``` r
cent_disp(
  x,
  type = if (is.null(str.a)) "auto" else "custom",
  str.a = NULL,
  k = 1,
  markdown = TRUE
)
```

## Arguments

- x:

  A numeric vector. Missing values are dropped.

- type:

  `"auto"` (default), `"p"` (mean and SD), `"np"` (median and IQR),
  `"r"` (trimmed mean and winsorized SD) or `"custom"` (used when
  `str.a` is given).

- str.a:

  A template with function names in braces, such as
  `"{median} [{IQR}]"`. Each function receives `x`.

- k:

  Number of decimals. Default `1`.

- markdown:

  `TRUE` (default) writes the symbols in italics for R Markdown or
  Quarto.

## Value

A character string.

## Details

With `type = "auto"` (default) the Shapiro-Wilk test decides: the mean
and standard deviation for normal-looking data, the median and
interquartile range otherwise. `type = "r"` gives the 20% trimmed mean
and the winsorized standard deviation. A custom template (`str.a`) can
call any function by name inside braces, such as `"{mean} ({sd})"`.

## See also

[`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
for every group of a data frame,
[`lablr()`](https://matcasti.github.io/writR/reference/lablr.md) for
tests.

## Examples

``` r
cent_disp(iris$Sepal.Length)
#> [1] "*Mdn* = 5.8, *IQR* = 1.3"
cent_disp(iris$Sepal.Length, type = "np", markdown = FALSE)
#> [1] "Mdn = 5.8, IQR = 1.3"
cent_disp(iris$Sepal.Length, str.a = "{mean} ({sd})", k = 2)
#> [1] "5.84 (0.83)"
```
