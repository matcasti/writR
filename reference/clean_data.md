# Prepare data for a group comparison

Selects the grouping factor, the response and (for repeated measures)
the subject identifier, removes missing values in the way the design
needs, and returns the data in long or wide format. Every test in writR
calls it first, so it is also a quick way to see which observations a
test will use.

## Usage

``` r
clean_data(
  data,
  x,
  y,
  rowid = NULL,
  paired = FALSE,
  wide = FALSE,
  character.only = FALSE,
  ...
)
```

## Arguments

- data:

  Data frame with the variables named in `x`, `y` and `rowid`.

- x:

  Grouping factor, quoted or unquoted.

- y:

  Numeric response, quoted or unquoted.

- rowid:

  Subject identifier for repeated measures, quoted or unquoted. If
  `NULL` with `paired = TRUE`, the data are assumed to be sorted so that
  the i-th value of each level belongs to the same subject.

- paired:

  Logical. `TRUE` for repeated measures (within-subjects), the default
  `FALSE` for independent groups.

- wide:

  Logical. `TRUE` returns one column per level of `x`; the default
  `FALSE` returns long data.

- character.only:

  Logical. If `TRUE`, `x`, `y` and `rowid` are variables that hold the
  column names, instead of the names themselves.

- ...:

  Not used; unknown arguments give a warning.

  The number of rows (or, when `paired = TRUE`, subjects) left out for
  missing values is kept in the attribute `"removed"`.

## Value

A `data.table`. In long format it has the columns `rowid`, `x` and `y`
(named as in `data`), with `x` and `rowid` as factors. In wide format it
has `rowid` and one column per level of `x`.

## Details

For independent groups, rows with a missing group or response are
dropped. Blank group labels (`""` or spaces, as
[`read.csv()`](https://rdrr.io/r/utils/read.table.html) gives for an
empty cell) count as missing. A group that had rows but no values of the
response is left out with a warning that names it. For repeated measures
(`paired = TRUE`), a subject is kept only when it has a value at every
level of `x`, so that all levels are compared on the same subjects;
levels with no values at all are dropped first.

## See also

[`two_sample()`](https://matcasti.github.io/writR/reference/two_sample.md),
[`k_sample()`](https://matcasti.github.io/writR/reference/k_sample.md)
and
[`check_assumptions()`](https://matcasti.github.io/writR/reference/check_assumptions.md),
which call it.

## Examples

``` r
# Independent groups: one row per observation
clean_data(PlantGrowth, group, weight)
#>      rowid  group weight
#>     <fctr> <fctr>  <num>
#>  1:      1   ctrl   4.17
#>  2:      2   ctrl   5.58
#>  3:      3   ctrl   5.18
#>  4:      4   ctrl   6.11
#>  5:      5   ctrl   4.50
#>  6:      6   ctrl   4.61
#>  7:      7   ctrl   5.17
#>  8:      8   ctrl   4.53
#>  9:      9   ctrl   5.33
#> 10:     10   ctrl   5.14
#> 11:      1   trt1   4.81
#> 12:      2   trt1   4.17
#> 13:      3   trt1   4.41
#> 14:      4   trt1   3.59
#> 15:      5   trt1   5.87
#> 16:      6   trt1   3.83
#> 17:      7   trt1   6.03
#> 18:      8   trt1   4.89
#> 19:      9   trt1   4.32
#> 20:     10   trt1   4.69
#> 21:      1   trt2   6.31
#> 22:      2   trt2   5.12
#> 23:      3   trt2   5.54
#> 24:      4   trt2   5.50
#> 25:      5   trt2   5.37
#> 26:      6   trt2   5.29
#> 27:      7   trt2   4.92
#> 28:      8   trt2   6.15
#> 29:      9   trt2   5.80
#> 30:     10   trt2   5.26
#>      rowid  group weight
#>     <fctr> <fctr>  <num>

# Repeated measures: only subjects measured at every time are kept
st <- stroop
st$score[c(1, 5)] <- NA
nrow(clean_data(st, time, score, rowid = subject, paired = TRUE))
#> [1] 174
clean_data(st, "time", "score", rowid = "subject", paired = TRUE, wide = TRUE)
#> Key: <rowid>
#>      rowid   pre   mid  post
#>     <fctr> <num> <num> <num>
#>  1:    S02 158.8 167.3 173.3
#>  2:    S03 161.7 146.2 185.3
#>  3:    S04 148.1 141.5 193.5
#>  4:    S06  99.7 127.4 133.5
#>  5:    S07 162.0 178.4 198.1
#>  6:    S08 187.7 181.9 196.1
#>  7:    S09 147.3 172.5 178.6
#>  8:    S10 171.9 224.0 211.4
#>  9:    S11 124.2 135.4 139.0
#> 10:    S12 144.0 161.0 170.6
#> 11:    S13 136.9 166.0 193.3
#> 12:    S14 198.1 165.3 198.4
#> 13:    S15 169.6 198.2 211.1
#> 14:    S16 110.3 118.3 119.7
#> 15:    S17 170.5 196.7 204.6
#> 16:    S18 135.9 158.6 183.8
#> 17:    S19 191.4 190.6 201.8
#> 18:    S20 184.6 187.1 212.2
#> 19:    S21 127.1 130.6 159.4
#> 20:    S22 138.6 165.2 155.2
#> 21:    S23 102.0 105.8 142.8
#> 22:    S24 181.8 172.8 194.3
#> 23:    S25 115.8 132.9 134.5
#> 24:    S26 137.2 146.6 175.9
#> 25:    S27 127.3 129.0 134.8
#> 26:    S28 123.9 157.1 173.2
#> 27:    S29 136.2 157.4 173.0
#> 28:    S30 177.8 199.7 189.3
#> 29:    S31 120.5  94.9 108.9
#> 30:    S32 117.5 110.0 107.1
#> 31:    S33 169.7 147.3 152.4
#> 32:    S34 130.4 122.8 116.7
#> 33:    S35 138.1 119.0 133.9
#> 34:    S36 116.9 102.0 101.5
#> 35:    S37 116.5 108.9 101.6
#> 36:    S38 110.5 122.1  98.0
#> 37:    S39 142.2 127.2 119.3
#> 38:    S40 135.2 147.3 135.6
#> 39:    S41 149.2 154.3 135.8
#> 40:    S42 190.6 181.5 187.9
#> 41:    S43 141.4 137.0 124.6
#> 42:    S44 186.6 195.9 180.9
#> 43:    S45 135.0 137.2 154.3
#> 44:    S46 134.7 117.4 113.3
#> 45:    S47 178.0 151.1 180.4
#> 46:    S48 103.1 150.9 123.3
#> 47:    S49 149.4 180.2 138.8
#> 48:    S50 170.9 180.6 151.1
#> 49:    S51 145.8 141.8  99.4
#> 50:    S52 103.4  95.9  66.2
#> 51:    S53 135.8 137.0 155.5
#> 52:    S54 145.0 144.8 124.2
#> 53:    S55 107.8 111.3 124.8
#> 54:    S56 172.1 155.2 137.7
#> 55:    S57 164.2 155.1 140.5
#> 56:    S58 163.6 156.5 125.7
#> 57:    S59 120.0 105.4  79.8
#> 58:    S60  98.3 115.0 100.0
#>      rowid   pre   mid  post
#>     <fctr> <num> <num> <num>
```
