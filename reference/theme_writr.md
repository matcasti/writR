# Theme and colours of the writR plots

`theme_writr()` is the ggplot2 theme of every plot in the package and
`writr_colors()` its named colours. Change them for every plot with the
options `writR.theme` (a ggplot2 theme) and `writR.colors` (a named
vector or list that overrides some colours).

## Usage

``` r
theme_writr(base_size = 11, base_family = "")

writr_colors()
```

## Arguments

- base_size:

  Base font size, in points. Default `11`.

- base_family:

  Base font family.

## Value

`theme_writr()` returns a ggplot2 theme; `writr_colors()` returns a
named character vector: `main`, `light`, `accent`, `points`, `line`,
`neutral` and `groups1` to `groups8` (the palette for groups).

## See also

[`plot.writR()`](https://matcasti.github.io/writR/reference/plot.writR.md).

## Examples

``` r
writr_colors()
#>      main     light    accent    points      line   neutral   groups1   groups2 
#> "#2E5C85" "#9DBDDB" "#D55E00" "#5E7183" "#1B3247"  "grey60" "#2E5C85" "#D55E00" 
#>   groups3   groups4   groups5   groups6   groups7   groups8 
#> "#009E73" "#CC79A7" "#E69F00" "#56B4E9" "#7A7A8C" "#B8860B" 
p <- plot(two_sample(ToothGrowth, supp, len))
p + theme_writr(base_size = 14)


# Change the main colour of every plot
old <- options(writR.colors = c(main = "darkred"))
plot(one_sample(ToothGrowth, len, test.value = 20))

options(old)
```
