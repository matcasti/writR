# Read a data file, ready for analysis

Reads the data of a study from a CSV or text file, an Excel workbook or
an SPSS, Stata or SAS file, and fixes on the way the problems that most
often stop a first analysis: numbers written with a decimal comma
(`130,5`), numbers stored as text, cells such as `"-"` or `"N/A"` that
mean a missing value, and column names with spaces or accents that are
awkward to type. It then says, in plain words, what it changed and what
deserves a look, such as a code like 999 that may stand for a missing
value.

## Usage

``` r
read_data(
  file,
  sheet = 1,
  na = c("", "NA", "N/A", "n/a", "-", "."),
  clean_names = TRUE,
  quiet = FALSE
)
```

## Arguments

- file:

  Path to the file: `.csv`, `.txt` or `.tsv` (any separator, decimal
  point or comma, UTF-8 or Latin-1 as Excel saves them), `.xlsx` or
  `.xls` (needs the readxl package), `.sav`, `.dta` or `.sas7bdat`
  (needs the haven package).

- sheet:

  For Excel files, the sheet to read, by name or number (default the
  first).

- na:

  Values that mean "missing". Text such as `"-"` applies to every
  column; numbers such as `999` apply to the numeric columns. The
  default covers empty cells and the usual marks (`"NA"`, `"N/A"`,
  `"-"`, `"."`).

- clean_names:

  `TRUE` (default) makes the column names easy to type:
  `Reaction time (ms)` becomes `Reaction_time_ms`, and letters lose
  their accents. The original names are kept as labels, so that results,
  tables and figures can still use them (see
  [`var_labels()`](https://matcasti.github.io/writR/reference/var_labels.md)).

- quiet:

  `TRUE` hides the summary of what was read and changed.

## Value

A data frame. Columns whose name was changed keep their original name in
their `"label"` attribute; for SPSS, Stata and SAS files, columns with
value labels become factors.

## See also

[`var_labels()`](https://matcasti.github.io/writR/reference/var_labels.md)
to use the labels in the text,
[`desc_table()`](https://matcasti.github.io/writR/reference/desc_table.md)
to look at the data, and the article "From a spreadsheet to your thesis"
on the package website.

## Examples

``` r
f <- system.file("extdata", "study.csv", package = "writR")
d <- read_data(f)
#> Read 120 rows and 8 columns from study.csv.
#> Renamed 5 columns so that they are easy to type (the original names are kept as labels): Age (years) -> Age_years, BMI (kg/m2) -> BMI_kg_m2, Systolic pressure before (mmHg) -> Systolic_pressure_before_mmHg, Systolic pressure (mmHg) -> Systolic_pressure_mmHg, Physical activity -> Physical_activity.
#> Read numbers written with a decimal comma in BMI_kg_m2.
#> Treated as missing: Systolic_pressure_mmHg (2 cells).
#> Check: Age_years has the value 999 in 3 rows, far from the rest. If it means a missing value, read the file again with na = c("", "NA", "-", 999).
head(d)
#>     ID   Group    Sex Age_years BMI_kg_m2 Systolic_pressure_before_mmHg
#> 1 P001 control   male        57      25.1                           160
#> 2 P002 control   male        60      33.6                           153
#> 3 P003 control female        56      29.0                           165
#> 4 P004 control female        55      32.3                           135
#> 5 P005 control   male        42      28.9                           144
#> 6 P006 control female        56      30.5                           162
#>   Systolic_pressure_mmHg Physical_activity
#> 1                    160              high
#> 2                    155               low
#> 3                    168               low
#> 4                    135          moderate
#> 5                    130               low
#> 6                    155          moderate

# The original names as labels in sentences and tables
old <- options(writR.labels = var_labels(d))
results_text(two_sample(d, Group, Systolic_pressure_mmHg))
#> Systolic pressure (mmHg) was significantly higher in control (M =
#> 148.6, SD = 17.1) than in exercise (M = 141.2, SD = 13.6), t(116) =
#> 2.58, p = .011, g = 0.47, 95% CI [0.11, 0.83].
options(old)
```
