csv <- system.file("extdata", "study.csv", package = "writR")
xlsx <- system.file("extdata", "study.xlsx", package = "writR")

test_that("the csv and the Excel copy of the example give the same data", {
  skip_if_not_installed("readxl")
  a <- read_data(csv, quiet = TRUE)
  b <- read_data(xlsx, quiet = TRUE)
  expect_identical(dim(a), c(120L, 8L))
  expect_equal(a, b)
  expect_true(is.numeric(a$BMI_kg_m2))
  expect_equal(attr(a$BMI_kg_m2, "label"), "BMI (kg/m2)")
  expect_true(is.na(a$BMI_kg_m2[33]))
  expect_true(all(is.na(a$Systolic_pressure_mmHg[c(15, 80)])))
})

test_that("the summary says what was changed and flags 999", {
  m <- paste(capture_messages(read_data(csv)), collapse = "")
  expect_match(m, "Read 120 rows and 8 columns")
  expect_match(m, "decimal comma in BMI_kg_m2")
  expect_match(m, "Systolic_pressure_mmHg \\(2 cells\\)")
  expect_match(m, "Age_years has the value 999 in 3 rows")
  expect_silent(read_data(csv, quiet = TRUE))
})

test_that("numeric codes in `na` become missing", {
  d <- read_data(csv, na = c("", "-", 999), quiet = TRUE)
  expect_equal(sum(is.na(d$Age_years)), 3L)
  expect_lt(max(d$Age_years, na.rm = TRUE), 100)
  m <- paste(capture_messages(read_data(csv, na = c("", "-", 999))), collapse = "")
  expect_match(m, "Treated the codes 999 as missing in Age_years \\(3\\)")
  expect_no_match(m, "has the value 999")
})

test_that("separators, decimal marks and encodings are read", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("Grupo,Edad (años),Peso", "a,20,70.5", "b,31,80.25"), f, useBytes = FALSE)
  d <- read_data(f, quiet = TRUE)
  expect_named(d, c("Grupo", "Edad_anos", "Peso"))
  expect_equal(d$Peso, c(70.5, 80.25))
  expect_equal(attr(d$Edad_anos, "label"), "Edad (años)")

  t <- tempfile(fileext = ".txt")
  writeLines(c("g\tv", "a\t1,5", "b\t2"), t)
  expect_equal(read_data(t, quiet = TRUE)$v, c(1.5, 2))

  l <- tempfile(fileext = ".csv")
  con <- file(l, "wb")
  writeBin(iconv("Sexo;Presión\nmujer;120\nvarón;130\n", "UTF-8", "latin1", toRaw = TRUE)[[1]], con)
  close(con)
  d <- read_data(l, quiet = TRUE)
  expect_named(d, c("Sexo", "Presion"))
  expect_equal(d$Sexo, c("mujer", "varón"))
  expect_equal(as.numeric(d$Presion), c(120, 130))
  expect_equal(attr(d$Presion, "label"), "Presi\u00f3n")

  k <- tempfile(fileext = ".csv")
  writeLines(c("a;b", "1;x", "2;y"), k)
  d <- read_data(k, clean_names = FALSE, quiet = TRUE)
  expect_equal(d$a, c(1, 2))
  expect_type(d$b, "character")
})

test_that("SPSS value labels become factors", {
  skip_if_not_installed("haven")
  f <- tempfile(fileext = ".sav")
  x <- data.frame(g = haven::labelled(c(1, 2, 1), c(control = 1, exercise = 2)), v = c(1.5, 2, 3))
  attr(x$v, "label") <- "Value (units)"
  haven::write_sav(x, f)
  d <- read_data(f, quiet = TRUE)
  expect_s3_class(d$g, "factor")
  expect_equal(levels(d$g), c("control", "exercise"))
  expect_equal(attr(d$v, "label"), "Value (units)")
})

test_that("mistakes give plain errors", {
  expect_error(read_data(), "path to a file, in quotes")
  expect_error(read_data(study.csv), "in quotes: read_data\\(\"study.csv\"\\)")
  expect_error(read_data("no_such_file.csv"), "no file \"no_such_file.csv\"")
  f <- tempfile(fileext = ".json")
  writeLines("{}", f)
  expect_error(read_data(f), "cannot read \".json\" files")
  expect_error(read_data(csv, quiet = NA), "quiet")
})

test_that("results use the original names as labels", {
  d <- read_data(csv, quiet = TRUE)
  old <- options(writR.labels = var_labels(d))
  on.exit(options(old))
  txt <- paste(results_text(two_sample(d, Group, Systolic_pressure_mmHg)), collapse = " ")
  expect_match(txt, "Systolic pressure (mmHg)", fixed = TRUE)
})

test_that("common slips get a hint", {
  d <- read_data(csv, quiet = TRUE)
  expect_error(two_sample(d, Systolic_pressure_mmHg, Group), "look swapped.*x = \"Group\"")
  expect_error(two_sample(d, Age_years, Physical_activity), "look swapped.*k_sample\\(data")
  expect_error(autest(d, Systolic_pressure_mmHg, Group), "look swapped")
  expect_error(two_sample(d, Systolic_pressure_mmHg ~ Group),
               "not a formula: write two_sample\\(data, x = Group, y = Systolic_pressure_mmHg\\)")
  expect_error(corr_test(d, BMI_kg_m2 ~ Age_years), "x = Age_years, y = BMI_kg_m2")
  expect_error(two_sample(d, Group), "column of groups")

  raw <- data.frame(g = rep(c("a", "b"), 5), v = c("1,5", "2", "3", "-", "4,2", "5", "6", "7", "8", "9"))
  expect_error(two_sample(raw, g, v), "numbers stored as text.*\"-\".*read_data\\(\\)")
  raw$v <- rep(c("x", "y"), 5)
  expect_error(two_sample(raw, g, v), "must be numeric, not character\\.$")

  r1 <- two_sample(d, d$Group, d$Systolic_pressure_mmHg)
  r2 <- two_sample(d, Group, Systolic_pressure_mmHg)
  r3 <- two_sample(d, d[["Group"]], d[["Systolic_pressure_mmHg"]])
  expect_identical(results_text(r1), results_text(r2))
  expect_identical(results_text(r3), results_text(r2))
  expect_identical(names(desc_table(d, c(d$Age_years, BMI_kg_m2), by = Group)),
                   names(desc_table(d, c(Age_years, BMI_kg_m2), by = Group)))
})

test_that("clean names are typeable and unique", {
  expect_identical(.clean_names(c("Peso (kg)", "% grasa", "1er test", "a b", "a_b", "", "Niño")),
                   c("Peso_kg", "pct_grasa", "x1er_test", "a_b", "a_b_1", "column", "Nino"))
})

test_that("identifiers are left out of tables that describe every column", {
  d <- read_data(csv, quiet = TRUE)
  dt <- desc_table(d, by = Group)
  expect_false("ID" %in% dt$variable)
  expect_output(print(dt), "Left out ID \\(a different value in each row\\)")
  expect_true("ID" %in% desc_table(d, c(ID, Sex))$variable)
  expect_false("ID" %in% table_one(d, Group)$Variable)
  num <- data.frame(id = 1:12, g = rep(c("a", "b"), 6), v = c(1:11, 30))
  expect_identical(attr(desc_table(num), "info")$vars, c("g", "v"))
})
