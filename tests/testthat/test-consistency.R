# Behaviour that every function shares: how columns are named, how arguments
# are checked, what each kind of result answers to, and the edge cases.

test_that("every function reads a column held in a variable and character.only", {
  cl <- clinic
  gx <- "arm"
  gy <- "bmi"
  ga <- "age"
  ref <- function(e) suppressMessages(lablr(e)$full)
  expect_identical(ref(two_sample(cl, gx, gy)), ref(two_sample(cl, arm, bmi)))
  expect_identical(ref(linear_reg(cl, ga, gy, character.only = TRUE)), ref(linear_reg(cl, age, bmi)))
  expect_no_warning(nrow(corr_matrix(cl, c(ga, gy), character.only = TRUE)))
  expect_no_warning(desc_table(cl, c(ga, gy), gx, character.only = TRUE))
  expect_identical(test_many(cl, gx, c(ga, gy), character.only = TRUE)$p.value,
                   test_many(cl, arm, c(age, bmi))$p.value)
  expect_identical(dim(table_one(cl, gx, c(ga, gy), character.only = TRUE)),
                   dim(table_one(cl, arm, c(age, bmi))))
})

test_that("arguments are checked the same way everywhere", {
  cl <- clinic
  for (f in list(quote(two_sample(cl, arm, bmi, nboot = 1)), quote(one_sample(cl, bmi, nboot = 1)),
                 quote(k_sample(cl, activity, bmi, nboot = 1)), quote(corr_test(cl, age, bmi, nboot = 1))))
    expect_error(eval(f), "`nboot` must be a single finite number in [10, Inf]", fixed = TRUE)
  # Misspelled arguments are reported by the function that was called.
  expect_warning(test_many(cl, arm, c(age, bmi), conf.levl = 0.9), "`test_many()` ignored", fixed = TRUE)
  expect_warning(table_one(cl, arm, c(age, bmi), conf.levl = 0.9), "`table_one()` ignored", fixed = TRUE)
  expect_warning(autest(cl, arm, bmi, conf.levl = 0.9), "`autest()` ignored", fixed = TRUE)
  expect_error(test_many(cl, arm, bmi, paired = "yes"), "`paired` must be TRUE or FALSE")
  expect_error(test_many(cl, arm, bmi, conf.level = 2), "`conf.level` must be")
  # Full names of the test families are accepted by the tables too.
  expect_no_error(table_one(cl, arm, c(age, bmi), type = "nonparametric"))
  expect_no_error(desc_table(cl, c(age, bmi), arm, type = "nonparametric"))
})

test_that("a response with a single value is reported, not tested", {
  cl <- clinic
  cl$const <- 5
  for (f in list(quote(two_sample(cl, arm, const)), quote(one_sample(cl, const)),
                 quote(k_sample(cl, activity, const)), quote(linear_reg(cl, age, const))))
    expect_error(eval(f), "The response \"const\" has a single value", fixed = TRUE)
  expect_error(corr_test(cl, age, const), "The variable \"const\" has a single value", fixed = TRUE)
  expect_message(tm <- test_many(cl, arm, c(bmi, const)), "it has a single value")
  expect_identical(tm$variable, "bmi")
  expect_match(methods_text(tm)$text, "const was not compared because it had a single value.",
               fixed = TRUE)
  expect_match(methods_text(tm, lang = "es")$text,
               "const no se comparó porque tenía un solo valor.", fixed = TRUE)
})

test_that("numbers stored as text are left out of test_many() with the reason", {
  cl <- clinic
  cl$bmi_txt <- as.character(cl$bmi)
  expect_message(tm <- test_many(cl, arm, c(age, bmi_txt)), "numbers stored as text")
  expect_identical(tm$variable, "age")
  expect_match(methods_text(tm)$text, "bmi_txt was not compared because it held numbers stored as text.",
               fixed = TRUE)
})

test_that("an effect size at its bound has no interval, for every test", {
  set.seed(1)
  x <- rnorm(30)
  d <- data.frame(x = x, y = 2 * x + 1, g = gl(2, 15))
  d$sep <- ifelse(d$g == "1", 1:15, 101:115)
  for (r in list(suppressMessages(corr_test(d, x, y, type = "p")),
                 suppressMessages(corr_test(d, x, y, type = "np")),
                 suppressMessages(corr_test(d, x, y, type = "np", rank.method = "kendall")),
                 suppressMessages(two_sample(d, g, sep, type = "np")))) {
    expect_true(is.na(r$conf.low) && is.na(r$conf.high))
    expect_match(lablr(r)$ci, "^95% CI not estimable$")
  }
  expect_message(corr_test(d, x, y, type = "p"), "is at its bound")
})

test_that("tables of tests answer to the same methods as single results", {
  cl <- clinic
  cl$bmi[c(1, 5, 9)] <- NA
  tm <- test_many(cl, arm, c(age, bmi))
  t1 <- table_one(cl, arm, c(age, bmi))
  ck <- check_assumptions(tm)
  expect_s3_class(ck, "writR_checks")
  expect_setequal(unique(ck$variable), c("age", "bmi"))
  expect_identical(nrow(check_assumptions(t1)), nrow(ck))
  expect_error(plot(tm), "plot() draws one test at a time", fixed = TRUE)
  expect_error(plot(t1), "plot() draws one test at a time", fixed = TRUE)
  pw <- pairs_two_sample(cl, activity, bmi)
  expect_error(plot(pw), "plot() draws one test at a time", fixed = TRUE)
  expect_error(check_assumptions(pw), "Pairwise comparisons keep no checks")
  expect_identical(report_table(t1), t1)
  expect_error(report_table(t1, lang = "es"), "table_one(..., lang = \"es\")", fixed = TRUE)
  dt <- desc_table(cl, c(age, bmi), arm)
  expect_error(results_text(dt), "A descriptive table has no tests")
  expect_error(report_table(dt), "A descriptive table has no tests")
  # Missing values are reported by every kind of result.
  expect_match(methods_text(pw)$text, "Rows with missing values were left out of the analysis (n = 3).",
               fixed = TRUE)
  expect_match(paste(capture.output(print(pw)), collapse = "\n"), "3 rows with missing values left out")
  expect_match(methods_text(tm)$text,
               "Rows with missing values were left out variable by variable (bmi: 3).", fixed = TRUE)
  expect_match(methods_text(tm, lang = "es")$text,
               "Se excluyeron las filas con valores perdidos en cada variable (bmi: 3).", fixed = TRUE)
  expect_match(methods_text(pairwise_test(cl, activity, bmi))$text, "(n = 3)", fixed = TRUE)
})

test_that("Spanish output has no English words left", {
  cmp <- compare_models(linear_reg(clinic, age, bmi), linear_reg(clinic, c(age, sex), bmi))
  expect_match(results_text(cmp, lang = "es"), "Modelo 2", fixed = TRUE)
  expect_no_match(results_text(cmp, lang = "es"), "Model ", fixed = TRUE)
  expect_identical(report_table(cmp, lang = "es")$Modelo, c("Modelo 1", "Modelo 2"))
  # Names given by the user are kept as they are.
  named <- results_text(compare_models(a = linear_reg(clinic, age, bmi),
                                       b = linear_reg(clinic, c(age, sex), bmi)), lang = "es")
  expect_false(any(grepl("Modelo [0-9]", named)))
  ap <- aov_pairs(aov_r(stroop, score, between = gender, within = time, rowid = subject), time)
  rt <- report_table(ap, lang = "es")
  expect_false("Effect size" %in% names(rt))
  expect_match(rt[["Tamaño del efecto"]][1L], "^MD = ")
  expect_identical(unique(desc_table(clinic, c(age, bmi), lang = "es")$group), "Total")
  expect_match(desc_table(clinic, bmi, lang = "es", type = "p")$text, "DE")
})
