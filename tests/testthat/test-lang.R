test_that("results_text and methods_text write Spanish", {
  res <- two_sample(clinic, arm, sbp_post)
  r <- format(results_text(res, lang = "es"))
  expect_match(r, "fue significativamente mayor en control")
  expect_match(r, "DE = ")
  expect_match(r, "IC 95%")
  m <- methods_text(res, lang = "es")$text
  expect_match(m, "La normalidad de cada grupo se evaluó con la prueba de Shapiro-Wilk")
  expect_match(m, "la prueba t de Student para dos muestras")
  expect_match(m, "Los análisis se realizaron en R")
  # The default stays English, and the option sets the language.
  expect_match(format(results_text(res)), "was significantly higher")
  old <- options(writR.lang = "es")
  on.exit(options(old))
  expect_match(format(results_text(res)), "significativamente")
  expect_match(format(results_text(res, lang = "en")), "significantly")
  expect_error(results_text(res, lang = "fr"), "lang")
})

test_that("every kind of result has Spanish text", {
  old <- options(writR.lang = "es")
  on.exit(options(old))
  a <- aov_r(stroop, score, between = gender, within = time, rowid = subject)
  objs <- list(
    one_sample(ToothGrowth, y = len, test.value = 20),
    two_sample(stroop[stroop$time != "post", ], time, score, rowid = subject, paired = TRUE),
    k_sample(clinic, activity, steps),
    k_sample(stroop, time, score, rowid = subject, paired = TRUE),
    corr_test(clinic, sbp_pre, sbp_post),
    contingency(clinic, sex, arm),
    contingency(clinic, activity),
    equivalence_test(ToothGrowth, supp, len, bounds = c(-3, 3)),
    a, aov_pairs(a, "time"),
    pairwise_test(iris, Species, Sepal.Length),
    pairs_two_sample(iris, Species, Sepal.Length),
    corr_matrix(mtcars, c(mpg, wt, hp)),
    test_many(clinic, arm, c(age, sex), p.adjust.method = "holm"),
    linear_reg(clinic, c(age, arm), sbp_post),
    compare_models(line = linear_reg(mtcars, hp, mpg),
                   quadratic = linear_reg(mtcars, hp, mpg, degree = 2),
                   exponential = nonlinear_reg(mtcars, hp, mpg, model = "exponential")),
    nonlinear_reg(mtcars, hp, mpg, model = "exponential"),
    mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject, random = "slope")
  )
  english <- "\\b(the|was|were|with|and|between|of)\\b"
  for (o in objs) {
    r <- format(results_text(o))
    m <- methods_text(o, software = FALSE)$text
    expect_no_match(r, english, perl = TRUE, info = class(o)[1])
    expect_no_match(m, english, perl = TRUE, info = class(o)[1])
  }
})

test_that("tables have Spanish headers", {
  t1 <- table_one(clinic, arm, c(age, sex), overall = TRUE, ci = TRUE, lang = "es")
  expect_true(all(c("Variable", "Nivel", "Total (n = 120)", "Prueba", "Estadístico",
                    "Tamaño del efecto", "IC 95%") %in% names(t1)))
  expect_match(methods_text(t1, lang = "es")$text, "^Para cada variable se evaluaron")
  r <- report_table(two_sample(clinic, arm, sbp_post), lang = "es")
  expect_named(r, c("Efecto", "Prueba", "Estadístico", "p", "Tamaño del efecto", "IC"))
  expect_equal(r$Effect, NULL)
  expect_match(r$Efecto, "según")
})

test_that("Spanish lists use 'e' before an i sound", {
  old <- options(writR.lang = "es")
  on.exit(options(old))
  expect_equal(.and(c("edad", "IMC")), "edad e IMC")
  expect_equal(.and(c("peso", "hierro")), "peso y hierro")
  expect_equal(.and(c("a", "b", "c")), "a, b y c")
})

test_that("markdown can use Unicode instead of LaTeX", {
  res <- two_sample(ToothGrowth, supp, len, type = "np")
  expect_match(lablr(res, markdown = TRUE)$full, "\\$\\\\ln\\(W\\)\\$")
  old <- options(writR.math = "unicode")
  on.exit(options(old))
  lab <- lablr(res, markdown = TRUE)$full
  expect_no_match(lab, "\\$")
  expect_match(lab, "ln(*W*)", fixed = TRUE)
  expect_match(lab, "*r* = ", fixed = TRUE)
  k <- lablr(k_sample(iris, Species, Sepal.Length, type = "np"), markdown = TRUE)$full
  expect_match(k, "*χ*²(2)", fixed = TRUE)
  expect_no_match(format(results_text(linear_reg(clinic, age, sbp_post), markdown = TRUE)), "\\$|\\^2\\^")
})
