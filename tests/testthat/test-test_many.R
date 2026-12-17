test_that("test_many runs the right test for each variable", {
  tm <- test_many(clinic, x = "arm", vars = c("age", "sex", "steps"))
  expect_s3_class(tm, "writR_many")
  expect_equal(tm$variable, c("age", "sex", "steps"))
  expect_equal(tm$p.value[1], two_sample(clinic, arm, age)$p.value)
  expect_equal(tm$p.value[2], contingency(clinic, sex, arm)$p.value)
  expect_length(attr(tm, "results"), 3)
  expect_output(print(tm), "steps")
  h <- test_many(clinic, x = "arm", vars = c("age", "bmi"), p.adjust.method = "holm")
  expect_equal(h$p.adjusted, p.adjust(h$p.value, "holm"))
  expect_match(methods_text(h)$text, "Holm")
  one <- test_many(clinic, vars = c("age", "sex"), test.value = 60)
  expect_equal(one$p.value[1], one_sample(clinic, age, test.value = 60)$p.value)
})

test_that("table_one has a column per group and one test per variable", {
  t1 <- table_one(clinic, "arm", c("age", "sex", "activity"))
  expect_s3_class(t1, "writR_report")
  expect_true(all(c("control (n = 60)", "exercise (n = 60)", "Test", "p (Holm)", "Effect size") %in% names(t1)))
  expect_match(results_text(t1)[1L], "Holm-adjusted p")
  t0 <- table_one(clinic, "arm", c("age", "sex"), p.adjust.method = "none")
  expect_true("p" %in% names(t0))
  expect_false(any(grepl("adjusted", results_text(t0))))
  expect_equal(t1$Level[t1$Level != ""], c("female", "male", "low", "moderate", "high"))
  expect_equal(sum(t1$Test != ""), 3)
  expect_output(print(t1), "exercise")
  expect_match(methods_text(t1)$text, "Shapiro-Wilk")
  expect_error(table_one(clinic), "grouping column")
})

test_that("report_table formats every kind of result", {
  r <- report_table(two_sample(ToothGrowth, supp, len, type = "p"))
  expect_named(r, c("Effect", "Test", "Statistic", "p", "Effect size", "95% CI"))
  expect_equal(r$Effect, "len by supp")
  a <- report_table(aov_r(stroop, score, between = gender, within = time, rowid = subject))
  expect_equal(nrow(a), 3)
  l <- report_table(list(A = k_sample(iris, Species, Sepal.Length),
                         B = k_sample(iris, Species, Petal.Length)))
  expect_equal(l$Effect, c("A", "B"))
  p <- report_table(pairs_two_sample(iris, Species, Sepal.Length))
  expect_true("p (Holm)" %in% names(p))
  g <- report_table(pairwise_test(iris, Species, Sepal.Length, type = "p"))
  expect_true("p" %in% names(g))
  expect_match(report_table(corr_matrix(mtcars, c("mpg", "wt")))$Effect, "and")
  expect_match(report_table(two_sample(ToothGrowth, supp, len), markdown = TRUE)$Statistic, "\\$")
  expect_error(report_table(1:3), "writR result")
  expect_error(report_table(list(1)), "writR results only")
})

test_that("columns can be named with or without quotes", {
  q <- table_one(clinic, "arm", c("age", "sex", "bmi"))
  expect_identical(table_one(clinic, arm, c(age, sex, bmi)), q)
  v <- c("age", "sex", "bmi")
  expect_identical(table_one(clinic, arm, v), q)
  expect_identical(test_many(clinic, arm, age:bmi)$variable, c("age", "bmi"))
  expect_identical(attr(desc_table(clinic, c(age, bmi), by = arm), "info")$by, "arm")
  expect_setequal(unique(c(corr_matrix(mtcars, mpg:disp)$x, corr_matrix(mtcars, mpg:disp)$y)),
                  c("mpg", "cyl", "disp"))
  expect_error(table_one(clinic, armm), "Did you mean \"arm\"")
  expect_error(test_many(clinic, arm, 1:2), "must name columns")
  f <- function(g) nrow(table_one(clinic, g, "age"))
  expect_identical(f("arm"), 1L)
  expect_identical(table_one(clinic, arm, c(age, sex))$Test[1], "Two-sample t-test")
})

test_that("a subset of a test_many() table prints as a data.table (#5)", {
  set.seed(1)
  d <- data.frame(g = rep(c("A", "B"), each = 50), y1 = rnorm(100), y2 = rnorm(100))
  tm <- test_many(d, g, c(y1, y2))
  sub <- tm[, .(variable, p.value)]
  expect_output(print(sub), "variable")
  expect_error(results_text(sub), "lost its tests")
  expect_error(methods_text(sub), "lost its tests")
})

test_that("a variable with no values in a group is left out with a message (#5)", {
  set.seed(1)
  d <- data.frame(g = rep(c("A", "B"), each = 50), y1 = rnorm(100), y2 = rnorm(100))
  d$z <- ifelse(d$g == "B", NA, d$y2)
  expect_message(t1 <- table_one(d, g, c(y1, z)), "Left out `z`: it has no values in level B of `g`")
  expect_equal(t1$Variable, "y1")
  expect_message(tm <- test_many(d, g, c(y1, z)), "`z`")
  expect_equal(attr(tm, "info")$dropped[["z"]], "it has no values in level B of `g`")
  expect_output(print(tm), "Left out z")
  d$w <- NA_real_
  expect_error(test_many(d, g, w), "None of the variables could be tested: it has no values")
  expect_error(test_many(d, g, c(y1, y2), conf.level = 2), "conf.level")
})

test_that("consistent = TRUE uses one family of tests for the numeric variables (#5)", {
  mixed <- test_many(clinic, arm, c(age, bmi, steps))
  expect_true(length(unique(mixed$method)) > 1L)
  tm <- test_many(clinic, arm, c(age, sex, bmi, steps), consistent = TRUE)
  num <- tm$variable != "sex"
  expect_true(all(grepl("Wilcoxon", tm$method[num])))
  expect_equal(attr(tm, "info")$consistent$failed, "steps")
  age <- attr(tm, "results")$age
  expect_identical(attr(age, "info")$selection, "consistent")
  expect_true(nrow(attr(age, "assumptions")) > 0L)
  expect_output(print(age), "consistent = TRUE")
  m <- methods_text(tm)$text
  expect_match(m, "rank-based tests were used for all numeric variables")
  expect_match(m, "led away from the parametric test for steps")
  t1 <- table_one(clinic, arm, c(age, bmi, steps), consistent = TRUE)
  expect_true(all(grepl("^Mdn", t1[["control (n = 60)"]])))
  # No variable fails: parametric tests for all.
  p <- test_many(clinic, arm, c(age, bmi), consistent = TRUE)
  expect_equal(attr(p, "info")$consistent$type, "p")
  expect_match(methods_text(p)$text, "parametric tests were used for all of them")
  expect_error(test_many(clinic, arm, age, consistent = NA), "consistent")
})

test_that("table_one marks adjusted p values and can show the CI (#5)", {
  t1 <- table_one(clinic, arm, c(age, sex), p.adjust.method = "holm", ci = TRUE)
  expect_true(all(c("p (Holm)", "95% CI") %in% names(t1)))
  expect_false("p" %in% names(t1))
  expect_match(t1[["95% CI"]][1], "^\\[")
  expect_false("95% CI" %in% names(table_one(clinic, arm, age)))
  expect_true("90% CI" %in% names(table_one(clinic, arm, age, ci = TRUE, conf.level = 0.90)))
})

test_that("table_one keeps the variables it leaves out in its own info (#8)", {
  set.seed(1)
  d <- data.frame(g = rep(c("A", "B"), each = 50), y1 = rnorm(100), y2 = rnorm(100))
  d$z <- ifelse(d$g == "B", NA, d$y2)
  t1 <- suppressMessages(table_one(d, g, c(y1, z)))
  expect_equal(attr(t1, "info")$dropped, c(z = "it has no values in level B of `g`"))
  expect_equal(attr(t1, "info")$dropped, attr(attr(t1, "tests"), "info")$dropped)
  expect_length(attr(table_one(d, g, c(y1, y2)), "info")$dropped, 0L)
})

test_that("report_table heads the CI column with its level, as table_one does (#8)", {
  d <- clinic
  tm <- test_many(d, arm, c(age, bmi))
  expect_equal(names(report_table(tm))[6], "95% CI")
  expect_true("95% CI" %in% names(table_one(d, arm, c(age, bmi), ci = TRUE)))
  expect_equal(names(report_table(test_many(d, arm, c(age, bmi), conf.level = 0.9)))[6], "90% CI")
  cm <- corr_matrix(clinic, c(age, bmi, sbp_pre), conf.level = 0.9)
  expect_equal(names(report_table(cm))[6], "90% CI")
  expect_equal(names(report_table(cm, lang = "es"))[6], "IC 90%")
  expect_equal(names(report_table(corr_test(clinic, age, bmi)))[6], "95% CI")
  expect_equal(names(report_table(linear_reg(clinic, c(age, arm), sbp_post, conf.level = 0.9)))[6],
               "90% CI")
})
