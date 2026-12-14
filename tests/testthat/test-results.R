test_that("errors name the argument and suggest the closest name", {
  expect_error(two_sample(clinic, arm, sbpost), "Did you mean \"sbp_post\"")
  expect_error(two_sample(clinic, arm, sbp_post, type = "pp"), "Did you mean \"p\"")
  expect_equal(two_sample(clinic, arm, sbp_post, type = "parametric")$method,
               two_sample(clinic, arm, sbp_post, type = "p")$method)
  expect_match(k_sample(iris, Species, Sepal.Length, type = "Nonparametric")$method, "Kruskal")
  expect_error(corr_test(mtcars, wt, mpg, rank.method = "kendal"), "Did you mean \"kendall\"")
})

test_that("every test returns the same result contract", {
  results <- list(
    one_sample(ToothGrowth, len, test.value = 20),
    two_sample(ToothGrowth, supp, len),
    k_sample(iris, Species, Sepal.Length),
    rm_anova(stroop, time, score, rowid = subject),
    contingency(mtcars, cyl),
    autest(PlantGrowth, group, weight)
  )
  fields <- c("y", "x", "statistic", "df", "df.error", "p.value", "method",
              "estimate", "conf.level", "conf.low", "conf.high", "effectsize", "n_obs")
  for (r in results) {
    expect_s3_class(r, "writR")
    expect_true(all(fields %in% names(r)))
    expect_s3_class(attr(r, "assumptions"), "data.table")
    expect_true(is.list(attr(r, "info")))
    expect_true(r$p.value >= 0 && r$p.value <= 1)
    expect_output(print(r), "p ")
    df <- as.data.frame(r)
    expect_equal(nrow(df), 1)
    expect_true(all(fields %in% names(df)))
    s <- summary(r)
    expect_s3_class(s, "summary.writR")
    expect_output(print(s), "Assumption")
  }
})

test_that("clean_data keeps complete subjects in paired designs", {
  d <- stroop[!(stroop$subject == "S01" & stroop$time == "mid"), ]
  out <- clean_data(d, time, score, subject, paired = TRUE)
  expect_false("S01" %in% out$rowid)
  expect_equal(nrow(out), 59 * 3)
  dup <- rbind(stroop, stroop[1, ])
  expect_error(clean_data(dup, time, score, subject, paired = TRUE), "more than one value")
  out2 <- clean_data(airquality, Month, Ozone)
  expect_false(anyNA(out2$Ozone))
  expect_s3_class(out2$Month, "factor")
})

test_that("autest picks the test from the data", {
  expect_match(autest(ToothGrowth, y = len)$method, "One Sample|Wilcoxon")
  expect_equal(attr(autest(ToothGrowth, supp, len), "info")$kind, "two")
  expect_equal(attr(autest(iris, Species, Sepal.Length), "info")$kind, "k")
  expect_equal(attr(autest(iris, y = Species), "info")$kind, "contingency")
})

test_that("rows or subjects left out for missing values are reported", {
  cl <- clinic
  cl$sbp_post[c(3, 50, 90)] <- NA
  r <- two_sample(cl, arm, sbp_post)
  expect_identical(attr(r, "info")$removed, list(n = 3L, unit = "rows"))
  expect_output(print(r), "n = 117 \\(3 rows with missing values left out\\)")
  expect_match(methods_text(r)$text, "Rows with missing values were left out of the analysis \\(n = 3\\)")
  expect_output(print(one_sample(cl, sbp_post, test.value = 140)), "3 rows")
  expect_output(print(corr_test(cl, sbp_pre, sbp_post)), "3 rows")
  expect_output(print(aov_r(cl, sbp_post, between = "arm")), "n = 117 \\(3 rows")
  cl$sex[5] <- NA
  expect_output(print(contingency(cl, sex, arm)), "1 row with missing values left out")
  st <- stroop
  st$score[1] <- NA
  p <- k_sample(st, time, score, rowid = subject, paired = TRUE)
  expect_output(print(p), "1 subject with missing values left out")
  expect_match(methods_text(p)$text, "One subject with missing values was left out")
  expect_false(grepl("left out", paste(capture.output(print(two_sample(clinic, arm, sbp_post))),
                                       collapse = " ")))
  expect_identical(attr(clean_data(cl, arm, sbp_post), "removed")$n, 3L)
})

test_that("assumption checks and summaries print rounded values", {
  ch <- check_assumptions(clinic, arm, sbp_post)
  expect_s3_class(ch, "writR_checks")
  expect_output(print(ch), "Shapiro-Wilk +0\\.973 +\\.214 yes")
  expect_output(print(ch), "All met")
  expect_output(print(check_assumptions(stroop, time, score, rowid = subject, paired = TRUE)),
                "Not met: sphericity")
  expect_output(print(summary(two_sample(clinic, arm, sbp_post))), "2\\.705")
  expect_output(print(pairwise_test(clinic, activity, steps)), "adjusted by the Holm method")
  expect_false(any(grepl(" df ", capture.output(print(pairwise_test(clinic, activity, steps))))))
})
