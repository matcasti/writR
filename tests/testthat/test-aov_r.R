test_that("between-subjects factorial ANOVA agrees with afex", {
  tg <- transform(ToothGrowth, id = seq_len(nrow(ToothGrowth)), dose = factor(dose))
  res <- aov_r(tg, len, between = c(supp, dose), rowid = id)
  m <- afex::aov_ez("id", "len", tg, between = c("supp", "dose"), type = 3)
  ref <- m$anova_table
  expect_s3_class(res, "writR_aov")
  expect_equal(res$x, trimws(rownames(ref)))
  expect_equal(res$statistic, ref$F)
  expect_equal(res$p.value, ref[["Pr(>F)"]])
  om <- effectsize::omega_squared(m, partial = TRUE, alternative = "two.sided", verbose = FALSE)
  expect_equal(res$estimate, om$Omega2_partial)
})

test_that("mixed ANOVA reports within and interaction terms", {
  res <- aov_r(stroop, score, between = gender, within = time, rowid = subject)
  expect_setequal(res$x, c("gender", "time", "gender:time"))
  a <- attr(res, "assumptions")
  expect_true(all(c("normality", "variance", "sphericity") %in% a$check))
  expect_s3_class(lablr(res), "data.table")
  expect_output(print(res), "gender:time")
})

test_that("aov_r checks its arguments", {
  expect_error(aov_r(stroop, score, rowid = subject), "between")
  expect_error(aov_r(stroop, score, between = gender, rowid = subject, ss_type = 4), "ss_type")
})
