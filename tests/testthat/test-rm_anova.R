test_that("rm_anova reproduces the univariate repeated-measures ANOVA", {
  res <- rm_anova(stroop, time, score, rowid = subject, sphericity = "none")
  fit <- summary(aov(score ~ time + Error(subject / time), data = stroop))
  tab <- fit[["Error: subject:time"]][[1]]
  expect_equal(res$statistic, tab[["F value"]][1])
  expect_equal(c(res$df, res$df.error), tab$Df)
  expect_equal(res$p.value, tab[["Pr(>F)"]][1])
  expect_equal(attr(res, "info")$correction, "none")
})

test_that("sphericity corrections agree with afex", {
  skip_if_not_installed("afex")
  m <- afex::aov_ez("subject", "score", stroop, within = "time")
  an <- summary(m)
  gg <- rm_anova(stroop, time, score, rowid = subject, sphericity = "GG")
  hf <- rm_anova(stroop, time, score, rowid = subject, sphericity = "HF")
  expect_equal(attr(gg, "info")$epsilon[["GG"]], an$pval.adjustments[1, "GG eps"], ignore_attr = TRUE)
  expect_equal(gg$p.value, an$pval.adjustments[1, "Pr(>F[GG])"], ignore_attr = TRUE)
  expect_equal(hf$p.value, an$pval.adjustments[1, "Pr(>F[HF])"], ignore_attr = TRUE)
  expect_equal(attr(gg, "info")$mauchly["p.value"], an$sphericity.tests[1, "p-value"],
               ignore_attr = TRUE)
})

test_that("the automatic correction follows Mauchly's test", {
  res <- rm_anova(stroop, time, score, rowid = subject)
  info <- attr(res, "info")
  expect_true(info$mauchly["p.value"] <= 0.05)
  expect_equal(info$correction, if (info$epsilon["GG"] <= 0.75) "GG" else "HF",
               ignore_attr = TRUE)
  expect_equal(attr(res, "assumptions")$check, "sphericity")
  expect_equal(nrow(attr(rm_anova(stroop, time, score, rowid = subject, sphericity = "GG"),
                         "assumptions")), 0)
})

test_that("rm_anova checks its arguments", {
  # Without rowid, rows are matched by their order within each level
  s <- stroop[order(stroop$time, stroop$subject), ]
  expect_equal(rm_anova(s, time, score)$statistic,
               rm_anova(s, time, score, rowid = subject)$statistic)
  expect_error(rm_anova(stroop, time), "must both be given")
  expect_error(rm_anova(stroop, time, score, rowid = subject, sphericity = "yes"), "sphericity")
})

test_that("version 1 sphericity arguments still work, with a deprecation warning", {
  expect_warning(r <- rm_anova(stroop, time, score, rowid = subject, adjust = "GG"),
                 "deprecated")
  expect_equal(attr(r, "info")$correction, "GG")
  expect_warning(r <- rm_anova(stroop, time, score, rowid = subject, adjust = "huynh"),
                 "deprecated")
  expect_equal(attr(r, "info")$correction, "HF")
  expect_warning(k <- k_sample(stroop, time, score, rowid = subject, paired = TRUE,
                               type = "p", is_spherical = TRUE), "deprecated")
  expect_equal(attr(k, "info")$correction, "none")
  expect_warning(one_sample(ToothGrowth, len, markdown = TRUE), "lablr")
})
