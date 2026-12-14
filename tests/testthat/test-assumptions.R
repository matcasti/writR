test_that("is_normal follows the Shapiro-Wilk test and its limits", {
  set.seed(4)
  expect_true(is_normal(rnorm(40)))
  expect_false(is_normal(rexp(200)))
  expect_false(is_normal(c(1, 2)))
  expect_true(is_normal(rnorm(6000)))
  expect_equal(is_normal(c(1, 2, NA, 4, 2.5, 3)), is_normal(c(1, 2, 4, 2.5, 3)))
})

test_that("is_var_equal uses the median-centred Levene test", {
  set.seed(5)
  y <- c(rnorm(30, sd = 1), rnorm(30, sd = 5))
  g <- gl(2, 30)
  expect_false(is_var_equal(y, g))
  expect_true(is_var_equal(c(rnorm(30), rnorm(30)), g))
  z <- abs(y - ave(y, g, FUN = median))
  ref <- anova(lm(z ~ g))
  v <- writR:::.variance_test(y, g)
  expect_equal(v$statistic, ref[["F value"]][1])
  expect_equal(v$p.value, ref[["Pr(>F)"]][1])
  b <- writR:::.variance_test(y, g, test = "bartlett")
  expect_equal(b$p.value, bartlett.test(y, g)$p.value)
})

test_that("check_assumptions returns one row per check", {
  a <- check_assumptions(PlantGrowth, group, weight)
  expect_s3_class(a, "data.table")
  expect_equal(a$check, c(rep("normality", 3), "variance"))
  expect_named(a, c("check", "group", "test", "statistic", "p.value", "met", "note"))
  r <- check_assumptions(stroop, time, score, rowid = subject, paired = TRUE)
  expect_equal(tail(r$check, 1), "sphericity")
  expect_error(check_assumptions(PlantGrowth, group, weight, alpha = 2), "alpha")
})

test_that("sphericity statistics agree with mauchly.test and afex", {
  w <- reshape(stroop[c("subject", "time", "score")], idvar = "subject", timevar = "time",
               direction = "wide")
  m <- as.matrix(w[, -1])
  fit <- lm(m ~ 1)
  ref <- mauchly.test(fit, X = ~1)
  s <- writR:::.sphericity(m)
  expect_equal(s$W, unname(ref$statistic))
  expect_equal(s$p.value, ref$p.value)
  model <- afex::aov_ez("subject", "score", stroop, within = "time")
  an <- summary(model)
  expect_equal(s$gg, an$pval.adjustments[1, "GG eps"], ignore_attr = TRUE)
  expect_equal(s$hf, min(1, an$pval.adjustments[1, "HF eps"]), ignore_attr = TRUE)
  expect_equal(sphericity_check(model), if (s$gg <= 0.75) "GG" else "HF")
  expect_error(sphericity_check(fit), "afex")
  lifecycle::expect_deprecated(
    sp <- sphericity(SSD(fit), idata = data.frame(time = factor(1:3)), X = ~1))
  expect_true(is.list(sp))
})

test_that("old names still work with a deprecation warning", {
  lifecycle::expect_deprecated(is_var.equal(PlantGrowth$weight, PlantGrowth$group))
  lifecycle::expect_deprecated(style.p(0.01))
})
