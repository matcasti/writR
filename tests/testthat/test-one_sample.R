test_that("parametric one-sample test agrees with t.test and effectsize", {
  res <- one_sample(ToothGrowth, len, type = "p", test.value = 20)
  ref <- t.test(ToothGrowth$len, mu = 20)
  expect_s3_class(res, "writR")
  expect_equal(res$statistic, unname(ref$statistic))
  expect_equal(res$df, unname(ref$parameter))
  expect_equal(res$p.value, ref$p.value)
  g <- effectsize::hedges_g(ToothGrowth$len, mu = 20, verbose = FALSE)
  expect_equal(res$estimate, g$Hedges_g)
  expect_equal(c(res$conf.low, res$conf.high), c(g$CI_low, g$CI_high))
  expect_equal(res$effectsize, "Hedges' g")
  expect_equal(res$n_obs, 60)
  d <- one_sample(ToothGrowth, len, type = "p", test.value = 20, effsize.type = "biased")
  expect_equal(d$effectsize, "Cohen's d")
})

test_that("non-parametric one-sample test agrees with wilcox.test", {
  res <- one_sample(ToothGrowth, len, type = "np", test.value = 20)
  ref <- suppressWarnings(wilcox.test(ToothGrowth$len, mu = 20))
  expect_equal(res$statistic, unname(ref$statistic))
  expect_equal(res$p.value, ref$p.value)
  expect_equal(res$effectsize, "rank-biserial correlation")
  expect_match(lablr(res)$stats, "^ln\\(V\\) = ")
  expect_equal(lablr(res)$stats, sprintf("ln(V) = %.2f", log(unname(ref$statistic))))
})

test_that("robust one-sample test is the Tukey-McLaughlin trimmed t", {
  x <- c(2.1, 3.4, 1.9, 5.6, 2.2, 3.3, 9.8, 2.7, 3.1, 2.4, 2.9, 4.0)
  res <- one_sample(data.frame(x = x), x, type = "r", test.value = 2, nboot = 50)
  # Tukey and McLaughlin (1963): se = s_w / ((1 - 2 tr) sqrt(n)), df = n - 2g - 1
  g <- floor(0.2 * length(x))
  se <- WRS2::trimse(x, 0.2)
  t <- (mean(x, trim = 0.2) - 2) / se
  expect_equal(se, sqrt(WRS2::winvar(x, 0.2)) / (0.6 * sqrt(length(x))))
  expect_equal(res$statistic, t)
  expect_equal(res$df, length(x) - 2 * g - 1)
  expect_equal(res$p.value, 2 * pt(-abs(t), length(x) - 2 * g - 1))
  expect_equal(res$effectsize, "AKP robust d")
  expect_match(res$method, "trimmed mean")
})

test_that("one-sided alternatives give one-sided p values", {
  two <- one_sample(ToothGrowth, len, type = "r", test.value = 20, nboot = 20)
  less <- one_sample(ToothGrowth, len, type = "r", test.value = 20, nboot = 20,
                     alternative = "less")
  expect_equal(less$p.value, two$p.value / 2, tolerance = 1e-10)
  p <- one_sample(ToothGrowth, len, type = "p", test.value = 20, alternative = "greater")
  expect_equal(p$p.value, t.test(ToothGrowth$len, mu = 20, alternative = "greater")$p.value)
})

test_that("automatic selection follows the Shapiro-Wilk test", {
  set.seed(2)
  normal <- data.frame(v = rnorm(50))
  skew <- data.frame(v = rexp(50))
  expect_match(one_sample(normal, v)$method, "t-test")
  expect_match(one_sample(skew, v)$method, "Wilcoxon")
  a <- attr(one_sample(skew, v), "assumptions")
  expect_equal(a$check, "normality")
  expect_false(a$met)
  expect_equal(nrow(attr(one_sample(skew, v, type = "np"), "assumptions")), 0)
})

test_that("one_sample checks its arguments", {
  expect_error(one_sample(ToothGrowth, nope), "not in `data`")
  expect_error(one_sample(ToothGrowth, supp), "must be numeric")
  expect_error(one_sample(ToothGrowth, len, type = "x"), "`type`")
  expect_error(one_sample(ToothGrowth, len, conf.level = 2), "conf.level")
  expect_error(one_sample(data.frame(v = c(1, NA)), v), "two non-missing")
  expect_warning(one_sample(ToothGrowth, len, testvalue = 3), "did you mean `test.value`")
  expect_equal(one_sample(ToothGrowth, "len", character.only = TRUE)$y, "len")
})
