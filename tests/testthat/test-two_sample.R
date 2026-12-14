test_that("Student, Welch and paired t-tests agree with t.test", {
  oj <- ToothGrowth$len[ToothGrowth$supp == "OJ"]
  vc <- ToothGrowth$len[ToothGrowth$supp == "VC"]
  w <- two_sample(ToothGrowth, supp, len, type = "p")
  expect_equal(w$p.value, t.test(oj, vc)$p.value)
  expect_equal(w$df, unname(t.test(oj, vc)$parameter))
  s <- two_sample(ToothGrowth, supp, len, type = "p", var.equal = TRUE)
  expect_equal(s$statistic, unname(t.test(oj, vc, var.equal = TRUE)$statistic))
  expect_match(s$method, "Two Sample t-test")
  g <- effectsize::hedges_g(oj, vc, verbose = FALSE)
  expect_equal(s$estimate, g$Hedges_g)

  d <- st2()
  pre <- d$score[d$time == "pre"][order(d$subject[d$time == "pre"])]
  mid <- d$score[d$time == "mid"][order(d$subject[d$time == "mid"])]
  p <- two_sample(d, time, score, rowid = subject, paired = TRUE, type = "p")
  expect_equal(p$statistic, unname(t.test(pre, mid, paired = TRUE)$statistic))
  expect_equal(p$n_obs, 60)
})

test_that("Wilcoxon tests agree with wilcox.test", {
  oj <- ToothGrowth$len[ToothGrowth$supp == "OJ"]
  vc <- ToothGrowth$len[ToothGrowth$supp == "VC"]
  r <- two_sample(ToothGrowth, supp, len, type = "np")
  ref <- suppressWarnings(wilcox.test(oj, vc))
  expect_equal(r$statistic, unname(ref$statistic))
  expect_equal(r$p.value, ref$p.value)
  rb <- effectsize::rank_biserial(oj, vc, verbose = FALSE)
  expect_equal(r$estimate, rb$r_rank_biserial)
})

test_that("robust tests agree with WRS2", {
  r <- two_sample(ToothGrowth, supp, len, type = "r", nboot = 50)
  ref <- WRS2::yuen(len ~ supp, data = ToothGrowth)
  expect_equal(abs(r$statistic), ref$test)
  expect_equal(sign(r$statistic), sign(ref$diff))
  expect_equal(r$p.value, ref$p.value, tolerance = 1e-10)
  expect_equal(r$effectsize, "AKP robust d")
  set.seed(3)
  ak <- WRS2::akp.effect(len ~ supp, data = ToothGrowth, nboot = 50)
  set.seed(3)
  r2 <- two_sample(ToothGrowth, supp, len, type = "r", nboot = 50)
  expect_equal(r2$estimate, ak$AKPeffect)

  d <- st2()
  pr <- two_sample(d, time, score, rowid = subject, paired = TRUE, type = "r", nboot = 50)
  w <- reshape(d[c("subject", "time", "score")], idvar = "subject", timevar = "time",
               direction = "wide")
  ref <- WRS2::yuend(w$score.pre, w$score.mid)
  expect_equal(pr$statistic, unname(ref$test), tolerance = 1e-10)
  expect_equal(pr$p.value, ref$p.value, tolerance = 1e-10)
})

test_that("paired data are matched by subject, not by row order", {
  d <- st2()
  shuffled <- d[sample(nrow(d)), ]
  a <- two_sample(d, time, score, rowid = subject, paired = TRUE, type = "p")
  b <- two_sample(shuffled, time, score, rowid = subject, paired = TRUE, type = "p")
  expect_equal(a$statistic, b$statistic)
})

test_that("automatic selection checks the paired differences", {
  res <- two_sample(st2(), time, score, rowid = subject, paired = TRUE)
  a <- attr(res, "assumptions")
  expect_equal(nrow(a), 1)
  expect_match(a$group, "difference")
  ind <- attr(two_sample(skewed(), g, y), "assumptions")
  expect_setequal(ind$check, c("normality", "variance"))
})

test_that("two_sample checks its arguments", {
  expect_error(two_sample(iris, Species, Sepal.Length), "k_sample")
  expect_error(two_sample(ToothGrowth, supp), "must both be given")
  expect_error(two_sample(ToothGrowth, supp, len, effsize.type = "x"), "effsize.type")
  expect_error(two_sample(ToothGrowth, supp, len, alternative = "bigger"), "alternative")
  expect_warning(two_sample(ToothGrowth, supp, len, pared = TRUE), "did you mean `paired`")
})
