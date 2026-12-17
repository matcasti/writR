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

test_that("a column name held in a variable is read as that column", {
  set.seed(1)
  d <- data.frame(a = rnorm(30), b = rnorm(30), g = rep(c("x", "y", "z"), 10))
  v <- "b"
  d2 <- d[d$g != "z", ]
  expect_identical(lablr(two_sample(d2, g, v))$full, lablr(two_sample(d2, g, b))$full)
  expect_identical(lablr(k_sample(d, g, v))$full, lablr(k_sample(d, g, b))$full)
  expect_identical(lablr(corr_test(d, a, v))$full, lablr(corr_test(d, a, b))$full)
  # Inside a loop or a wrapper.
  p <- vapply(c("a", "b"), function(w) corr_test(d, "a", w)$p.value, 0)
  expect_equal(unname(p[2L]), corr_test(d, a, b)$p.value)
  f <- function(col) two_sample(d2, g, col)
  expect_identical(lablr(f("b"))$full, lablr(two_sample(d2, g, b))$full)
  # A missing column still names the argument it came from.
  expect_error(corr_test(d, a, nope), "`y` names a column that is not in `data`: \"nope\"")
  w <- "nope"
  expect_error(corr_test(d, a, w), "`y` names a column that is not in `data`: \"nope\"")
})

test_that("a paired rank test with every difference the same way reports V and no interval", {
  set.seed(1)
  p <- data.frame(id = rep(1:20, 2),
                  dia = factor(rep(c("pre", "post"), each = 20), levels = c("pre", "post")),
                  y = c(rep(6.5, 20), 6.5 + c(rep(0, 3), runif(17, 1, 5))))
  expect_message(r <- two_sample(p, dia, y, rowid = id, paired = TRUE, type = "np"),
                 "confidence interval cannot be estimated")
  expect_true(is.na(r$conf.low) && is.na(r$conf.high))
  expect_identical(lablr(r)$stats, "V = 0")
  expect_identical(lablr(r)$ci, "95% CI not estimable")
  expect_identical(lablr(r, markdown = TRUE)$stats, "$V$ = 0")
  txt <- results_text(r)
  expect_match(txt, "V = 0, p < .001, r = -1.00, 95% CI not estimable.", fixed = TRUE)
  expect_match(txt, "All 17 subjects whose value changed increased; the other 3 did not change.",
               fixed = TRUE)
  txt_es <- results_text(r, lang = "es")
  expect_match(txt_es, "IC 95% no estimable", fixed = TRUE)
  expect_match(txt_es, "Los 17 sujetos cuyo valor cambió aumentaron; los otros 3 no cambiaron.",
               fixed = TRUE)
  # No ties: every subject moved the same way.
  q <- p
  q$y[21:23] <- 6.5 + 1:3 / 10
  expect_match(suppressMessages(results_text(two_sample(q, dia, y, rowid = id, paired = TRUE,
                                                        type = "np"))),
               "All 20 subjects increased.", fixed = TRUE)
  # Differences in both directions keep the usual interval and ln(V).
  q$y[21] <- 6
  r2 <- two_sample(q, dia, y, rowid = id, paired = TRUE, type = "np")
  expect_match(lablr(r2)$stats, "^ln\\(V\\) = ")
  expect_false(is.na(r2$conf.low))
  expect_no_match(results_text(r2), "subjects")
})
