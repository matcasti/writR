test_that("two one-sided tests agree with t.test", {
  oj <- ToothGrowth$len[ToothGrowth$supp == "OJ"]
  vc <- ToothGrowth$len[ToothGrowth$supp == "VC"]
  eq <- equivalence_test(ToothGrowth, supp, len, bounds = 3)
  p_low <- t.test(oj, vc, mu = -3, alternative = "greater")$p.value
  p_upp <- t.test(oj, vc, mu = 3, alternative = "less")$p.value
  expect_equal(eq$p.value, max(p_low, p_upp))
  expect_equal(c(eq$conf.low, eq$conf.high), t.test(oj, vc, conf.level = 0.9)$conf.int,
               ignore_attr = TRUE)
  expect_equal(eq$conf.level, 0.9)
  expect_false(attr(eq, "info")$equivalent)
  s <- equivalence_test(ToothGrowth, supp, len, bounds = c(-3, 8), var.equal = TRUE)
  expect_equal(s$p.value, max(t.test(oj, vc, mu = -3, alternative = "greater",
                                     var.equal = TRUE)$p.value,
                              t.test(oj, vc, mu = 8, alternative = "less",
                                     var.equal = TRUE)$p.value))
})

test_that("paired and one-sample designs and standardized bounds", {
  st <- stroop[stroop$time != "post", ]
  e <- equivalence_test(st, time, score, rowid = subject, paired = TRUE,
                        bounds = 0.5, bounds.type = "d")
  w <- reshape(st[c("subject", "time", "score")], idvar = "subject", timevar = "time",
               direction = "wide")
  dif <- w$score.pre - w$score.mid
  expect_equal(attr(e, "info")$bounds, c(-0.5, 0.5) * sd(dif))
  expect_equal(e$estimate, mean(dif))
  expect_equal(e$p.value, max(t.test(dif, mu = -0.5 * sd(dif), alternative = "greater")$p.value,
                              t.test(dif, mu = 0.5 * sd(dif), alternative = "less")$p.value))
  expect_true(attr(e, "info")$equivalent)
  expect_output(print(e), "Equivalent")
  o <- equivalence_test(ToothGrowth, y = len, bounds = c(15, 25))
  expect_equal(o$estimate, mean(ToothGrowth$len))
  expect_match(methods_text(o)$text, "two one-sided")
  expect_s3_class(plot(e), "ggplot")
})

test_that("equivalence_test checks its arguments", {
  expect_error(equivalence_test(ToothGrowth, supp, len), "bounds")
  expect_error(equivalence_test(ToothGrowth, supp, len, bounds = -1), "positive")
  expect_error(equivalence_test(ToothGrowth, supp, len, bounds = c(2, 1)), "lower bound")
  expect_error(equivalence_test(iris, Species, Sepal.Length, bounds = 1), "exactly two")
  expect_error(equivalence_test(ToothGrowth, supp, len, bounds = 1, alpha = 0.6), "alpha")
})
