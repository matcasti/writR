test_that("goodness of fit agrees with chisq.test", {
  res <- contingency(mtcars, cyl)
  ref <- chisq.test(table(mtcars$cyl))
  expect_equal(res$statistic, unname(ref$statistic))
  expect_equal(res$p.value, ref$p.value)
  r2 <- contingency(mtcars, cyl, ratio = c(0.25, 0.25, 0.5))
  expect_equal(r2$p.value, chisq.test(table(mtcars$cyl), p = c(0.25, 0.25, 0.5))$p.value)
  expect_error(contingency(mtcars, cyl, ratio = c(0.5, 0.5)), "ratio")
})

test_that("independence uses chi-squared with large counts and Fisher with small ones", {
  big <- as.data.frame(UCBAdmissions)
  big <- big[rep(seq_len(nrow(big)), big$Freq), c("Admit", "Gender")]
  res <- contingency(big, Admit, Gender, type = "p")
  ref <- chisq.test(table(big$Admit, big$Gender))
  expect_equal(res$statistic, unname(ref$statistic))
  cv <- effectsize::cramers_v(table(big$Admit, big$Gender), alternative = "two.sided")
  expect_equal(res$estimate, cv$Cramers_v_adjusted)

  small <- data.frame(a = c("x", "x", "y", "y", "y", "x", "y"),
                      b = c("u", "v", "u", "u", "u", "v", "u"))
  f <- contingency(small, a, b)
  expect_match(f$method, "Fisher")
  expect_equal(f$p.value, fisher.test(table(small$a, small$b))$p.value)
  expect_false(attr(f, "assumptions")$met)
})

test_that("McNemar's test agrees with mcnemar.test", {
  res <- contingency(approval, first, second, paired = TRUE)
  ref <- mcnemar.test(table(approval$first, approval$second))
  expect_equal(res$statistic, unname(ref$statistic))
  expect_equal(res$p.value, ref$p.value)
  expect_equal(res$effectsize, "Cohen's g")
  expect_equal(res$n_obs, 1600)
})

test_that("contingency checks its arguments", {
  expect_error(contingency(mtcars), "`x` must be given")
  expect_error(contingency(mtcars, cyl, paired = TRUE), "needs both")
  expect_error(contingency(mtcars, cyl, type = "np"), "type")
})
