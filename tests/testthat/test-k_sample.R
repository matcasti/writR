test_that("Fisher's and Welch's ANOVA agree with oneway.test and effectsize", {
  f <- k_sample(iris, Species, Sepal.Length, type = "p", var.equal = TRUE)
  ref <- oneway.test(Sepal.Length ~ Species, data = iris, var.equal = TRUE)
  expect_equal(f$statistic, unname(ref$statistic))
  expect_equal(c(f$df, f$df.error), unname(ref$parameter))
  expect_equal(f$p.value, ref$p.value)
  om <- effectsize::F_to_omega2(ref$statistic, ref$parameter[1], ref$parameter[2],
                                alternative = "two.sided")
  expect_equal(f$estimate, om$Omega2_partial)
  w <- k_sample(iris, Species, Sepal.Length, type = "p")
  expect_equal(w$df.error, unname(oneway.test(Sepal.Length ~ Species, iris)$parameter[2]))
  expect_match(w$method, "Welch")
  e <- k_sample(iris, Species, Sepal.Length, type = "p", effsize.type = "biased")
  expect_match(e$effectsize, "Eta")
})

test_that("Kruskal-Wallis and Friedman tests agree with stats", {
  k <- k_sample(iris, Species, Sepal.Length, type = "np")
  ref <- kruskal.test(Sepal.Length ~ Species, iris)
  expect_equal(k$statistic, unname(ref$statistic))
  expect_equal(k$p.value, ref$p.value)
  eps <- effectsize::rank_epsilon_squared(Sepal.Length ~ Species, data = iris,
                                          alternative = "two.sided", verbose = FALSE)
  expect_equal(k$estimate, eps$rank_epsilon_squared)

  fr <- k_sample(stroop, time, score, rowid = subject, paired = TRUE, type = "np")
  ref <- friedman.test(score ~ time | subject, stroop)
  expect_equal(fr$statistic, unname(ref$statistic))
  expect_equal(fr$p.value, ref$p.value)
  expect_equal(fr$effectsize, "Kendall's W")
  expect_equal(fr$n_obs, 60)
})

test_that("robust k-sample tests agree with WRS2", {
  r <- k_sample(iris, Species, Sepal.Length, type = "r", nboot = 20)
  ref <- WRS2::t1way(Sepal.Length ~ Species, iris)
  expect_equal(r$statistic, ref$test)
  expect_equal(r$p.value, ref$p.value)
  rm <- k_sample(stroop, time, score, rowid = subject, paired = TRUE, type = "r")
  ref <- WRS2::rmanova(stroop$score, stroop$time, stroop$subject)
  expect_equal(rm$statistic, ref$test)
  expect_equal(rm$p.value, ref$p.value)
})

test_that("repeated-measures ANOVA through k_sample equals rm_anova", {
  a <- k_sample(stroop, time, score, rowid = subject, paired = TRUE, type = "p")
  b <- rm_anova(stroop, time, score, rowid = subject)
  expect_equal(a$statistic, b$statistic)
  expect_equal(a$p.value, b$p.value)
  expect_equal(attr(a, "info")$correction, attr(b, "info")$correction)
})

test_that("k_sample checks its arguments", {
  expect_error(k_sample(iris, Species), "must both be given")
  expect_error(k_sample(iris, Species, Sepal.Length, sphericity = "x"), "sphericity")
  expect_error(k_sample(iris[iris$Species == "setosa", ], Species, Sepal.Length),
               "at least two levels")
  expect_warning(k_sample(iris, Species, Sepal.Length, nbot = 3), "did you mean `nboot`")
})
