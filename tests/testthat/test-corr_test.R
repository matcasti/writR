test_that("Pearson's correlation agrees with cor.test", {
  res <- corr_test(mtcars, wt, mpg, type = "p")
  ref <- cor.test(mtcars$wt, mtcars$mpg)
  expect_equal(res$statistic, unname(ref$statistic))
  expect_equal(res$df, unname(ref$parameter))
  expect_equal(res$p.value, ref$p.value)
  expect_equal(c(res$estimate, res$conf.low, res$conf.high), c(unname(ref$estimate), ref$conf.int))
  expect_match(lablr(res)$full, "^t\\(30\\) = -9\\.56, p < \\.001, r = -\\.87")
  one <- corr_test(mtcars, wt, mpg, type = "p", alternative = "less")
  expect_equal(one$p.value, cor.test(mtcars$wt, mtcars$mpg, alternative = "less")$p.value)
  expect_equal(one$conf.low, res$conf.low)
})

test_that("rank correlations agree with cor.test, with Fisher z intervals", {
  s <- corr_test(mtcars, wt, mpg, type = "np")
  ref <- suppressWarnings(cor.test(mtcars$wt, mtcars$mpg, method = "spearman"))
  expect_equal(s$statistic, unname(ref$statistic))
  expect_equal(s$p.value, ref$p.value)
  r <- unname(ref$estimate)
  se <- sqrt((1 + r^2 / 2) / (32 - 3))
  expect_equal(c(s$conf.low, s$conf.high), tanh(atanh(r) + c(-1, 1) * qnorm(0.975) * se))
  k <- corr_test(mtcars, wt, mpg, type = "np", rank.method = "kendall")
  ref <- suppressWarnings(cor.test(mtcars$wt, mtcars$mpg, method = "kendall"))
  expect_equal(k$estimate, unname(ref$estimate))
  expect_match(k$method, "normal approximation")
  expect_match(lablr(k)$stats, "^z = ")
  small <- data.frame(a = c(1, 2, 3, 4, 5, 6, 7, 8), b = c(2, 1, 4, 3, 6, 5, 8, 7))
  ex <- corr_test(small, a, b, type = "np", rank.method = "kendall")
  expect_match(ex$method, "exact")
  expect_equal(ex$p.value, cor.test(small$a, small$b, method = "kendall")$p.value)
})

test_that("the percentage bend correlation agrees with WRS2", {
  set.seed(1)
  res <- corr_test(mtcars, hp, qsec, type = "r", nboot = 50)
  ref <- WRS2::pbcor(mtcars$hp, mtcars$qsec)
  expect_equal(res$estimate, ref$cor)
  expect_equal(res$statistic, ref$test, tolerance = 1e-6)
  expect_equal(res$p.value, ref$p.value, tolerance = 1e-6)
  expect_true(res$conf.low < res$estimate && res$estimate < res$conf.high)
})

test_that("automatic selection checks the normality of both variables", {
  res <- corr_test(mtcars, wt, mpg)
  a <- attr(res, "assumptions")
  expect_equal(a$group, c("wt", "mpg"))
  sk <- simulate_correlation(60, rho = 0.6, distribution = "skewed", seed = 1)
  expect_match(corr_test(sk, x, y)$method, "Spearman")
  expect_match(methods_text(res)$text, "each variable")
})

test_that("corr_test checks its arguments", {
  expect_error(corr_test(mtcars, wt), "must both be given")
  expect_error(corr_test(iris, Species, Sepal.Length), "must be numeric")
  expect_error(corr_test(mtcars, wt, mpg, rank.method = "pearson"), "rank.method")
  expect_error(corr_test(data.frame(a = 1:3, b = 3:1), a, b), "3 rows with both values")
  expect_error(corr_test(data.frame(a = rep(1, 5), b = 1:5), a, b), "single value")
  expect_warning(corr_test(mtcars, wt, mpg, level = 0.9), "level")
})

test_that("corr_matrix covers every pair with one kind of coefficient", {
  cm <- corr_matrix(mtcars, c("mpg", "wt", "hp"), type = "p", p.adjust.method = "bonferroni")
  expect_s3_class(cm, "writR_corr")
  expect_equal(nrow(cm), 3)
  expect_equal(cm$estimate[1], cor(mtcars$mpg, mtcars$wt))
  expect_equal(cm$p.adjusted, pmin(1, 3 * cm$p.value))
  expect_output(print(cm), "mpg")
  expect_s3_class(plot(cm), "ggplot")
  expect_match(methods_text(cm)$text, "Bonferroni")
  auto <- corr_matrix(mtcars[c("mpg", "wt", "hp")])
  expect_true(all(auto$method == auto$method[1]))
  expect_error(corr_matrix(mtcars, "mpg"), "two or more")
})

test_that("corr_matrix uses pairwise deletion with missing values", {
  d <- mtcars[c("mpg", "wt", "hp")]
  d$mpg[c(2, 5)] <- NA
  d$hp[7] <- NA
  for (type in c("auto", "p", "np", "r")) {
    cm <- expect_no_warning(corr_matrix(d, type = type))
    expect_equal(nrow(cm), 3L)
    expect_equal(cm$n_obs, c(30L, 29L, 31L))
    expect_true(all(is.finite(cm$estimate)))
  }
  expect_equal(corr_matrix(d, type = "p")$estimate[1L],
               stats::cor(d$mpg, d$wt, use = "complete.obs"))
})

test_that("corr_matrix leaves out pairs without a correlation and says which", {
  d <- mtcars[c("mpg", "wt", "hp")]
  d$z <- c(1, 2, 3, rep(NA, 29))
  d$k <- 5
  expect_warning(cm <- corr_matrix(d, type = "p"), "7 pairs were left out")
  expect_equal(nrow(cm), 3L)
  expect_false(any(c("z", "k") %in% c(cm$x, cm$y)))
  expect_match(attr(cm, "info")$skipped[1L], "mpg and z \\(3 complete rows\\)")
  expect_true(any(grepl("k has a single value", attr(cm, "info")$skipped)))
  expect_s3_class(plot(cm), "ggplot")
  expect_type(results_text(cm), "character")
  d$z <- NA_real_
  expect_warning(corr_matrix(d), "left out")
  expect_error(corr_matrix(data.frame(a = c(1, NA, 3), b = c(NA, 2, 3))),
               "No pair of variables has a correlation")
})

test_that("infinite values are named instead of failing obscurely", {
  d <- mtcars
  d$hp[c(3, 9)] <- Inf
  expect_error(corr_test(d, mpg, hp), "\"hp\" has infinite values .* rows 3, 9")
  expect_error(corr_matrix(d, c(mpg, hp)), "infinite values")
})
