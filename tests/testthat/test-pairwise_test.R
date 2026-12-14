test_that("Games-Howell agrees with PMCMRplus", {
  skip_if_not_installed("PMCMRplus")
  res <- pairwise_test(iris, Species, Sepal.Length, type = "p")
  ref <- PMCMRplus::gamesHowellTest(Sepal.Length ~ Species, iris)
  p <- ref$p.value
  expect_equal(res$p.adjusted, c(p[1, 1], p[2, 1], p[2, 2]), tolerance = 1e-6)
  expect_equal(res$method[1], "Games-Howell")
})

test_that("pooled-SD and paired t-tests agree with pairwise.t.test", {
  res <- pairwise_test(iris, Species, Sepal.Length, type = "p", var.equal = TRUE)
  ref <- pairwise.t.test(iris$Sepal.Length, iris$Species, p.adjust.method = "holm")$p.value
  expect_equal(res$p.adjusted, c(ref[1, 1], ref[2, 1], ref[2, 2]))
  pr <- pairwise_test(stroop, time, score, rowid = subject, paired = TRUE, type = "p",
                      p.adjust.method = "none")
  s <- stroop[order(stroop$subject), ]
  ref <- pairwise.t.test(s$score, s$time, paired = TRUE, p.adjust.method = "none")$p.value
  expect_equal(pr$p.value, c(ref[1, 1], ref[2, 1], ref[2, 2]))
})

test_that("Dunn and Durbin-Conover tests agree with PMCMRplus", {
  skip_if_not_installed("PMCMRplus")
  d <- pairwise_test(iris, Species, Sepal.Length, type = "np", p.adjust.method = "none")
  ref <- suppressWarnings(
    PMCMRplus::kwAllPairsDunnTest(Sepal.Length ~ Species, iris, p.adjust.method = "none"))
  expect_equal(d$p.value, c(ref$p.value[1, 1], ref$p.value[2, 1], ref$p.value[2, 2]),
               ignore_attr = TRUE)
  w <- reshape(stroop[c("subject", "time", "score")], idvar = "subject", timevar = "time",
               direction = "wide")
  m <- as.matrix(w[, -1])
  dc <- pairwise_test(stroop, time, score, rowid = subject, paired = TRUE, type = "np",
                      p.adjust.method = "none")
  ref <- PMCMRplus::durbinAllPairsTest(m, p.adjust.method = "none")
  expect_equal(dc$p.value, c(ref$p.value[1, 1], ref$p.value[2, 1], ref$p.value[2, 2]))
})

test_that("robust comparisons agree with WRS2", {
  r <- pairwise_test(iris, Species, Sepal.Length, type = "r", p.adjust.method = "none")
  ref <- WRS2::lincon(Sepal.Length ~ Species, iris)
  expect_equal(r$p.value, ref$comp[, "p.value"], ignore_attr = TRUE)
})

test_that("pairwise_test returns a tidy table", {
  res <- pairwise_test(iris, Species, Sepal.Length, type = "np")
  expect_s3_class(res, "writR_pairwise")
  expect_named(res, c("group1", "group2", "estimate", "statistic", "df", "p.value",
                      "method", "p.adjusted", "p.adjust.method"), ignore.order = TRUE)
  expect_equal(res$p.adjust.method[1], "holm")
  expect_output(print(res), "setosa")
  expect_error(pairwise_test(iris, Species, Sepal.Length, p.adjust.method = "x"),
               "p.adjust.method")
})

test_that("pairs_two_sample runs one two_sample per pair", {
  res <- pairs_two_sample(iris, Species, Sepal.Length, type = "p")
  expect_s3_class(res, "writR_pairs")
  expect_equal(nrow(res), 3)
  one <- two_sample(droplevels(iris[iris$Species != "virginica", ]), Species, Sepal.Length,
                    type = "p")
  expect_equal(res$statistic[1], one$statistic)
  expect_equal(res$p.adjusted, p.adjust(res$p.value, "holm"))
  expect_output(print(res), "versicolor")
})
