test_that("methods_text writes a methods paragraph with references", {
  m <- methods_text(two_sample(stroop[stroop$time == "pre", ], gender, score))
  expect_s3_class(m, "writR_methods")
  expect_match(m$text, "Shapiro-Wilk")
  expect_match(m$text, "Levene")
  expect_match(m$text, "R \\(")
  expect_true(any(grepl("doi.org", m$references)))
  expect_output(print(m), "References")
  expect_false(grepl("R \\(", methods_text(two_sample(ToothGrowth, supp, len),
                                            software = FALSE)$text))
})

test_that("methods_text covers every kind of result", {
  expect_match(methods_text(k_sample(stroop, time, score, rowid = subject, paired = TRUE,
                                     type = "p"))$text, "Mauchly")
  expect_match(methods_text(contingency(approval, first, second, paired = TRUE))$text,
               "McNemar")
  expect_match(methods_text(aov_r(stroop, score, between = gender, within = time,
                                  rowid = subject))$text, "analysis of variance \\(ANOVA\\)")
  expect_match(methods_text(pairwise_test(iris, Species, Sepal.Length, type = "np"))$text,
               "Dunn")
  expect_match(methods_text(pairs_two_sample(iris, Species, Sepal.Length, type = "p"))$text,
               "Holm")
  expect_error(methods_text(1:3), "writR result")
})

test_that("references follow the checks that the text describes", {
  r <- two_sample(ToothGrowth, supp, len)
  mt <- methods_text(r)
  expect_false(grepl("Homogeneity", mt$text))
  expect_false(any(grepl("Brown", mt$references)))
  p <- two_sample(ToothGrowth[ToothGrowth$dose == 1, ], supp, len)
  expect_true(any(grepl("Brown", methods_text(p)$references)))
})

test_that("methods_text of a table uses the labels (#5)", {
  set.seed(1)
  d <- data.frame(g = rep(c("A", "B"), each = 50), y1 = rnorm(100), y2 = rnorm(100))
  old <- options(writR.labels = c(y1 = "Outcome one", y2 = "Outcome two", g = "Group"))
  on.exit(options(old))
  m <- methods_text(table_one(d, g, c(y1, y2)))$text
  expect_match(m, "levels of Group")
  expect_match(m, "Outcome one and Outcome two")
})

test_that("methods_text says when the tests were set, with plural agreement (#5)", {
  set.seed(1)
  d <- data.frame(g = rep(c("A", "B"), each = 50), y1 = rnorm(100))
  d$c1 <- factor(rep(c("x", "z"), 50))
  m <- methods_text(table_one(d, g, c(y1, c1), type = "np"))$text
  expect_match(m, "For each categorical variable, expected cell counts were checked")
  expect_match(m, "Rank-based tests were used for all numeric variables, as set before the analysis")
  expect_no_match(m, "counts was checked")
  l <- methods_text(list(contingency(clinic, sex, arm), contingency(clinic, smoker, arm)))$text
  expect_match(l, "expected cell counts were checked")
})

test_that("methods_text names the variables left out of test_many and table_one (#8)", {
  set.seed(2)
  d <- data.frame(g = rep(c("A", "B"), each = 60), y1 = c(rnorm(60), rnorm(60, 0.7)),
                  y2 = rnorm(120))
  d$z <- ifelse(d$g == "B", NA, d$y2)
  t1 <- suppressMessages(table_one(d, g, c(y1, z)))
  expect_match(methods_text(t1)$text,
               "z was not compared because it had no values in level B of g.", fixed = TRUE)
  d$w <- NA_real_
  d$k <- NA_real_
  tm <- suppressMessages(test_many(d, g, c(y1, z, w, k)))
  m <- methods_text(tm)$text
  expect_match(m, "z was not compared because it had no values in level B of g.", fixed = TRUE)
  expect_match(m, "w and k were not compared because they had no values.", fixed = TRUE)
  one <- suppressMessages(test_many(d, NULL, c(y1, w)))
  expect_match(methods_text(one)$text, "w was not tested because it had no values.", fixed = TRUE)
  expect_no_match(methods_text(test_many(d, g, c(y1, y2)))$text, "not compared")
  err <- writR:::.dropped_sentences(list(dropped = c(a = "boom."),
                                         dropped_why = list(a = list(error = "boom."))))
  expect_equal(err, "a could not be tested: boom.")
})
