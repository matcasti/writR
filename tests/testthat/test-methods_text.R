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
