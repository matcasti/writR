test_that("results_text writes the sentence of a paper for each kind of result", {
  r <- two_sample(clinic, arm, sbp_post)
  rt <- results_text(r)
  expect_s3_class(rt, "writR_text")
  expect_identical(
    as.character(rt),
    paste("sbp_post was significantly higher in control (M = 148.6, SD = 17.0) than in",
          "exercise (M = 141.0, SD = 13.6), t(118) = 2.70, p = .008, g = 0.49,",
          "95% CI [0.13, 0.85]."))
  expect_output(print(rt), "significantly higher")
  expect_identical(format(rt), as.character(rt))
  expect_match(results_text(one_sample(ToothGrowth, len, test.value = 20)),
               "did not differ significantly from 20")
  expect_match(results_text(k_sample(clinic, activity, steps)),
               "differed significantly across the levels of activity \\(low: Mdn = ")
  expect_match(results_text(corr_test(clinic, sbp_pre, sbp_post)),
               "were significantly positively correlated")
  expect_match(results_text(contingency(clinic, sex, arm)), "was not significantly associated")
  expect_match(results_text(equivalence_test(ToothGrowth, supp, len, bounds = 3)),
               "^Equivalence was not shown")
  expect_match(results_text(pairwise_test(clinic, activity, steps)),
               "between low and moderate \\(p = \\.006\\)", all = FALSE)
})

test_that("results_text covers tables of results, lists and table_one", {
  a <- results_text(aov_r(stroop, score, between = gender, within = time, rowid = subject))
  expect_length(a, 3L)
  expect_match(a[3], "interaction")
  expect_match(results_text(corr_matrix(mtcars, c(mpg, wt, hp))),
               "^Of the 3 pairs of variables, 3 were significantly correlated")
  tm <- results_text(test_many(clinic, arm, c(age, sbp_post), p.adjust.method = "holm"))
  expect_match(tm[2], "Holm-adjusted p = ")
  expect_length(results_text(table_one(clinic, arm, c(age, sex))), 2L)
  expect_length(results_text(list(two_sample(clinic, arm, age),
                                  two_sample(clinic, arm, bmi))), 2L)
  expect_error(results_text(report_table(two_sample(clinic, arm, age))), "no tests attached")
  expect_error(results_text(1:3), "writR result")
})

test_that("labels replace variable names, given or set once as an option", {
  r <- two_sample(clinic, arm, sbp_post)
  expect_match(results_text(r, labels = c(sbp_post = "systolic pressure")),
               "^Systolic pressure was significantly higher")
  old <- options(writR.labels = c(sbp_post = "systolic pressure"))
  on.exit(options(old))
  expect_match(results_text(r), "^Systolic pressure was")
  expect_match(results_text(r, alpha = 0.001), "was not significantly higher|did not differ")
  expect_match(results_text(r, markdown = TRUE), "\\*p\\* = \\.008")
  expect_match(results_text(r, digits = 2), "M = 148\\.6\\d")
})

test_that("methods_text joins several analyses in one paragraph", {
  m <- methods_text(list(two_sample(clinic, arm, sbp_post),
                         two_sample(clinic, arm, age),
                         corr_test(clinic, sbp_pre, sbp_post)))
  expect_s3_class(m, "writR_methods")
  sentences <- regmatches(m$text, gregexpr("[^.!?]+(?:\\.(?=\\d)[^.!?]*)*[.!?]", m$text,
                                           perl = TRUE))[[1]]
  expect_false(anyDuplicated(trimws(sentences)) > 0)
  expect_identical(m$references, sort(unique(m$references)))
  expect_match(m$text, "writR package \\(version")
  expect_false(grepl("the Dunn's", methods_text(pairwise_test(clinic, activity, steps))$text))
  expect_match(methods_text(two_sample(clinic, arm, sbp_post))$text, "the two-sample t-test")
})

test_that("the direction follows the effect size when the medians tie (#5)", {
  d <- data.frame(g = rep(c("A", "B"), each = 200),
                  y = c(rep(c(8, 12, 14), c(60, 110, 30)),
                        rep(c(10, 12, 16), c(30, 110, 60))))
  res <- two_sample(d, g, y, type = "np")
  expect_lt(res$estimate, 0)
  expect_match(format(results_text(res)), "higher in B")
  d$id <- rep(1:200, 2)
  pr <- two_sample(d, g, y, rowid = id, paired = TRUE, type = "np")
  expect_match(format(results_text(pr)), if (pr$estimate < 0) "increased" else "decreased")
})
