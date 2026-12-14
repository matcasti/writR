test_that("aov_pairs compares the levels of a term within each level of another", {
  a <- aov_r(stroop, score, between = gender, within = time, rowid = subject)
  p <- aov_pairs(a, time, by = gender)
  expect_s3_class(p, "writR_pairwise")
  expect_equal(nrow(p), 6L)
  expect_identical(unique(p$by), c("gender = male", "gender = female"))
  # The male pre - mid difference is the difference of the cell means.
  m <- with(stroop[stroop$gender == "male", ], tapply(score, time, mean))
  expect_equal(p$estimate[1], unname(m["pre"] - m["mid"]))
  # Holm is applied within each level of gender.
  expect_equal(p$p.adjusted[4:6], p.adjust(p$p.value[4:6], "holm"))
  expect_true(all(p$conf.low < p$estimate & p$estimate < p$conf.high))
  expect_output(print(p), "within gender")
  expect_match(results_text(p), "^Post-hoc comparisons of time within each level of gender", all = FALSE)
  expect_match(methods_text(p, software = FALSE)$text, "estimated marginal means")
  expect_match(paste(methods_text(p)$references, collapse = " "), "Searle")
  r <- report_table(p)
  expect_identical(r$Effect[1], "pre vs mid (gender = male)")
  expect_match(r$`Effect size`[1], "^MD = ")
})

test_that("aov_pairs averages over the other factors without by", {
  tg <- transform(ToothGrowth, dose = factor(dose))
  b <- aov_r(tg, len, between = c(supp, dose))
  p <- aov_pairs(b, "dose")
  expect_false("by" %in% names(p))
  expect_equal(nrow(p), 3L)
  m <- tapply(tg$len, tg$dose, mean)
  expect_equal(p$estimate[1], unname(m["0.5"] - m["1"]))
  expect_equal(nrow(aov_pairs(b, c(supp, dose))), 15L)
  expect_identical(aov_pairs(b, dose, p.adjust.method = "none")$p.adjusted,
                   aov_pairs(b, dose)$p.value)
})

test_that("aov_pairs checks its arguments", {
  a <- aov_r(stroop, score, between = gender, within = time, rowid = subject)
  expect_error(aov_pairs(two_sample(clinic, arm, age), arm), "aov_r")
  expect_error(aov_pairs(a), "`term`")
  expect_error(aov_pairs(a, gendr), "not a factor of the model")
  expect_error(aov_pairs(a, time, by = time), "both")
  expect_error(aov_pairs(a, time, p.adjust.method = "x"), "p.adjust.method")
})
