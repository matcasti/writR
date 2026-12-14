test_that("style_p follows APA style", {
  expect_equal(style_p(0.0143), "= .014")
  expect_equal(style_p(0.00001), "< .001")
  expect_equal(style_p(0.9999), "> .999")
  expect_equal(style_p(0.5, relation = FALSE), ".500")
  expect_equal(style_p(c(0.2, NA)), c("= .200", NA))
  expect_equal(style_p(0.04321, digits = 2), "= .04")
  expect_error(style_p("a"), "numeric")
  expect_error(style_p(1.5), "between 0 and 1")
})

test_that("lablr writes plain and markdown labels", {
  res <- two_sample(ToothGrowth, supp, len, type = "p", var.equal = TRUE)
  lab <- lablr(res)
  expect_s3_class(lab, "writR_label")
  expect_equal(lab$stats, sprintf("t(58) = %.2f", res$statistic))
  expect_equal(lab$p, paste("p", style_p(res$p.value)))
  expect_match(lab$ci, "^95% CI \\[")
  expect_equal(lab$full, paste(lab$stats, lab$p, lab$es, lab$ci, sep = ", "))
  md <- lablr(res, markdown = TRUE)
  expect_match(md$stats, "^\\$t")
  expect_output(print(lab), "t\\(58\\)")
  expect_s3_class(as.data.frame(lab), "data.frame")
  expect_error(lablr(list(a = 1)), "writR result")
})

test_that("bounded effect sizes drop the leading zero and decimals follow df", {
  k <- k_sample(iris, Species, Sepal.Length, type = "p")
  lab <- lablr(k)
  expect_match(lab$es, "= \\.")
  expect_match(lab$stats, "F\\(2, \\d+\\.\\d{2}\\)")
})

test_that("the writR.ascii option gives symbols any device can draw", {
  k <- k_sample(iris, Species, Sepal.Length, type = "p")
  old <- options(writR.ascii = TRUE)
  on.exit(options(old))
  lab <- lablr(k)
  expect_true(all(!grepl("[^ -~]", unlist(lab))))
})

test_that("cent_disp writes centre and dispersion", {
  x <- iris$Sepal.Length
  expect_equal(cent_disp(x, type = "p", markdown = FALSE),
               sprintf("M = %.1f, SD = %.1f", mean(x), sd(x)))
  expect_equal(cent_disp(x, type = "np", markdown = FALSE),
               sprintf("Mdn = %.1f, IQR = %.1f", median(x), IQR(x)))
  expect_match(cent_disp(x, type = "p"), "^\\*M\\*")
  expect_equal(cent_disp(x, str.a = "{mean} ({sd})", k = 2),
               sprintf("%.2f (%.2f)", mean(x), sd(x)))
  expect_match(cent_disp(x, type = "r", markdown = FALSE), "^M_tr")
  expect_error(cent_disp("a"), "numeric")
  expect_error(cent_disp(x, str.a = "{no_such_function}"), "no_such_function")
})
