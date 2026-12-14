test_that("plots are ggplot objects for every kind of result", {
  objs <- list(
    one_sample(ToothGrowth, len, test.value = 20),
    two_sample(ToothGrowth, supp, len),
    two_sample(stroop[stroop$time != "post", ], time, score, rowid = subject, paired = TRUE),
    k_sample(iris, Species, Sepal.Length, type = "r", nboot = 10),
    contingency(mtcars, cyl),
    contingency(mtcars, am, vs),
    contingency(approval, first, second, paired = TRUE),
    aov_r(stroop, score, between = gender, within = time, rowid = subject),
    corr_test(mtcars, wt, mpg),
    corr_test(mtcars, wt, mpg, type = "np"),
    corr_matrix(mtcars, c("mpg", "wt", "hp")),
    equivalence_test(ToothGrowth, supp, len, bounds = 3),
    desc_table(clinic, c("age", "bmi"), by = "arm"),
    desc_table(clinic, c("age", "bmi"))
  )
  for (o in objs) {
    p <- plot(o)
    expect_s3_class(p, "ggplot")
    expect_silent(ggplot2::ggplot_build(p))
  }
  p <- plot(objs[[2]], title = "A", subtitle = "B")
  expect_equal(p$labels$title, "A")
})

test_that("theme and colours can be set by options", {
  expect_s3_class(theme_writr(), "theme")
  cols <- writr_colors()
  expect_true(all(c("main", "light", "accent", "groups1") %in% names(cols)))
  old <- options(writR.colors = list(main = "#000000"), writR.theme = ggplot2::theme_bw())
  on.exit(options(old))
  expect_equal(writr_colors()[["main"]], "#000000")
  p <- plot(two_sample(ToothGrowth, supp, len))
  expect_identical(p$theme, ggplot2::theme_bw())
})

test_that("plots use ASCII symbols on devices without Unicode text", {
  cm <- corr_matrix(mtcars, c("mpg", "wt", "hp"))
  op <- options(device = grDevices::pdf)
  on.exit(options(op), add = TRUE)
  if (names(grDevices::dev.cur()) == "null device") {
    expect_identical(plot(cm)$scales$get_scales("fill")$name, "rho")
  }
  options(device = function(...) NULL)
  if (names(grDevices::dev.cur()) == "null device") {
    expect_identical(plot(cm)$scales$get_scales("fill")$name, "ρ")
  }
})
