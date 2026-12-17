test_that("write_report puts the analyses in a Markdown, HTML or Word document", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available(), "pandoc is not available")
  dir <- tempfile("report")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  objs <- list("Baseline" = table_one(clinic, arm, c(age, sex)),
               "Blood pressure" = two_sample(clinic, arm, sbp_post),
               desc_table(clinic, c(age, bmi), by = arm))
  md <- file.path(dir, "report.md")
  out <- do.call(write_report, c(objs, list(file = md, title = "Trial")))
  expect_true(file.exists(md))
  expect_identical(normalizePath(out), normalizePath(md))
  txt <- readLines(md, encoding = "UTF-8")
  expect_true(any(grepl("## Methods", txt)))
  expect_match(paste(txt, collapse = " "), "significantly higher in control")
  expect_true(any(grepl("**Table 1.** Baseline", txt, fixed = TRUE)))
  expect_true(any(grepl("**Table 3.** Descriptive statistics", txt, fixed = TRUE)))
  expect_true(any(grepl("Figure 1. Blood pressure", txt, fixed = TRUE)))
  expect_true(any(grepl("## References", txt)))
  expect_error(write_report(objs[[2]], file = md), "already exists")
  docx <- file.path(dir, "report.docx")
  write_report(objs[[2]], file = docx, figures = FALSE)
  expect_gt(file.size(docx), 0)
})

test_that("write_report checks its input before writing", {
  expect_error(write_report(file = "x.md"), "at least one analysis")
  expect_error(write_report(1, file = "x.md"), "writR result or table")
  expect_error(write_report(two_sample(clinic, arm, age), file = "x.pdf"), "\\.docx, \\.html or \\.md")
  expect_error(write_report(two_sample(clinic, arm, age)), "path of the document")
})

test_that("labels reach the methods, from the option or from write_report()", {
  old <- options(writR.labels = c(sbp_post = "systolic pressure", arm = "treatment arm"))
  on.exit(options(old))
  expect_match(methods_text(two_sample(clinic, arm, sbp_post))$text,
               "systolic pressure was compared across the levels of treatment arm")
  expect_match(methods_text(linear_reg(clinic, arm, sbp_post))$text, "The response systolic pressure")
  options(writR.labels = NULL)
  skip_if_not(rmarkdown::pandoc_available())
  f <- tempfile(fileext = ".md")
  write_report(two_sample(clinic, arm, sbp_post), file = f,
               labels = c(sbp_post = "systolic pressure"))
  expect_match(paste(readLines(f), collapse = " "), "response systolic pressure was compared")
  expect_null(getOption("writR.labels"))
})
