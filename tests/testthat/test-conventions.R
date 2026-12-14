# The style guide, checked. See vignettes/articles/style-guide.Rmd: every
# exported function is documented with a value, examples and related
# functions, is tested and listed on the website, and every result can be
# printed, plotted, turned into a table, written as text and as a results
# sentence, and described for a methods section.

exports <- sort(getNamespaceExports("writR"))
src_root <- function() {
  for (p in c(test_path("..", ".."), test_path("..", "..", "00_pkg_src", "writR")))
    if (file.exists(file.path(p, "DESCRIPTION")) && dir.exists(file.path(p, "R"))) return(p)
  NULL
}

rd_info <- function() {
  db <- tools::Rd_db("writR")
  if (!length(db) && !is.null(src_root()) && dir.exists(file.path(src_root(), "man")))
    db <- tools::Rd_db(dir = src_root())
  skip_if(!length(db), "help pages are not available")
  do.call(rbind, lapply(names(db), function(f) {
    rd <- db[[f]]
    tags <- vapply(rd, function(x) attr(x, "Rd_tag"), "")
    data.frame(file = f, alias = unlist(lapply(rd[tags == "\\alias"], as.character)),
               value = "\\value" %in% tags, examples = "\\examples" %in% tags,
               seealso = "\\seealso" %in% tags)
  }))
}

test_that("every export has a help page with a value and examples", {
  info <- rd_info()
  m <- info[match(exports, info$alias), ]
  expect_false(anyNA(m$file),
               label = paste("undocumented:", paste(exports[is.na(m$file)], collapse = ", ")))
  expect_true(all(m$value), label = paste("no value:", paste(exports[!m$value], collapse = ", ")))
  expect_true(all(m$examples),
              label = paste("no examples:", paste(exports[!m$examples], collapse = ", ")))
})

test_that("every help page of a function points to related functions", {
  info <- rd_info()
  m <- info[match(exports, info$alias), ]
  expect_true(all(m$seealso),
              label = paste("no seealso:", paste(unique(m$file[!m$seealso]), collapse = ", ")))
})

test_that("every export is called in the tests", {
  files <- list.files(test_path(), "^test-.*\\.R$", full.names = TRUE)
  code <- paste(unlist(lapply(files, readLines, warn = FALSE)), collapse = "\n")
  called <- vapply(exports, function(e) grepl(paste0("\\b", gsub(".", "\\.", e, fixed = TRUE),
                                                      "\\("), code), NA)
  expect_true(all(called),
              label = paste("never called in a test:", paste(exports[!called], collapse = ", ")))
})

test_that("exported names are snake_case, apart from the names kept from version 1", {
  legacy <- c("is_var.equal", "style.p")
  bad <- setdiff(grep("^[a-z][a-z0-9_]*$", exports, value = TRUE, invert = TRUE), legacy)
  expect_identical(bad, character(), label = "names that are not snake_case")
})

test_that("the code is ASCII only (outside comments), with non-ASCII text written as \\u escapes", {
  root <- src_root()
  skip_if(is.null(root), "source files not available")
  files <- list.files(file.path(root, "R"), "\\.R$", full.names = TRUE)
  code_lines <- function(f) grep("^\\s*#", readLines(f, warn = FALSE), value = TRUE, invert = TRUE)
  bad <- files[vapply(files, function(f)
    any(grepl("[^\\x01-\\x7F]", code_lines(f), perl = TRUE)), NA)]
  expect_identical(basename(bad), character())
})

test_that("every export and article is on the website", {
  root <- src_root()
  skip_if(is.null(root) || !file.exists(file.path(root, "_pkgdown.yml")),
          "_pkgdown.yml not available")
  yml <- readLines(file.path(root, "_pkgdown.yml"), warn = FALSE)
  listed <- trimws(sub("^\\s*-\\s*", "", grep("^\\s{6}- ", yml, value = TRUE)))
  info <- rd_info()
  topics <- unique(info$file[info$alias %in% exports])
  topics <- sub("\\.Rd$", "", topics)
  aliases <- split(info$alias, sub("\\.Rd$", "", info$file))
  on_site <- vapply(topics, function(t) any(c(t, aliases[[t]]) %in% listed), NA)
  expect_true(all(on_site),
              label = paste("not in the reference index:", paste(topics[!on_site], collapse = ", ")))
  arts <- sub("\\.Rmd$", "", list.files(file.path(root, "vignettes", "articles"), "\\.Rmd$"))
  arts <- setdiff(arts, "writR")
  linked <- vapply(arts, function(a) any(grepl(paste0("articles/", a, ".html"), yml,
                                                fixed = TRUE)), NA)
  expect_true(all(linked),
              label = paste("articles missing from the menu:", paste(arts[!linked], collapse = ", ")))
})

# The result contract ------------------------------------------------------------
# Every result prints, plots, becomes a data frame, is written as text by
# lablr() and is described by methods_text(). `exempt` names the checks a
# result is excused from and why.

contract <- function() {
  list(
    one = list(one_sample(ToothGrowth, len, test.value = 20)),
    two = list(two_sample(ToothGrowth, supp, len)),
    paired = list(two_sample(stroop[stroop$time != "post", ], time, score,
                             rowid = subject, paired = TRUE)),
    k = list(k_sample(iris, Species, Sepal.Length)),
    rm = list(rm_anova(stroop, time, score, rowid = subject)),
    contingency = list(contingency(mtcars, am, vs)),
    aov = list(aov_r(stroop, score, between = gender, within = time, rowid = subject)),
    pairwise = list(pairwise_test(iris, Species, Sepal.Length),
                    exempt = c(plot = "a table of comparisons; plot the omnibus test",
                               label = "p values only; lablr() is for tests with a statistic")),
    aov_pairs = list(aov_pairs(aov_r(stroop, score, between = gender, within = time,
                                     rowid = subject), time, by = gender),
                     exempt = c(plot = "a table of comparisons; plot the ANOVA",
                                label = "p values only; lablr() is for tests with a statistic")),
    pairs = list(pairs_two_sample(iris, Species, Sepal.Length),
                 exempt = c(plot = "a table of comparisons; plot the omnibus test")),
    corr = list(corr_test(mtcars, wt, mpg)),
    linear = list(linear_reg(clinic, c(sbp_pre, age, arm), sbp_post)),
    nonlinear = list(nonlinear_reg(Puromycin[Puromycin$state == "treated", ], conc, rate,
                                   model = "michaelis-menten")),
    mixed = list(mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject,
                           random = "slope")),
    mixed_factors = list(mixed_reg(stroop, c(time, gender), score, group = subject)),
    mixed_models = list(compare_models(
      mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject),
      mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject, random = "slope"))),
    models = list(compare_models(linear_reg(mtcars, hp, mpg),
                                 linear_reg(mtcars, hp, mpg, degree = 2))),
    corr_matrix = list(corr_matrix(mtcars, c("mpg", "wt", "hp"))),
    equivalence = list(equivalence_test(ToothGrowth, supp, len, bounds = 3)),
    many = list(test_many(clinic, x = "arm", vars = c("age", "sex")),
                exempt = c(plot = "different tests and effect sizes; plot each result")),
    desc = list(desc_table(clinic, c("age", "sex"), by = "arm"),
                exempt = c(label = "descriptive statistics, not a test",
                           methods = "descriptive statistics, not a test",
                           results = "descriptive statistics, not a test"))
  )
}

check_result <- function(name, o, exempt = character()) {
  lab <- sprintf("%s <%s>", name, class(o)[1])
  out <- utils::capture.output(print(o))
  expect_gt(length(out), 0, label = paste(lab, "prints"))
  if (!"plot" %in% names(exempt))
    expect_s3_class(plot(o), "ggplot")
  tb <- as.data.frame(o)
  expect_true(is.data.frame(tb) && nrow(tb) > 0, label = paste(lab, "gives a table"))
  if (!"label" %in% names(exempt))
    expect_true(all(nzchar(lablr(o)$full)), label = paste(lab, "is written by lablr()"))
  if (!"results" %in% names(exempt))
    expect_true(all(nzchar(results_text(o))), label = paste(lab, "is written by results_text()"))
  if (!"methods" %in% names(exempt)) {
    mt <- methods_text(o, software = FALSE)
    expect_true(nzchar(mt$text), label = paste(lab, "is described by methods_text()"))
  }
}

test_that("every result prints, plots, tabulates, is written as text and described", {
  rows <- contract()
  for (nm in names(rows)) check_result(nm, rows[[nm]][[1]], rows[[nm]]$exempt %||% character())
})

test_that("misspelled arguments are caught by every test and method", {
  res <- two_sample(ToothGrowth, supp, len)
  expect_warning(one_sample(ToothGrowth, len, conf.levl = 0.9), "conf.level")
  expect_warning(k_sample(iris, Species, Sepal.Length, effsize_type = "biased"), "effsize.type")
  expect_warning(contingency(mtcars, cyl, rato = NULL), "ratio")
  expect_warning(plot(res, titel = "a"), "title")
  expect_warning(summary(res, digts = 2), "ignored")
  expect_warning(methods_text(res, sofware = FALSE), "software")
  expect_warning(corr_test(mtcars, wt, mpg, nbot = 10), "nboot")
  expect_warning(desc_table(clinic, "age", digts = 2), "digits")
  expect_warning(report_table(res, markdwn = TRUE), "markdown")
  expect_warning(equivalence_test(ToothGrowth, supp, len, bounds = 3, alpah = 0.1), "alpha")
})
