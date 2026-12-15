#' The same comparison for several response variables
#'
#' Runs [autest()] on every variable of `vars`: numeric variables are compared
#' across the levels of `x` (or against `test.value` with no `x`) and
#' categorical variables are tested for association with `x` (or for equal
#' proportions with no `x`). Each test is chosen from its own assumption checks
#' unless `type` is set. Optionally, the p values are adjusted for the number
#' of variables.
#'
#' @inheritParams autest
#' @param vars The response variables, with or without quotes:
#'   `c(age, bmi)`, `c("age", "bmi")` or a range such as `age:bmi`.
#'   Defaults to every column except `x`, `rowid` and identifiers (text
#'   columns, or columns named `id`, with a different value in each row).
#' @param x The grouping variable, with or without quotes, or `NULL`.
#' @param rowid The subject identifier for paired designs, with or without
#'   quotes.
#' @param p.adjust.method Method of [stats::p.adjust()] across the variables.
#'   Default `"none"`, as usual for a descriptive table; use `"holm"` when the
#'   variables answer one question together.
#' @param ... Further arguments for the tests, such as `test.value` or
#'   `conf.level`.
#'
#' @returns A `writR_many` table (a `data.table`) with one row per variable:
#'   `variable`, the fields of a [writR result][writR-result], `p.adjusted`
#'   and `p.adjust.method`. The full results are in `attr(, "results")`.
#'
#' @seealso [table_one()] for the descriptive table with these tests,
#'   [report_table()] to format it, [autest()] for one variable.
#'
#' @examples
#' tm <- test_many(clinic, x = "arm", vars = c("age", "sex", "bmi", "sbp_pre", "steps"))
#' tm
#' report_table(tm)
#' @export
test_many <- function(data, x = NULL, vars = NULL, rowid = NULL, paired = FALSE,
                      type = "auto", p.adjust.method = "none", ...) {
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  env <- parent.frame()
  x <- .select_cols(substitute(x), data, env, "x")
  vars <- .select_cols(substitute(vars), data, env, "vars")
  rowid <- .select_cols(substitute(rowid), data, env, "rowid")
  if (!is.null(x)) .check_columns(data, x, "x")
  if (is.null(vars)) vars <- as.vector(.default_vars(data, c(x, rowid)))
  if (!is.character(vars) || !length(vars)) stop("`vars` must name columns of `data`.", call. = FALSE)
  .check_columns(data, vars, "vars")
  .check_choice(p.adjust.method, "p.adjust.method", stats::p.adjust.methods)

  dots <- list(...)
  # Arguments meant for the numeric tests (such as `test.value`) are not passed
  # to contingency(), and the other way round, so that neither warns.
  cat_dots <- dots[names(dots) %in% c("ratio", "conf.level")]
  num_dots <- dots[!names(dots) %in% "ratio"]
  results <- lapply(vars, function(v) {
    if (!is.numeric(data[[v]]))
      do.call(contingency, c(list(data, v, x, character.only = TRUE), cat_dots))
    else
      do.call(autest, c(list(data, x, v, rowid = rowid, paired = paired, type = type,
                             character.only = TRUE), num_dots))
  })
  names(results) <- vars
  res <- data.table::rbindlist(lapply(results, function(r)
    data.table::as.data.table(as.data.frame(r))))
  res[, variable := vars]
  data.table::setcolorder(res, "variable")
  res[, p.adjusted := stats::p.adjust(p.value, p.adjust.method)]
  res[, p.adjust.method := p.adjust.method]
  data.table::setattr(res, "results", results)
  data.table::setattr(res, "info", list(x = x, vars = vars, kind = "many"))
  data.table::setattr(res, "class", c("writR_many", class(res)))
  res[]
}

#' @rdname test_many
#' @export
print.writR_many <- function(x, ...) {
  .check_dots(..., .fn = "print")
  by <- attr(x, "info")$x
  cat("<writR>", nrow(x), "variables", if (!is.null(by)) paste("compared by", by), "\n")
  out <- data.frame(variable = x$variable, test = x$method, result = lablr(x)$full)
  if (x$p.adjust.method[1L] != "none")
    out$p.adjusted <- style_p(x$p.adjusted, relation = FALSE)
  print(out, row.names = FALSE, right = FALSE)
  invisible(x)
}

#' A methods-text helper: which test was used for which variables.
#' @noRd
.many_sentence <- function(x) {
  by <- attr(x, "info")$x
  groups <- split(x$variable, x$method)
  parts <- vapply(names(groups), function(m)
    sprintf("%s for %s", .method_phrase(m), .and(groups[[m]])), "")
  sprintf("%s was tested with %s.",
          if (is.null(by)) "Each variable" else sprintf("The difference between the levels of %s", by),
          .and(parts))
}

#' A table of groups for a paper ("Table 1")
#'
#' Describes every variable of `vars` in each level of `x` and adds the test
#' that compares the groups, its p value and effect size: the usual first
#' table of a paper. Numeric variables are described as in [desc_table()]
#' (mean and SD, or median and IQR when a group departs from normality),
#' categorical variables as counts and percentages.
#'
#' @inheritParams test_many
#' @param x The grouping variable, with or without quotes.
#' @param overall `TRUE` adds a column with the whole sample.
#' @param digits Decimals of the descriptive statistics. Default `1`.
#' @param markdown `TRUE` writes the test labels for R Markdown or Quarto.
#'
#' @returns A `writR_report` data frame with columns `Variable`, `Level`, one
#'   column per group, `Test`, `Statistic`, `p` and `Effect size`, ready for
#'   [knitr::kable()] or a word processor. The tests are in
#'   `attr(, "tests")`.
#'
#' @seealso [desc_table()], [test_many()], [report_table()].
#'
#' @examples
#' t1 <- table_one(clinic, "arm", c("age", "sex", "bmi", "smoker", "activity", "sbp_pre"))
#' t1
#' methods_text(t1)
#'
#' # In R Markdown or Quarto
#' if (requireNamespace("knitr", quietly = TRUE))
#'   knitr::kable(table_one(clinic, "arm", c("age", "sex"), markdown = TRUE))
#' @export
table_one <- function(data, x, vars = NULL, type = "auto", digits = 1,
                      p.adjust.method = "none", overall = FALSE, markdown = FALSE, ...) {
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  if (missing(x)) stop("`x` must name the grouping column.", call. = FALSE)
  env <- parent.frame()
  x <- .select_cols(substitute(x), data, env, "x")
  vars <- .select_cols(substitute(vars), data, env, "vars")
  .check_columns(data, x, "x")
  .check_flag(markdown, "markdown")
  .check_flag(overall, "overall")
  if (is.null(vars)) vars <- as.vector(.default_vars(data, x))
  d <- data[!is.na(data[[x]]), , drop = FALSE]
  desc <- do.call(desc_table, list(d, vars, by = x, type = type, digits = digits))
  tests <- do.call(test_many, c(list(d, x = x, vars = vars, type = type,
                                     p.adjust.method = p.adjust.method), list(...)))
  lab <- lablr(tests, markdown = markdown)
  groups <- levels(droplevels(factor(d[[x]])))
  key <- paste(desc$variable, desc$level, sep = "\r")
  wide <- unique(desc[, c("variable", "level"), with = FALSE])
  wkey <- paste(wide$variable, wide$level, sep = "\r")
  for (g in groups) {
    hit <- desc$group == g
    wide[[g]] <- desc$text[hit][match(wkey, key[hit])]
  }
  if (overall) {
    all <- do.call(desc_table, list(d, vars, type = type, digits = digits))
    akey <- paste(all$variable, all$level, sep = "\r")
    wide[["Overall"]] <- all$text[match(wkey, akey)]
  }
  cols <- c(groups, if (overall) "Overall")
  # Column headers carry the size of each group: "control (n = 60)".
  sizes <- c(vapply(groups, function(g) sum(d[[x]] == g, na.rm = TRUE), 0L),
             if (overall) nrow(d))
  heads <- sprintf("%s (n = %d)", cols, sizes)
  first <- !duplicated(wide$variable)
  m <- match(wide$variable, tests$variable)
  p <- if (p.adjust.method == "none") tests$p.value else tests$p.adjusted
  body <- as.data.frame(wide)[, cols, drop = FALSE]
  names(body) <- heads
  out <- data.frame(Variable = ifelse(first, .lab_name(wide$variable, NULL), ""),
                    Level = ifelse(is.na(wide$level), "", wide$level),
                    body,
                    Test = ifelse(first, .test_name(tests$method[m]), ""),
                    Statistic = ifelse(first, lab$stats[m], ""),
                    p = ifelse(first, style_p(p[m], relation = FALSE), ""),
                    `Effect size` = ifelse(first, ifelse(is.na(lab$es[m]), "", lab$es[m]), ""),
                    check.names = FALSE, stringsAsFactors = FALSE)
  out$Statistic[is.na(out$Statistic)] <- ""
  if (all(out$Level == "")) out$Level <- NULL
  structure(out, class = c("writR_report", "data.frame"), tests = tests)
}

#' Results as a formatted table
#'
#' Turns any result of the package into a data frame of formatted text, one
#' row per test, term or comparison, with the statistic, p value, effect size
#' and confidence interval written in APA style. Paste it into a manuscript
#' or pass it to [knitr::kable()].
#'
#' @param x A result of a writR test, [aov_r()], [pairwise_test()],
#'   [pairs_two_sample()], [corr_matrix()] or [test_many()], or a list of
#'   writR results (named, to label the rows).
#' @param markdown `TRUE` writes the symbols for R Markdown or Quarto.
#' @param ... Not used; misspelled arguments are reported.
#'
#' @returns A `writR_report` data frame with columns `Effect` (what was
#'   tested), `Test`, `Statistic`, `p`, `Effect size` and `CI`.
#'
#' @seealso [lablr()] for the same text inline, [table_one()].
#'
#' @examples
#' report_table(aov_r(stroop, score, between = gender, within = time, rowid = subject))
#' report_table(list(Sepal = k_sample(iris, Species, Sepal.Length),
#'                   Petal = k_sample(iris, Species, Petal.Length)))
#' @export
report_table <- function(x, markdown = FALSE, ...) {
  .check_dots(..., .fn = "report_table")
  .check_flag(markdown, "markdown")
  if (is.list(x) && !inherits(x, c("writR", "data.frame"))) {
    if (!length(x) || !all(vapply(x, inherits, NA, "writR")))
      stop("A list must hold writR results only.", call. = FALSE)
    nm <- names(x) %||% vapply(x, function(r) .effect_label(r), "")
    tab <- data.table::rbindlist(lapply(x, function(r) data.table::as.data.table(as.data.frame(r))))
    return(.report_rows(tab, ifelse(nzchar(nm), nm, vapply(x, .effect_label, "")), markdown))
  }
  if (inherits(x, "writR")) return(.report_rows(as.data.frame(x), .effect_label(x), markdown))
  if (inherits(x, "writR_aov")) return(.report_rows(x, .lab_name(x$x, NULL), markdown))
  if (inherits(x, "writR_reg")) return(.report_rows(x, x$x, markdown))
  if (inherits(x, "writR_models")) return(.models_report(x, markdown))
  if (inherits(x, "writR_many"))
    return(.report_rows(x, .lab_name(x$variable, NULL), markdown, adjusted = TRUE))
  if (inherits(x, "writR_corr"))
    return(.report_rows(x, paste(.lab_name(x$x, NULL), "and", .lab_name(x$y, NULL)), markdown,
                        adjusted = TRUE))
  if (inherits(x, c("writR_pairs", "writR_pairwise"))) {
    out <- .report_rows(x, paste0(x$group1, " vs ", x$group2,
                                  if ("by" %in% names(x)) paste0(" (", x$by, ")") else ""),
                        markdown, adjusted = TRUE)
    if (identical(attr(x, "info")$kind, "aov_pairs"))
      out$`Effect size` <- sprintf("MD = %s", .fmt(x$estimate, 2))
    return(out)
  }
  stop("`x` must be a writR result, a table of results or a list of writR results.",
       call. = FALSE)
}

#' What a single result tested, in a few words.
#' @noRd
.effect_label <- function(r) {
  x <- .lab_name(r$x, NULL)
  y <- .lab_name(r$y, NULL)
  if (is.na(r$x)) y else if (is.na(r$y)) x
  else if (identical(attr(r, "info")$kind, "corr")) paste(x, "and", y)
  else paste(y, "by", x)
}

#' Formatted rows of a table of results.
#' @noRd
.report_rows <- function(tab, effect, markdown, adjusted = FALSE) {
  adjusted <- adjusted && !is.null(tab$p.adjusted) && !grepl("^none", tab$p.adjust.method[1L])
  p <- if (adjusted) tab$p.adjusted else tab$p.value
  lab <- lablr(tab, markdown = markdown)
  blank <- function(v) ifelse(is.na(v), "", v)
  out <- data.frame(Effect = effect, Test = .test_name(tab$method), Statistic = blank(lab$stats),
                    p = style_p(p, relation = FALSE), `Effect size` = blank(lab$es),
                    CI = blank(sub("^\\d+% CI ", "", lab$ci)),
                    check.names = FALSE, stringsAsFactors = FALSE)
  if (adjusted)
    names(out)[4L] <- sprintf("p (%s)", .adj_name(tab$p.adjust.method[1L]))
  structure(out, class = c("writR_report", "data.frame"))
}

#' @rdname report_table
#' @export
print.writR_report <- function(x, ...) {
  print(as.data.frame(unclass(x), check.names = FALSE, stringsAsFactors = FALSE),
        row.names = FALSE, right = FALSE)
  invisible(x)
}
