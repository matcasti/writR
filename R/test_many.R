#' The same comparison for several response variables
#'
#' Runs [autest()] on every variable of `vars`: numeric variables are compared
#' across the levels of `x` (or against `test.value` with no `x`) and
#' categorical variables are tested for association with `x` (or for equal
#' proportions with no `x`). Each test is chosen from its own assumption checks
#' unless `type` is set, or unless `consistent = TRUE`, which keeps one family
#' of tests for all the numeric variables. Optionally, the p values are
#' adjusted for the number of variables.
#'
#' A variable that cannot be tested (with no values in a level of `x`, say)
#' is left out with a message that names it and gives the reason, and the
#' other variables are still tested.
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
#' @param consistent With `type = "auto"`, `TRUE` uses one family of tests for
#'   all the numeric variables: rank-based tests for all of them when the
#'   checks lead away from the parametric test for any one, parametric tests
#'   otherwise. A table then describes every numeric variable in the same way
#'   (median and IQR, or mean and SD). The checks are kept with each result.
#'   Default `FALSE`: each test is chosen from its own checks.
#' @param ... Further arguments for the tests, such as `test.value` or
#'   `conf.level`.
#'
#' @returns A `writR_many` table (a `data.table`) with one row per variable:
#'   `variable`, the fields of a [writR result][writR-result], `p.adjusted`
#'   and `p.adjust.method`. The full results are in `attr(, "results")`;
#'   a row of the table, such as `tm[variable == "y1"]`, keeps the adjusted
#'   p value in [results_text()], while `attr(tm, "results")$y1` is the
#'   single test without the adjustment. Variables left out are listed, with
#'   the reason, in `attr(, "info")$dropped`, and [methods_text()] mentions
#'   them.
#'
#' @seealso [table_one()] for the descriptive table with these tests,
#'   [report_table()] to format it, [autest()] for one variable.
#'
#' @examples
#' tm <- test_many(clinic, x = "arm", vars = c("age", "sex", "bmi", "sbp_pre", "steps"))
#' tm
#' report_table(tm)
#'
#' # One family of tests for every numeric variable
#' test_many(clinic, arm, c(age, bmi, steps), consistent = TRUE)
#'
#' # The text of one variable, with its adjusted p value, and the single test
#' tm <- test_many(clinic, arm, c(age, bmi, sbp_post), p.adjust.method = "holm")
#' results_text(tm[variable == "bmi"])
#' results_text(attr(tm, "results")$bmi)
#' @export
test_many <- function(data, x = NULL, vars = NULL, rowid = NULL, paired = FALSE,
                      type = "auto", p.adjust.method = "none", consistent = FALSE,
                      character.only = FALSE, ...) {
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  .check_flag(character.only, "character.only")
  env <- parent.frame()
  if (!character.only) {
    x <- .select_cols(substitute(x), data, env, "x")
    vars <- .select_cols(substitute(vars), data, env, "vars")
    rowid <- .select_cols(substitute(rowid), data, env, "rowid")
  }
  if (!is.null(x)) .check_columns(data, x, "x")
  if (is.null(vars)) vars <- as.vector(.default_vars(data, c(x, rowid)))
  if (!is.character(vars) || !length(vars)) stop("`vars` must name columns of `data`.", call. = FALSE)
  .check_columns(data, vars, "vars")
  .check_choice(p.adjust.method, "p.adjust.method", stats::p.adjust.methods)
  .check_flag(consistent, "consistent")
  .check_flag(paired, "paired")
  type <- .resolve_type(type)

  # Arguments meant for the numeric tests (such as `test.value`) are not passed
  # to contingency(), and the other way round, so that neither warns; those
  # no test takes are reported once, here.
  dots <- .known_dots(list(...), list(contingency, one_sample, two_sample, k_sample), "test_many")
  if (!is.null(dots$conf.level))
    .check_scalar(dots$conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  cat_dots <- .dots_for(dots, contingency)
  cat_dots <- cat_dots[!names(cat_dots) %in% c("paired", "type")]
  num_dots <- dots[!names(dots) %in% "ratio"]
  run <- function(v, type) {
    if (!is.numeric(data[[v]]))
      do.call(contingency, c(list(data, v, x, character.only = TRUE), cat_dots))
    else
      do.call(autest, c(list(data, x, v, rowid = rowid, paired = paired, type = type,
                             character.only = TRUE), num_dots))
  }
  results <- list()
  dropped <- character()
  # The reason of each variable left out, in parts, so that methods_text()
  # can write it in either language.
  why_parts <- list()
  for (v in vars) {
    why <- .untestable(data, v, x)
    if (is.null(why)) {
      r <- tryCatch(run(v, type), error = function(e) conditionMessage(e))
      if (is.character(r)) why <- list(error = sub("\\s+$", "", r)) else results[[v]] <- r
    }
    if (!is.null(why)) {
      dropped[[v]] <- .why_text(why)
      why_parts[[v]] <- why
    }
  }
  reasons <- sub("([^.])$", "\\1.", dropped)
  if (!length(results))
    stop(if (length(unique(reasons)) == 1L)
           sprintf("None of the variables could be tested: %s", reasons[[1L]])
         else paste(c("None of the variables could be tested:",
                      sprintf("`%s`: %s", names(reasons), reasons)), collapse = "\n"),
         call. = FALSE)
  if (length(dropped))
    message(paste(sprintf("Left out `%s`: %s", names(reasons), reasons), collapse = "\n"))

  family <- NULL
  if (consistent && type == "auto") {
    num <- names(results)[vapply(results, function(r)
      !identical(attr(r, "info")$kind, "contingency"), NA)]
    types <- vapply(results[num], function(r) attr(r, "info")$type %||% "p", "")
    failed <- num[types != "p"]
    family <- list(type = if (length(failed)) "np" else "p", failed = failed, vars = num)
    if (length(failed)) for (v in setdiff(num, failed)) {
      checks <- attr(results[[v]], "assumptions")
      r <- run(v, "np")
      # The checks that led to the choice stay with the result.
      data.table::setattr(r, "assumptions", checks)
      data.table::setattr(r, "info", utils::modifyList(attr(r, "info"),
                                                       list(selection = "consistent")))
      results[[v]] <- r
    }
  }

  res <- data.table::rbindlist(lapply(results, function(r)
    data.table::as.data.table(as.data.frame(r))))
  res[, variable := names(results)]
  data.table::setcolorder(res, "variable")
  res[, p.adjusted := stats::p.adjust(p.value, p.adjust.method)]
  res[, p.adjust.method := p.adjust.method]
  data.table::setattr(res, "results", results)
  data.table::setattr(res, "info", list(x = x, vars = names(results), kind = "many",
                                        type = type, consistent = family,
                                        dropped = dropped, dropped_why = why_parts))
  data.table::setattr(res, "class", c("writR_many", class(res)))
  res[]
}

#' Why a variable cannot be compared across the levels of `x`, as parts
#' (`empty`: the levels of `x` with no values, or none when the variable has
#' no values at all; `x`), or NULL.
#' @noRd
.untestable <- function(data, v, x) {
  has <- !is.na(data[[v]])
  if (!any(has)) return(list(empty = character(), x = x))
  val <- data[[v]][has]
  if (is.character(val) || is.factor(val)) {
    txt <- trimws(as.character(val))
    txt <- txt[nzchar(txt)]
    # Numbers stored as text would be compared as categories.
    if (length(unique(txt)) > 10L && .looks_numeric(txt))
      return(list(text = txt[1L], x = x))
  }
  if (length(unique(val)) < 2L) return(list(single = TRUE, x = x))
  if (is.null(x)) return(NULL)
  g <- data[[x]]
  lv <- if (is.factor(g)) levels(droplevels(g[!is.na(g)])) else sort(unique(g[!is.na(g)]))
  seen <- unique(as.character(g[has & !is.na(g)]))
  empty <- setdiff(as.character(lv), seen)
  if (length(empty)) return(list(empty = empty, x = x))
  NULL
}

#' The reason a variable was left out, for the message and
#' `attr(, "info")$dropped`: "it has no values in level B of `g`".
#' @noRd
.why_text <- function(why) {
  if (!is.null(why$error)) return(why$error)
  if (isTRUE(why$single)) return("it has a single value")
  if (!is.null(why$text))
    return(sprintf(paste0("it holds numbers stored as text (for example \"%s\"); read the ",
                          "file with read_data(), which turns them into numbers"), why$text))
  if (!length(why$empty)) return("it has no values")
  sprintf("it has no values in %s %s of `%s`", if (length(why$empty) > 1L) "levels" else "level",
          paste(why$empty, collapse = ", "), why$x)
}

#' A methods sentence on the variables left out, in the language in use:
#' "z was not compared because it had no values in level B of g."
#' Variables left out for the same reason share one sentence.
#' @noRd
.dropped_sentences <- function(info) {
  dropped <- info$dropped
  if (!length(dropped)) return(character())
  parts <- info$dropped_why %||% list()
  es <- .in_es()
  key <- vapply(names(dropped), function(v) {
    p <- parts[[v]]
    if (is.null(p)) paste0("e\r", dropped[[v]])
    else if (!is.null(p$error)) paste0("e\r", p$error)
    else if (isTRUE(p$single)) "s"
    else if (!is.null(p$text)) "t"
    else paste(c("l", p$empty), collapse = "\r")
  }, "")
  vapply(unique(key), function(k) {
    vs <- names(dropped)[key == k]
    many <- length(vs) > 1L
    who <- .and(.lab_name(vs, NULL))
    p <- parts[[vs[1L]]]
    if (is.null(p) || !is.null(p$error)) {
      msg <- sub("[.]$", "", p$error %||% dropped[[vs[1L]]])
      return(if (es) sprintf("%s no se %s evaluar: %s.", who, if (many) "pudieron" else "pudo", msg)
             else sprintf("%s could not be tested: %s.", who, msg))
    }
    compared <- !is.null(p$x)
    if (isTRUE(p$single) || !is.null(p$text)) {
      if (es)
        return(sprintf("%s no se %s porque %s.", who,
                       if (compared) (if (many) "compararon" else "compar\u00f3")
                       else (if (many) "evaluaron" else "evalu\u00f3"),
                       if (isTRUE(p$single)) (if (many) "ten\u00edan un solo valor" else "ten\u00eda un solo valor")
                       else if (many) "conten\u00edan n\u00fameros guardados como texto"
                       else "conten\u00eda n\u00fameros guardados como texto"))
      return(sprintf("%s %s not %s because %s %s.", who, if (many) "were" else "was",
                     if (compared) "compared" else "tested", if (many) "they" else "it",
                     if (isTRUE(p$single)) "had a single value" else "held numbers stored as text"))
    }
    where <- if (!length(p$empty)) ""
             else if (es) sprintf(" en %s %s de %s", if (length(p$empty) > 1L) "los niveles" else "el nivel",
                                  .and(p$empty), .lab_name(p$x, NULL))
             else sprintf(" in %s %s of %s", if (length(p$empty) > 1L) "levels" else "level",
                          .and(p$empty), .lab_name(p$x, NULL))
    if (es)
      sprintf("%s no se %s porque no %s valores%s.", who,
              if (compared) (if (many) "compararon" else "compar\u00f3")
              else (if (many) "evaluaron" else "evalu\u00f3"),
              if (many) "ten\u00edan" else "ten\u00eda", where)
    else
      sprintf("%s %s not %s because %s had no values%s.", who, if (many) "were" else "was",
              if (compared) "compared" else "tested", if (many) "they" else "it", where)
  }, "", USE.NAMES = FALSE)
}

#' Whether a writR_many table still has what its methods need: a subset
#' with `[` keeps the class but loses the results and some columns.
#' @noRd
.many_intact <- function(x) {
  !is.null(attr(x, "results")) &&
    all(c("variable", "method", "p.value", "p.adjusted", "p.adjust.method") %in% names(x))
}

#' The test_many() table behind a test_many() or table_one() result, or NULL
#' for a subset that lost its tests.
#' @noRd
.many_of <- function(x) {
  m <- if (inherits(x, "writR_report")) attr(x, "tests") else x
  if (inherits(m, "writR_many") && .many_intact(m)) m else NULL
}

#' @noRd
.check_many <- function(x) {
  if (!.many_intact(x))
    stop("This table is a subset of a test_many() result and has lost its tests; ",
         "use the result itself.", call. = FALSE)
  invisible()
}

#' @rdname test_many
#' @export
print.writR_many <- function(x, ...) {
  .check_dots(..., .fn = "print")
  # A subset with `[` keeps the class: print it as the data.table it is.
  if (!.many_intact(x)) {
    x <- data.table::copy(x)
    data.table::setattr(x, "class", setdiff(class(x), "writR_many"))
    print(x)
    return(invisible(x))
  }
  by <- attr(x, "info")$x
  cat("<writR>", nrow(x), "variables", if (!is.null(by)) paste("compared by", by), "\n")
  out <- data.frame(variable = x$variable, test = x$method, result = lablr(x)$full)
  if (x$p.adjust.method[1L] != "none")
    out$p.adjusted <- style_p(x$p.adjusted, relation = FALSE)
  print(out, row.names = FALSE, right = FALSE)
  dropped <- attr(x, "info")$dropped
  if (length(dropped))
    cat(sprintf("Left out %s: see attr(, \"info\")$dropped.\n", paste(names(dropped), collapse = ", ")))
  invisible(x)
}

#' A methods-text helper: which test was used for which variables.
#' @noRd
.many_sentence <- function(x) {
  by <- attr(x, "info")$x
  groups <- split(.lab_name(x$variable, NULL), x$method)
  parts <- vapply(names(groups), function(m)
    sprintf(.tr("%s for %s", "%s en %s"), .method_phrase(m), .and(groups[[m]])), "")
  if (.in_es())
    return(sprintf("%s se evalu\u00f3 con %s.",
                   if (is.null(by)) "Cada variable"
                   else sprintf("La diferencia entre los niveles de %s", .lab_name(by, NULL)),
                   .and(parts)))
  sprintf("%s was tested with %s.",
          if (is.null(by)) "Each variable"
          else sprintf("The difference between the levels of %s", .lab_name(by, NULL)),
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
#' With `consistent = TRUE` every numeric variable is described and tested in
#' the same way (see [test_many()]). A variable that cannot be compared
#' across the groups (with no values in one of them, say) is left out with a
#' message, and the rest of the table is still built.
#'
#' @inheritParams test_many
#' @param x The grouping variable, with or without quotes.
#' @param overall `TRUE` adds a column with the whole sample.
#' @param digits Decimals of the descriptive statistics. Default `1`.
#' @param ci `TRUE` adds a column with the confidence interval of the effect
#'   size. Default `FALSE`.
#' @param markdown `TRUE` writes the test labels for R Markdown or Quarto.
#' @param lang Language of the text: `"en"` (English, the default) or `"es"`
#'   (Spanish). Defaults to the option `writR.lang`, so
#'   `options(writR.lang = "es")` sets it once for every call; see
#'   [writR-lang].
#'
#' @returns A `writR_report` data frame with columns `Variable`, `Level`, one
#'   column per group, `Test`, `Statistic`, `p` (`p (Holm)` and so on when
#'   the p values are adjusted), `Effect size` and, with `ci = TRUE`, the
#'   confidence interval (`95% CI`), ready for [knitr::kable()] or a word
#'   processor. The tests are in `attr(, "tests")`; variables left out are
#'   listed, with the reason, in `attr(, "info")$dropped`.
#'
#' @seealso [desc_table()], [test_many()], [report_table()].
#'
#' @examples
#' t1 <- table_one(clinic, "arm", c("age", "sex", "bmi", "smoker", "activity", "sbp_pre"))
#' t1
#' methods_text(t1)
#'
#' # The same family of tests for every numeric variable, with Holm-adjusted
#' # p values and the confidence interval of each effect size
#' table_one(clinic, arm, c(age, bmi, steps), consistent = TRUE,
#'           p.adjust.method = "holm", ci = TRUE)
#'
#' # In R Markdown or Quarto
#' if (requireNamespace("knitr", quietly = TRUE))
#'   knitr::kable(table_one(clinic, "arm", c("age", "sex"), markdown = TRUE))
#' @export
table_one <- function(data, x, vars = NULL, type = "auto", digits = 1,
                      p.adjust.method = "none", overall = FALSE, consistent = FALSE,
                      ci = FALSE, markdown = FALSE, lang = getOption("writR.lang", "en"),
                      character.only = FALSE, ...) {
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  if (missing(x)) stop("`x` must name the grouping column.", call. = FALSE)
  .check_flag(character.only, "character.only")
  env <- parent.frame()
  if (!character.only) {
    x <- .select_cols(substitute(x), data, env, "x")
    vars <- .select_cols(substitute(vars), data, env, "vars")
  }
  dots <- .known_dots(list(...), list(contingency, one_sample, two_sample, k_sample, test_many),
                      "table_one")
  type <- .resolve_type(type)
  .check_columns(data, x, "x")
  .check_flag(markdown, "markdown")
  .check_flag(overall, "overall")
  .check_flag(ci, "ci")
  .use_lang(lang)
  if (is.null(vars)) vars <- as.vector(.default_vars(data, x))
  d <- data[!is.na(data[[x]]), , drop = FALSE]
  tests <- do.call(test_many, c(list(d, x = x, vars = vars, type = type,
                                     p.adjust.method = p.adjust.method,
                                     consistent = consistent, character.only = TRUE), dots))
  # Variables left out by test_many() are left out of the table too, and the
  # numeric variables are described as they were tested.
  vars <- tests$variable
  dtype <- attr(tests, "info")$consistent$type %||% type
  desc <- do.call(desc_table, list(d, vars, by = x, type = dtype, digits = digits))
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
    all <- do.call(desc_table, list(d, vars, type = dtype, digits = digits))
    akey <- paste(all$variable, all$level, sep = "\r")
    wide[[".overall"]] <- all$text[match(wkey, akey)]
  }
  cols <- c(groups, if (overall) ".overall")
  # Column headers carry the size of each group: "control (n = 60)".
  sizes <- c(vapply(groups, function(g) sum(d[[x]] == g, na.rm = TRUE), 0L),
             if (overall) nrow(d))
  heads <- sprintf("%s (n = %d)", c(groups, if (overall) .tr("Overall", "Total")), sizes)
  first <- !duplicated(wide$variable)
  m <- match(wide$variable, tests$variable)
  adjusted <- p.adjust.method != "none"
  p <- if (adjusted) tests$p.adjusted else tests$p.value
  body <- as.data.frame(wide)[, cols, drop = FALSE]
  names(body) <- heads
  blank <- function(v) ifelse(first & !is.na(v), v, "")
  out <- data.frame(Variable = ifelse(first, .lab_name(wide$variable, NULL), ""),
                    Level = ifelse(is.na(wide$level), "", wide$level),
                    body,
                    Test = blank(.test_name(tests$method[m])),
                    Statistic = blank(lab$stats[m]),
                    p = blank(style_p(p[m], relation = FALSE)),
                    `Effect size` = blank(lab$es[m]),
                    check.names = FALSE, stringsAsFactors = FALSE)
  if (ci) {
    lvl <- format(100 * stats::na.omit(tests$conf.level)[1L])
    out[[.ci_label(if (length(lvl) && !is.na(lvl)) lvl else "95")]] <- blank(.ci_bare(lab$ci[m]))
  }
  if (adjusted) names(out)[names(out) == "p"] <- sprintf("p (%s)", .adj_name(p.adjust.method))
  if (all(out$Level == "")) out$Level <- NULL
  names(out) <- .header(names(out))
  structure(out, class = c("writR_report", "data.frame"), tests = tests,
            info = list(x = x, vars = tests$variable, kind = "table_one",
                        dropped = attr(tests, "info")$dropped, lang = .lang()))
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
#' @param lang Language of the text: `"en"` (English, the default) or `"es"`
#'   (Spanish). Defaults to the option `writR.lang`, so
#'   `options(writR.lang = "es")` sets it once for every call; see
#'   [writR-lang].
#' @param ... Not used; misspelled arguments are reported.
#'
#' @returns A `writR_report` data frame with columns `Effect` (what was
#'   tested), `Test`, `Statistic`, `p`, `Effect size` and the confidence
#'   interval, headed with its level (`95% CI`, `IC 95%` in Spanish).
#'
#' @seealso [lablr()] for the same text inline, [table_one()].
#'
#' @examples
#' report_table(aov_r(stroop, score, between = gender, within = time, rowid = subject))
#' report_table(list(Sepal = k_sample(iris, Species, Sepal.Length),
#'                   Petal = k_sample(iris, Species, Petal.Length)))
#' @export
report_table <- function(x, markdown = FALSE, lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "report_table")
  .use_lang(lang)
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
    return(.report_rows(x, paste(.lab_name(x$x, NULL), .tr("and", "y"), .lab_name(x$y, NULL)), markdown,
                        adjusted = TRUE))
  if (inherits(x, c("writR_pairs", "writR_pairwise"))) {
    out <- .report_rows(x, paste0(x$group1, " vs ", x$group2,
                                  if ("by" %in% names(x)) paste0(" (", x$by, ")") else ""),
                        markdown, adjusted = TRUE)
    # The fifth column is the effect size, whatever its header's language.
    if (identical(attr(x, "info")$kind, "aov_pairs"))
      out[[5L]] <- sprintf("%s = %s", if (markdown) "$MD$" else "MD", .fmt(x$estimate, 2))
    return(out)
  }
  # A table_one() table is already a report, written in its own language.
  if (inherits(x, "writR_report")) {
    made <- attr(x, "info")$lang %||% "en"
    if (!identical(made, .lang()))
      stop(sprintf(paste0("This table was made by table_one() in %s; make it again with ",
                          "table_one(..., lang = \"%s\") for the other language."),
                   if (made == "es") "Spanish" else "English", .lang()), call. = FALSE)
    return(x)
  }
  if (inherits(x, "writR_desc"))
    stop("A descriptive table has no tests to write about: use table_one() for groups with their tests.",
         call. = FALSE)
  stop("`x` must be a writR result, a table of results or a list of writR results.",
       call. = FALSE)
}

#' What a single result tested, in a few words.
#' @noRd
.effect_label <- function(r) {
  x <- .lab_name(r$x, NULL)
  y <- .lab_name(r$y, NULL)
  if (is.na(r$x)) y else if (is.na(r$y)) x
  else if (identical(attr(r, "info")$kind, "corr")) paste(x, .tr("and", "y"), y)
  else paste(y, .tr("by", "seg\u00fan"), x)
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
                    CI = blank(.ci_bare(lab$ci)),
                    check.names = FALSE, stringsAsFactors = FALSE)
  if (adjusted)
    names(out)[4L] <- sprintf("p (%s)", .adj_name(tab$p.adjust.method[1L]))
  # The CI column is headed with its level, as in table_one(): "95% CI".
  lvl <- stats::na.omit(tab$conf.level)
  if (length(lvl)) names(out)[6L] <- .ci_label(100 * lvl[1L])
  names(out) <- .header(names(out))
  structure(out, class = c("writR_report", "data.frame"))
}

#' Column headers of a report, in the language in use.
#' @noRd
.header <- function(h) {
  if (!.in_es()) return(h)
  es <- c(Variable = "Variable", Level = "Nivel", Test = "Prueba",
          Statistic = "Estad\u00edstico", "Effect size" = "Tama\u00f1o del efecto",
          Effect = "Efecto", CI = "IC", Model = "Modelo", Terms = "T\u00e9rminos",
          Parameters = "Par\u00e1metros", "Akaike weight" = "Peso de Akaike",
          "F test (vs previous)" = "Prueba F (vs. anterior)",
          "Test (vs previous)" = "Prueba (vs. anterior)")
  hit <- h %in% names(es)
  h[hit] <- unname(es[h[hit]])
  h
}

#' @rdname report_table
#' @export
print.writR_report <- function(x, ...) {
  print(as.data.frame(unclass(x), check.names = FALSE, stringsAsFactors = FALSE),
        row.names = FALSE, right = FALSE)
  invisible(x)
}
