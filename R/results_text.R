#' A results paragraph for a result
#'
#' Writes the result as the sentence a paper needs in its results section:
#' what was compared, the direction of the difference or association, the
#' descriptive statistics of each group and the test in APA style. Whether a
#' difference is called significant depends on `alpha`.
#'
#' The descriptive statistics follow the test: the mean and standard deviation
#' for parametric tests, the median and interquartile range for rank-based
#' tests, and the 20% trimmed mean and winsorized standard deviation for
#' robust tests. Variable names can be replaced by the words of the paper
#' with `labels`.
#'
#' @param x A result of a writR test, [aov_r()], [pairwise_test()],
#'   [pairs_two_sample()], [corr_matrix()], [test_many()] or [table_one()],
#'   or a list of these.
#' @param alpha Significance level. Default `0.05`.
#' @param labels A named character vector that replaces variable names in the
#'   text, such as `c(sbp_post = "systolic pressure at 12 weeks")`. Defaults
#'   to the option `writR.labels`, so labels set once with
#'   `options(writR.labels = c(...))` apply to every sentence. Names without
#'   a label are written exactly as in the data.
#' @param digits Decimals of the descriptive statistics. Default `1`.
#' @param markdown `TRUE` writes the symbols in italics for R Markdown or
#'   Quarto.
#' @param ... Not used; misspelled arguments are reported.
#'
#' @returns A character vector of class `writR_text`, one sentence per
#'   element, that prints as a paragraph. Use `paste(x, collapse = " ")` for
#'   a single string, or write it inline in R Markdown with
#'   `` `r knitr::inline_expr("results_text(res)")` ``.
#'
#' @seealso [methods_text()] for the methods section, [lablr()] for the test
#'   alone, [write_report()] to put everything in a document.
#'
#' @examples
#' res <- two_sample(clinic, arm, sbp_post)
#' results_text(res)
#' results_text(res, labels = c(sbp_post = "Systolic pressure after 12 weeks",
#'                              arm = "group"))
#'
#' results_text(k_sample(clinic, activity, steps))
#' results_text(corr_test(clinic, sbp_pre, sbp_post))
#' results_text(aov_r(stroop, score, between = gender, within = time, rowid = subject))
#' @export
results_text <- function(x, alpha = 0.05, labels = NULL, digits = 1, markdown = FALSE, ...) {
  UseMethod("results_text")
}

#' @rdname results_text
#' @export
results_text.default <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                 markdown = FALSE, ...) {
  stop("`x` must be a writR result or a list of writR results.", call. = FALSE)
}

#' @rdname results_text
#' @export
results_text.writR <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                               markdown = FALSE, ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown)
  .as_text(.result_sentence(x, alpha, labels, digits, markdown))
}

#' @rdname results_text
#' @export
results_text.list <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                              markdown = FALSE, ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown)
  if (!length(x)) stop("The list is empty.", call. = FALSE)
  .as_text(unlist(lapply(x, function(r)
    unclass(results_text(r, alpha = alpha, labels = labels, digits = digits,
                         markdown = markdown)))))
}

#' @rdname results_text
#' @export
results_text.writR_aov <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                   markdown = FALSE, ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown)
  lab <- .aov_labels(x, markdown)
  terms <- vapply(strsplit(x$x, ":", fixed = TRUE), function(p) {
    p <- .lab_name(p, labels)
    if (length(p) == 1L) sprintf("The effect of %s", p)
    else sprintf("The %s interaction", paste(p, collapse = " by "))
  }, "")
  sig <- x$p.value < alpha
  .as_text(sprintf("%s on %s was %s, %s.", terms, .lab_name(x$y, labels),
                   ifelse(sig, "significant", "not significant"), lab))
}

#' @rdname results_text
#' @export
results_text.writR_pairwise <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                        markdown = FALSE, ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown)
  info <- attr(x, "info")
  intro <- if (identical(info$kind, "aov_pairs"))
    sprintf("Post-hoc comparisons of %s%s", .and(.lab_name(info$term, labels)),
            if (length(info$by_vars)) sprintf(" within each level of %s",
                                              .and(.lab_name(info$by_vars, labels))) else "")
  else sprintf("Pairwise comparisons with %s", .method_phrase(x$method[1L]))
  .pairs_sentence(x, intro, alpha, markdown)
}

#' @rdname results_text
#' @export
results_text.writR_pairs <- results_text.writR_pairwise

#' @rdname results_text
#' @export
results_text.writR_corr <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                    markdown = FALSE, ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown)
  p <- x$p.adjusted
  sig <- p < alpha
  sym <- .es_symbol(x$effectsize[1L], markdown)$symbol
  pv <- function(i) sprintf("%s = %s, %s", sym, .drop_zero(.fmt(x$estimate[i], 2)),
                            .p_text(p[i], markdown))
  pairs <- sprintf("%s and %s", .lab_name(x$x, labels), .lab_name(x$y, labels))
  adj <- .adj_name(x$p.adjust.method[1L])
  first <- sprintf("Of the %d pairs of variables, %d %s significantly correlated after %s adjustment%s",
                   nrow(x), sum(sig), if (sum(sig) == 1L) "was" else "were", adj,
                   if (any(sig)) ":" else ".")
  if (!any(sig)) return(.as_text(first))
  .as_text(sprintf("%s %s.", first,
                   .and(sprintf("%s (%s)", pairs[sig], vapply(which(sig), pv, "")))))
}

#' @rdname results_text
#' @export
results_text.writR_many <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                    markdown = FALSE, ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown)
  results <- attr(x, "results")
  adj <- x$p.adjust.method[1L]
  out <- vapply(seq_along(results), function(i) {
    if (adj == "none") return(.result_sentence(results[[i]], alpha, labels, digits, markdown))
    s <- .result_sentence(results[[i]], alpha, labels, digits, markdown,
                          sig = x$p.adjusted[i] < alpha)
    sub("\\.$", sprintf(" (%s-adjusted %s).", .adj_name(adj),
                         .p_text(x$p.adjusted[i], markdown)), s)
  }, "")
  .as_text(out)
}

#' @rdname results_text
#' @export
results_text.writR_report <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                      markdown = FALSE, ...) {
  tests <- attr(x, "tests")
  if (is.null(tests))
    stop("This table has no tests attached; call results_text() on the result itself.",
         call. = FALSE)
  results_text(tests, alpha = alpha, labels = labels, digits = digits,
               markdown = markdown, ...)
}

#' @export
print.writR_text <- function(x, ...) {
  cat(strwrap(paste(x, collapse = " ")), sep = "\n")
  invisible(x)
}

#' @export
format.writR_text <- function(x, ...) paste(unclass(x), collapse = " ")

#' @export
as.character.writR_text <- function(x, ...) paste(unclass(x), collapse = " ")

#' Check the shared arguments of results_text().
#' @noRd
.text_args <- function(alpha, labels, digits, markdown) {
  .check_scalar(alpha, "alpha", 0, 1, lower_open = TRUE, upper_open = TRUE)
  .check_scalar(digits, "digits", 0, 10)
  .check_flag(markdown, "markdown")
  if (!is.null(labels) && (!is.character(labels) || is.null(names(labels)) ||
                           any(!nzchar(names(labels)))))
    stop("`labels` must be a named character vector, such as c(sbp = \"systolic pressure\").",
         call. = FALSE)
  invisible()
}

#' @noRd
.as_text <- function(s) structure(s, class = "writR_text")

#' A variable name, or its label.
#' @noRd
.lab_name <- function(v, labels) {
  # NULL uses the labels set in options(writR.labels); character() uses none.
  labels <- labels %||% getOption("writR.labels")
  out <- v
  hit <- !is.na(v) & v %in% names(labels)
  out[hit] <- unname(labels[v[hit]])
  out
}

#' Capitalise the first letter of a sentence.
#' @noRd
.cap <- function(s) paste0(toupper(substr(s, 1L, 1L)), substring(s, 2L))

#' The subject of a sentence: a label is capitalised, a variable name is left
#' as it is written in the data ("sbp_post", not "Sbp_post").
#' @noRd
.subject <- function(v, labels) {
  labels <- labels %||% getOption("writR.labels")
  # Names without a label stay exactly as in the data ("bmi", not "Bmi").
  if (!is.na(v) && v %in% names(labels)) .cap(unname(labels[v])) else v
}

#' A p value as text, with its symbol.
#' @noRd
.p_text <- function(p, markdown) {
  paste(if (markdown) "*p*" else "p", style_p(p))
}

#' Labels of the terms of an ANOVA, as in print().
#' @noRd
.aov_labels <- function(x, markdown) {
  vapply(seq_len(nrow(x)), function(i) {
    r <- .new_result("aov", y = x$y[i], x = x$x[i], statistic = x$statistic[i],
                     df = x$df[i], df.error = x$df.error[i], p.value = x$p.value[i],
                     method = "ANOVA",
                     es = list(estimate = x$estimate[i], conf.level = x$conf.level[i],
                               conf.low = x$conf.low[i], conf.high = x$conf.high[i]),
                     effectsize = x$effectsize[i], n_obs = x$n_obs[i])
    lablr(r, markdown = markdown)$full
  }, "")
}

#' Descriptive statistics of a vector in the style of the test.
#' @noRd
.desc_text <- function(v, type, digits, markdown) {
  v <- v[!is.na(v)]
  if (length(v) < 2L) return(NA_character_)
  cent_disp(v, type = if (type %in% c("p", "np", "r")) type else "p", k = digits,
            markdown = markdown)
}

#' The centre a test compares: mean, median or trimmed mean.
#' @noRd
.centre <- function(v, type) {
  v <- v[!is.na(v)]
  switch(type, np = stats::median(v), r = mean(v, trim = 0.2), mean(v))
}

#' The sentence of one result.
#' @noRd
.result_sentence <- function(x, alpha, labels, digits, markdown, sig = NULL) {
  info <- attr(x, "info") %||% list()
  lab <- lablr(x, markdown = markdown)$full
  sig <- sig %||% (x$p.value < alpha)
  y <- .lab_name(x$y, labels)
  g <- .lab_name(x$x, labels)
  Y <- .subject(x$y, labels)
  G <- .subject(x$x, labels)
  type <- info$type %||% "p"
  d <- attr(x, "data")
  switch(info$kind %||% "",
    one = {
      mu <- format(info$test_value)
      desc <- .desc_text(d$y, type, digits, markdown)
      dir <- if (.centre(d$y, type) > info$test_value) "higher" else "lower"
      if (sig) sprintf("%s (%s) was significantly %s than %s, %s.", Y, desc, dir, mu, lab)
      else sprintf("%s (%s) did not differ significantly from %s, %s.", Y, desc, mu, lab)
    },
    two = {
      lv <- info$levels
      vals <- split(d[[x$y]], d[[x$x]])[lv]
      desc <- vapply(vals, .desc_text, "", type = type, digits = digits, markdown = markdown)
      cen <- vapply(vals, .centre, 0, type = type)
      if (isTRUE(info$paired)) {
        # Repeated measures read as a change from the first level to the second.
        dir <- if (cen[2L] > cen[1L]) "increased" else "decreased"
        return(if (sig) sprintf("%s %s significantly from %s (%s) to %s (%s), %s.",
                                Y, dir, lv[1L], desc[1L], lv[2L], desc[2L], lab)
               else sprintf("%s did not change significantly from %s (%s) to %s (%s), %s.",
                            Y, lv[1L], desc[1L], lv[2L], desc[2L], lab))
      }
      prep <- "in"
      if (sig) {
        hi <- which.max(cen)
        lo <- 3L - hi
        sprintf("%s was significantly higher %s %s (%s) than %s %s (%s), %s.",
                Y, prep, lv[hi], desc[hi], prep, lv[lo], desc[lo], lab)
      } else {
        sprintf("%s did not differ significantly between %s (%s) and %s (%s), %s.",
                Y, lv[1L], desc[1L], lv[2L], desc[2L], lab)
      }
    },
    k = {
      lv <- info$levels
      vals <- split(d[[x$y]], d[[x$x]])[lv]
      desc <- vapply(vals, .desc_text, "", type = type, digits = digits, markdown = markdown)
      groups <- paste(sprintf("%s: %s", lv, desc), collapse = "; ")
      verb <- if (isTRUE(info$paired)) c("changed significantly", "did not change significantly")
              else c("differed significantly", "did not differ significantly")
      sprintf("%s %s across the levels of %s (%s), %s.", Y, if (sig) verb[1L] else verb[2L],
              g, groups, lab)
    },
    corr = {
      if (sig) sprintf("%s and %s were significantly %s correlated, %s.", G, y,
                       if (x$estimate > 0) "positively" else "negatively", lab)
      else sprintf("%s and %s were not significantly correlated, %s.", G, y, lab)
    },
    contingency = {
      if (is.na(x$y))
        sprintf("The proportions of %s %s the expected proportions, %s.", g,
                if (sig) "differed significantly from" else "did not differ significantly from",
                lab)
      else if (isTRUE(info$paired)) {
        tb <- d
        verb <- if (sig) "changed significantly" else "did not change significantly"
        if (is.table(tb) && length(dim(tb)) == 2L && nrow(tb) == 2L && ncol(tb) == 2L &&
            identical(rownames(tb), colnames(tb))) {
          pc <- function(v) sprintf("%s%%", formatC(100 * v, digits = digits, format = "f"))
          return(sprintf("The proportion of %s %s from %s in %s to %s in %s, %s.",
                         rownames(tb)[1L], verb, pc(sum(tb[1L, ]) / sum(tb)), g,
                         pc(sum(tb[, 1L]) / sum(tb)), y, lab))
        }
        sprintf("The proportions %s from %s to %s, %s.", verb, g, y, lab)
      }
      else sprintf("%s %s associated with %s, %s.", G,
                   if (sig) "was significantly" else "was not significantly", y, lab)
    },
    equivalence = {
      b <- info$bounds
      what <- switch(info$design,
                     one = sprintf("the mean of %s and %s", y, format(info$test_value)),
                     sprintf("%s between %s and %s", y, info$levels[1L] %||% "the two levels",
                             info$levels[2L] %||% ""))
      bounds <- sprintf("[%s, %s]", .fmt(b[1L], 2), .fmt(b[2L], 2))
      if (isTRUE(info$equivalent))
        sprintf("The difference in %s lay within the equivalence bounds %s, so equivalence was shown, %s.",
                what, bounds, lab)
      else
        sprintf("Equivalence was not shown for the difference in %s: the %s%% confidence interval was not inside the bounds %s, %s.",
                what, format(100 * x$conf.level), bounds, lab)
    },
    sprintf("%s: %s.", Y, lab)
  )
}

#' Post-hoc comparisons as a sentence.
#' @noRd
.pairs_sentence <- function(x, intro, alpha, markdown) {
  p <- x$p.adjusted
  sig <- p < alpha
  adj <- x$p.adjust.method[1L]
  adj_txt <- if (grepl("^none", adj)) "" else sprintf(" (%s adjustment)", .adj_name(adj))
  pairs <- sprintf("%s and %s", x$group1, x$group2)
  ptxt <- vapply(p, .p_text, "", markdown = markdown)
  if ("by" %in% names(x)) ptxt <- sprintf("%s, %s", x$by, ptxt)
  if (!any(sig))
    return(.as_text(sprintf("%s%s found no pair of levels that differed significantly (smallest adjusted %s).",
                            intro, adj_txt, .p_text(min(p), markdown))))
  s <- sprintf("%s%s showed significant differences between %s.", intro, adj_txt,
               .and(sprintf("%s (%s)", pairs[sig], ptxt[sig])))
  if (any(!sig))
    s <- c(s, sprintf("The other %s did not differ significantly.",
                      if (sum(!sig) == 1L) "pair" else sprintf("%d pairs", sum(!sig))))
  .as_text(s)
}
