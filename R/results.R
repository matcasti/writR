#' The result of a writR test
#'
#' Every test in writR ([one_sample()], [two_sample()], [k_sample()],
#' [rm_anova()], [contingency()] and [autest()]) returns an object of class
#' `writR`: a list with one value per field below, plus attributes that keep
#' what was done, so that the result can be printed, plotted, reported and
#' audited later.
#'
#' @section Fields:
#' \describe{
#'   \item{`y`, `x`}{Names of the response and of the grouping factor.}
#'   \item{`statistic`}{Test statistic (for Wilcoxon tests its natural logarithm, as
#'     reported by [lablr()]).}
#'   \item{`df`, `df.error`}{Degrees of freedom (numerator and denominator for F tests).}
#'   \item{`p.value`}{p value of the test.}
#'   \item{`method`}{Name of the test.}
#'   \item{`alternative`}{Alternative hypothesis, when the test has one.}
#'   \item{`estimate`, `conf.level`, `conf.low`, `conf.high`}{Effect size and
#'     its confidence interval.}
#'   \item{`effectsize`}{Name of the effect size.}
#'   \item{`n_obs`}{Number of observations (subjects, for repeated measures).}
#' }
#'
#' @section Attributes:
#' \describe{
#'   \item{`data`}{The data the test used, after [clean_data()].}
#'   \item{`assumptions`}{The checks behind the choice of test, as returned by
#'     [check_assumptions()] (empty when the test was chosen by the user).}
#'   \item{`info`}{How the test was chosen and run (type, design, corrections).}
#' }
#'
#' @section Methods:
#' `print()`, `summary()`, `plot()`, `as.data.frame()`, [lablr()] for the
#' inline APA text and [methods_text()] for a methods paragraph.
#'
#' @param x,object A `writR` result.
#' @param row.names,optional Passed to [as.data.frame()].
#' @param ... Not used; unknown arguments give a warning.
#'
#' @returns `print()` returns `x` invisibly; `summary()` returns an object
#'   that prints the result with its assumption checks and methods text;
#'   `as.data.frame()` returns a one-row data frame with the fields above.
#'
#' @seealso [lablr()], [methods_text()], [plot.writR()], [check_assumptions()].
#'
#' @examples
#' res <- two_sample(ToothGrowth, supp, len)
#' res
#' as.data.frame(res)
#' summary(res)
#' check_assumptions(res)  # the checks behind the choice of test
#' @name writR-result
NULL

#' Build a writR result.
#' @noRd
.new_result <- function(kind, y, x, statistic, df = NA_real_, df.error = NA_real_,
                        p.value, method, alternative = NA_character_, es, effectsize,
                        n_obs, data = NULL, assumptions = NULL, info = list()) {
  res <- list(
    y = if (length(y)) y else NA_character_,
    x = if (length(x)) x else NA_character_,
    statistic = unname(as.numeric(statistic))[1L],
    df = unname(as.numeric(df))[1L],
    df.error = unname(as.numeric(df.error))[1L],
    p.value = unname(as.numeric(p.value))[1L],
    method = trimws(method),
    alternative = alternative %||% NA_character_,
    estimate = es$estimate,
    conf.level = es$conf.level,
    conf.low = es$conf.low,
    conf.high = es$conf.high,
    effectsize = effectsize,
    n_obs = n_obs
  )
  res <- .at_bound(res)
  if (is.null(assumptions)) assumptions <- .no_checks()
  if (is.null(info$removed) && !is.null(attr(data, "removed"))) info$removed <- attr(data, "removed")
  structure(res, class = c("writR", paste0("writR.", kind), "list"),
            data = data, assumptions = assumptions, info = info)
}

#' An effect size at its bound (a correlation of -1 or 1, an omega squared
#' of 1, a rank-biserial correlation when every difference goes the same
#' way) has an interval that collapses to that bound, which is no interval:
#' it is left out, reported as not estimable, with a message.
#' @noRd
.at_bound <- function(res) {
  est <- res$estimate
  if (is.null(est) || is.na(est) || abs(est) < 1 - 1e-12) return(res)
  if (!isTRUE(.es_symbol(res$effectsize, FALSE)$bounded)) return(res)
  lo <- res$conf.low
  hi <- res$conf.high
  if (!is.na(lo) && !is.na(hi) && abs(hi - lo) > 1e-8) return(res)
  message(sprintf("%s = %s (%s) is at its bound, so its %s%% confidence interval cannot be estimated.",
                  .es_symbol(res$effectsize, FALSE)$symbol, format(round(est)), res$effectsize,
                  format(100 * res$conf.level)))
  res$conf.low <- NA_real_
  res$conf.high <- NA_real_
  res
}

#' An empty assumption table (the test was chosen by the user).
#' @noRd
.no_checks <- function() {
  data.table::data.table(check = character(), group = character(), test = character(),
                         statistic = numeric(), p.value = numeric(), met = logical(),
                         note = character())
}

#' @rdname writR-result
#' @export
print.writR <- function(x, ...) {
  .check_dots(..., .fn = "print")
  info <- attr(x, "info") %||% list()
  cat("<writR>", x$method, "\n")
  what <- if (identical(info$kind, "contingency")) {
    if (is.na(x$y)) x$x else if (isTRUE(info$paired)) sprintf("%s then %s", x$x, x$y)
    else sprintf("%s by %s", x$x, x$y)
  } else if (identical(info$kind, "corr")) sprintf("%s and %s (pairs)", x$x, x$y)
  else if (!is.na(x$x)) sprintf("%s by %s", x$y, x$x) else x$y
  if (!is.null(info$test_value)) what <- sprintf("%s against %s", what, format(info$test_value))
  rm <- .removed_text(info$removed)
  cat(sprintf("  %s, n = %s%s%s\n", what, x$n_obs,
              if (isTRUE(info$paired)) " subjects" else "",
              if (is.null(rm)) "" else sprintf(" (%s)", rm)))
  cat(" ", lablr(x)$full, "\n")
  if (identical(info$kind, "equivalence"))
    cat(sprintf("  %s: the %s%% CI %s the bounds [%s, %s].\n",
                if (info$equivalent) "Equivalent" else "Equivalence not shown",
                format(100 * x$conf.level),
                if (info$equivalent) "lies inside" else "is not inside",
                .fmt(info$bounds[1L], 2), .fmt(info$bounds[2L], 2)))
  if (identical(info$selection, "auto"))
    cat("  Test chosen from the assumption checks: see summary() or methods_text().\n")
  if (identical(info$selection, "consistent"))
    cat("  Rank-based test used to match the other variables (consistent = TRUE); see summary().\n")
  invisible(x)
}

#' @rdname writR-result
#' @export
summary.writR <- function(object, ...) {
  .check_dots(..., .fn = "summary")
  structure(list(result = object, table = as.data.frame(object),
                 assumptions = attr(object, "assumptions"),
                 methods = methods_text(object, software = FALSE)),
            class = "summary.writR")
}

#' @export
print.summary.writR <- function(x, ...) {
  cat("<writR>", x$result$method, "\n\n")
  tb <- x$table[, !vapply(x$table, function(v) all(is.na(v)), NA), drop = FALSE]
  num <- vapply(tb, is.numeric, NA) & names(tb) != "p.value"
  tb[num] <- lapply(tb[num], signif, 4)
  if (!is.null(tb$p.value)) tb$p.value <- style_p(tb$p.value, relation = FALSE)
  print(tb, row.names = FALSE)
  if (nrow(x$assumptions)) {
    cat("\nAssumption checks\n")
    print(.format_checks(x$assumptions), row.names = FALSE, right = FALSE)
  }
  cat("\nReport:", lablr(x$result)$full, "\n")
  cat("\nMethods:", x$methods$text, "\n")
  invisible(x)
}

#' @rdname writR-result
#' @export
as.data.frame.writR <- function(x, row.names = NULL, optional = FALSE, ...) {
  .check_dots(..., .fn = "as.data.frame")
  as.data.frame(unclass(x)[.result_fields], row.names = row.names, optional = optional,
                stringsAsFactors = FALSE)
}

#' Field names of a result, in order.
#' @noRd
.result_fields <- c("y", "x", "statistic", "df", "df.error", "p.value", "method",
                    "alternative", "estimate", "conf.level", "conf.low", "conf.high",
                    "effectsize", "n_obs")
