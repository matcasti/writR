#' Choose and run the right test from the data
#'
#' Looks at the design and calls the matching function: [one_sample()] when
#' there is no `x`, [contingency()] when the response is categorical,
#' [two_sample()] for two levels of `x` and [k_sample()] for more. Each of
#' those then checks the assumptions and picks the test (unless you set
#' `type`).
#'
#' @inheritParams k_sample
#' @param x Name of the grouping variable, or `NULL` for a one-sample test.
#' @param y Name of the response. If it is a factor, character or logical
#'   column, a test for categorical data is run.
#' @param ... Further arguments for the function that is called, such as
#'   `test.value` for [one_sample()] or `alternative` for [two_sample()].
#'
#' @returns A `writR` result (see [writR-result]).
#'
#' @seealso The functions it calls, and the article *Choosing a test* on the
#'   package website.
#'
#' @examples
#' autest(ToothGrowth, supp, len)                 # two groups
#' autest(iris, Species, Sepal.Length)            # three groups
#' autest(ToothGrowth, y = len, test.value = 20)  # one sample
#' autest(stroop, time, score, rowid = subject, paired = TRUE)
#' @export
autest <- function(data, x = NULL, y,
                   rowid = NULL,
                   paired = FALSE,
                   type = "auto",
                   character.only = FALSE,
                   ...) {
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(y)) stop("`y` must be given.", call. = FALSE)
  dots <- .known_dots(list(...), list(contingency, one_sample, two_sample, k_sample), "autest")
  x <- deparser(x, character.only)
  x <- .held_cols(x, match.call()$x, data, parent.frame())
  y <- deparser(y, character.only)
  y <- .held_cols(y, match.call()$y, data, parent.frame())
  rowid <- deparser(rowid, character.only)
  rowid <- .held_cols(rowid, match.call()$rowid, data, parent.frame())
  .check_columns(data, y, "y")
  if (length(x)) .check_columns(data, x, "x")
  type <- if (missing(type)) "auto" else type

  if (length(x)) .check_swapped(data, x, y, "autest")
  yv <- data[[y]]
  if (is.factor(yv) || is.character(yv) || is.logical(yv)) {
    ctype <- if (type %in% c("auto", "p", "exact")) type else "auto"
    return(do.call(contingency, c(list(data, if (length(x)) x else y, if (length(x)) y else NULL,
                                       paired = paired, type = ctype, character.only = TRUE),
                                  .dots_for(dots, contingency))))
  }
  if (!length(x))
    return(do.call(one_sample, c(list(data, y, type = type, character.only = TRUE),
                                 .dots_for(dots, one_sample))))
  k <- length(unique(stats::na.omit(data[[x]])))
  f <- if (k == 2L) two_sample else k_sample
  do.call(f, c(list(data, x, y, rowid = rowid, type = type, paired = paired,
                    character.only = TRUE), .dots_for(dots, f)))
}
