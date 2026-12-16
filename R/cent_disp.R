#' Centre and dispersion as text
#'
#' Writes the centre and spread of a numeric vector as report-ready text, for
#' example `M = 5.8, SD = 0.8`.
#'
#' With `type = "auto"` (default) the Shapiro-Wilk test decides: the mean and
#' standard deviation for normal-looking data, the median and interquartile
#' range otherwise. `type = "r"` gives the 20% trimmed mean and the winsorized
#' standard deviation. A custom template (`str.a`) can call any function by
#' name inside braces, such as `"{mean} ({sd})"`.
#'
#' @param x A numeric vector. Missing values are dropped.
#' @param type `"auto"` (default), `"p"` (mean and SD), `"np"` (median and
#'   IQR), `"r"` (trimmed mean and winsorized SD) or `"custom"` (used when
#'   `str.a` is given).
#' @param str.a A template with function names in braces, such as
#'   `"{median} [{IQR}]"`. Each function receives `x`.
#' @param k Number of decimals. Default `1`.
#' @param markdown `TRUE` (default) writes the symbols in italics for
#'   R Markdown or Quarto.
#'
#' @returns A character string.
#'
#' @seealso [desc_table()] for every group of a data frame, [lablr()] for tests.
#'
#' @examples
#' cent_disp(iris$Sepal.Length)
#' cent_disp(iris$Sepal.Length, type = "np", markdown = FALSE)
#' cent_disp(iris$Sepal.Length, str.a = "{mean} ({sd})", k = 2)
#' @export
cent_disp <- function(x,
                      type = if (is.null(str.a)) "auto" else "custom",
                      str.a = NULL,
                      k = 1,
                      markdown = TRUE) {
  if (!is.numeric(x)) stop("`x` must be numeric.", call. = FALSE)
  .check_flag(markdown, "markdown")
  .check_scalar(k, "k", 0, 10)
  .check_choice(type, "type", c("auto", "p", "np", "r", "custom"))
  x <- x[!is.na(x)]
  if (!length(x)) stop("`x` has no non-missing values.", call. = FALSE)
  fmt <- function(v) formatC(v, format = "f", digits = k)

  if (type == "custom") {
    if (!is.character(str.a) || length(str.a) != 1L)
      stop("`str.a` must be a single string, such as \"{mean} ({sd})\".", call. = FALSE)
    funs <- regmatches(str.a, gregexpr("\\{[^}]+\\}", str.a))[[1L]]
    out <- str.a
    for (f in unique(funs)) {
      fun <- match.fun(gsub("[{}]", "", f))
      out <- gsub(f, fmt(fun(x)), out, fixed = TRUE)
    }
    return(out)
  }
  if (type == "auto") type <- if (is_normal(x)) "p" else "np"
  s <- switch(type,
              p = list(mean(x), stats::sd(x), "M", .tr("SD", "DE")),
              np = list(stats::median(x), stats::IQR(x), "Mdn", .tr("IQR", "RIC")),
              r = list(mean(x, trim = 0.2), sqrt(.winvar(x, 0.2)), "M_tr", .tr("SD_w", "DE_w")))
  lab <- if (markdown) paste0("*", c(s[[3L]], s[[4L]]), "*") else c(s[[3L]], s[[4L]])
  paste0(lab[1L], " = ", fmt(s[[1L]]), ", ", lab[2L], " = ", fmt(s[[2L]]))
}
