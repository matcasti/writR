#' Internal helpers: argument checks, column checks and small utilities.
#' @noRd
NULL

`%||%` <- function(a, b) if (is.null(a)) b else a

#' Assert a single finite number inside an interval.
#' @noRd
.check_scalar <- function(x, name, lower = -Inf, upper = Inf,
                          lower_open = FALSE, upper_open = FALSE) {
  ok <- is.numeric(x) && length(x) == 1L && is.finite(x) &&
    (if (lower_open) x > lower else x >= lower) &&
    (if (upper_open) x < upper else x <= upper)
  if (!ok)
    stop(sprintf("`%s` must be a single finite number in %s%g, %g%s.", name,
                 if (lower_open) "(" else "[", lower, upper,
                 if (upper_open) ")" else "]"), call. = FALSE)
  invisible(x)
}

#' Assert a single TRUE/FALSE value.
#' @noRd
.check_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x))
    stop(sprintf("`%s` must be TRUE or FALSE.", name), call. = FALSE)
  invisible(x)
}

#' Closest allowed name to a misspelled one, or NA when none is close.
#' @noRd
.closest <- function(x, choices) {
  if (!length(choices) || !is.character(x) || length(x) != 1L || is.na(x)) return(NA_character_)
  d <- utils::adist(x, choices, ignore.case = TRUE)[1L, ]
  if (min(d) <= max(2L, nchar(x) %/% 3L)) choices[which.min(d)] else NA_character_
}

#' " (did you mean `y`?)" for a misspelled name, or "".
#' @noRd
.did_you_mean <- function(x, choices) {
  best <- .closest(x, choices)
  if (is.na(best)) "" else sprintf(" Did you mean \"%s\"?", best)
}

#' Match a single string against its allowed values, with a helpful error.
#' @noRd
.check_choice <- function(x, name, choices) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !x %in% choices)
    stop(sprintf("`%s` must be one of %s.%s", name,
                 paste0("\"", choices, "\"", collapse = ", "),
                 .did_you_mean(x, choices)), call. = FALSE)
  invisible(x)
}

#' Assert that the named columns exist in `data`.
#' @noRd
.check_columns <- function(data, cols, arg) {
  if (!is.data.frame(data))
    stop("`data` must be a data frame.", call. = FALSE)
  if (!length(cols))
    stop(sprintf("`%s` must name a column of `data`.", arg), call. = FALSE)
  miss <- setdiff(cols, names(data))
  if (length(miss))
    stop(sprintf("`%s` names a column that is not in `data`: %s.%s", arg,
                 paste0("\"", miss, "\"", collapse = ", "),
                 .did_you_mean(miss[1L], names(data))), call. = FALSE)
  invisible(cols)
}

#' Assert that a response is numeric.
#' @noRd
.check_numeric <- function(v, name) {
  if (!is.numeric(v))
    stop(sprintf("The response \"%s\" must be numeric, not %s.", name, class(v)[1L]),
         call. = FALSE)
  invisible(v)
}

#' Map the `type` argument to a test family.
#'
#' `"p"` parametric, `"np"` non-parametric, `"r"` robust, and `"auto"` (or a
#' missing or NULL value) for automatic selection from the assumption checks.
#' The full words (`"parametric"`, `"nonparametric"`, `"robust"`) are accepted
#' too.
#' @noRd
.resolve_type <- function(type) {
  if (is.null(type)) return("auto")
  if (!is.character(type) || length(type) != 1L || is.na(type))
    stop("`type` must be one of \"auto\", \"p\", \"np\" or \"r\".", call. = FALSE)
  type <- tolower(type)
  long <- c(parametric = "p", nonparametric = "np", "non-parametric" = "np", robust = "r")
  if (type %in% names(long)) type <- long[[type]]
  .check_choice(type, "type", c("auto", "p", "np", "r"))
}

#' Warn about arguments a function does not use, suggesting the closest name.
#'
#' Called as `.check_dots(..., .fn = "name")` from inside a function with `...`.
#' @noRd
.check_dots <- function(..., .fn) {
  nm <- names(substitute(list(...)))[-1]
  nm <- nm[!is.na(nm) & nzchar(nm)]
  if (!length(nm)) return(invisible(NULL))
  allowed <- setdiff(names(formals(sys.function(sys.parent()))), "...")
  retired <- c(markdown = "it was removed in version 2.0.0; use `lablr(result, markdown = TRUE)`",
               is_spherical = "it was replaced by `sphericity` in version 2.0.0",
               adjust = "it was replaced by `sphericity` in version 2.0.0",
               internal = "it was removed in version 2.0.0")
  parts <- vapply(nm, function(a) {
    if (a %in% names(retired) && !a %in% allowed)
      return(sprintf("`%s` (%s)", a, retired[[a]]))
    d <- if (length(allowed)) utils::adist(a, allowed, ignore.case = TRUE)[1, ] else Inf
    if (min(d) <= max(2, nchar(a) %/% 3))
      sprintf("`%s` (did you mean `%s`?)", a, allowed[which.min(d)])
    else sprintf("`%s`", a)
  }, character(1))
  warning(sprintf("`%s()` ignored unknown argument(s): %s.", .fn,
                  paste(parts, collapse = ", ")), call. = FALSE)
  invisible(NULL)
}

#' Sphericity choice from the version 1 arguments `is_spherical` and `adjust`.
#'
#' Old scripts keep their behaviour: `is_spherical = TRUE` means no
#' correction, `adjust` starting with "g" or "h" the Greenhouse-Geisser or
#' Huynh-Feldt correction, and `is_spherical = FALSE` alone the
#' Greenhouse-Geisser correction.
#' @noRd
.v1_sphericity <- function(dots, sphericity, fn) {
  if (is.null(dots$is_spherical) && is.null(dots$adjust)) return(sphericity)
  old <- if (!is.null(dots$adjust)) "adjust" else "is_spherical"
  lifecycle::deprecate_warn("2.0.0", sprintf("%s(%s)", fn, old),
                            sprintf("%s(sphericity)", fn), user_env = parent.frame(2L))
  if (isTRUE(dots$is_spherical)) return("none")
  adj <- tolower(substr(as.character(dots$adjust %||% "g"), 1L, 1L))
  if (identical(adj, "h")) "HF" else "GG"
}

#' Effect-size code from the `effsize.type` argument of two-group tests.
#' @noRd
.es_two <- function(effsize.type) {
  e <- tolower(effsize.type)
  if (e %in% c("unbiased", "g", "hedges")) return("g")
  if (e %in% c("biased", "d", "cohen")) return("d")
  stop("`effsize.type` must be \"unbiased\" (Hedges' g) or \"biased\" (Cohen's d).",
       call. = FALSE)
}

#' Effect-size code from the `effsize.type` argument of ANOVA-type tests.
#' @noRd
.es_k <- function(effsize.type) {
  e <- tolower(effsize.type)
  if (e %in% c("unbiased", "omega")) return("omega")
  if (e %in% c("biased", "eta")) return("eta")
  stop("`effsize.type` must be \"unbiased\" (omega squared) or \"biased\" (eta squared).",
       call. = FALSE)
}

#' The estimate of an effectsize result (its first numeric column that is not a CI).
#' @noRd
.es_value <- function(es) {
  keep <- vapply(es, is.numeric, NA) & !names(es) %in% c("CI", "CI_low", "CI_high")
  as.numeric(es[[which(keep)[1L]]])[1L]
}

#' Pull estimate and CI out of an effectsize data frame.
#' @noRd
.es_parts <- function(es, conf.level) {
  list(estimate = .es_value(es), conf.level = conf.level,
       conf.low = as.numeric(es$CI_low)[1L], conf.high = as.numeric(es$CI_high)[1L])
}

#' Empty effect size (for tests that have none).
#' @noRd
.es_none <- function(conf.level) {
  list(estimate = NA_real_, conf.level = conf.level,
       conf.low = NA_real_, conf.high = NA_real_)
}

#' Run an expression, silencing the messages and warnings of the packages
#' we call (their content is reported through our own checks instead).
#' @noRd
.quiet <- function(expr) suppressWarnings(suppressMessages(expr))

#' Column names from an argument written with or without quotes.
#'
#' Accepts a bare name (`arm`), a character vector (`"arm"`,
#' `c("age", "bmi")`), names inside `c()` (`c(age, bmi)`), a range of
#' adjacent columns (`age:bmi`) and variables that hold names. A bare name
#' that is a column of `data` is taken as that column; anything else is
#' evaluated where the function was called.
#' @noRd
.select_cols <- function(expr, data, env, arg) {
  if (is.null(expr)) return(NULL)
  nms <- names(data)
  if (is.symbol(expr) && as.character(expr) %in% nms) return(as.character(expr))
  if (is.call(expr) && identical(expr[[1L]], as.name("c")))
    return(unlist(lapply(as.list(expr)[-1L], .select_cols, data = data, env = env, arg = arg)))
  if (is.call(expr) && identical(expr[[1L]], as.name(":")) && length(expr) == 3L) {
    ends <- vapply(as.list(expr)[2:3], function(e)
      if (is.symbol(e) || is.character(e)) as.character(e) else NA_character_, "")
    if (all(ends %in% nms)) {
      i <- match(ends, nms)
      return(nms[i[1L]:i[2L]])
    }
  }
  val <- tryCatch(eval(expr, env), error = function(e) {
    if (is.symbol(expr))
      stop(sprintf("`%s` names a column that is not in `data`: \"%s\".%s", arg,
                   as.character(expr), .did_you_mean(as.character(expr), nms)), call. = FALSE)
    stop(e)
  })
  if (is.null(val)) return(NULL)
  if (!is.character(val))
    stop(sprintf("`%s` must name columns of `data`, with or without quotes.", arg), call. = FALSE)
  val
}

#' A test's name as it reads in a table: "Two-sample t-test", not
#' "Two Sample t-test".
#' @noRd
.test_name <- function(m) {
  m <- gsub("^(One|Two) [Ss]ample ", "\\1-sample ", m)
  m <- gsub(" (One|Two) Sample ", " \\L\\1-sample ", m, perl = TRUE)
  m <- sub("^Pearson's Chi-squared test with Yates' continuity correction$",
           "Chi-squared test (Yates' correction)", m)
  m <- sub("^Pearson's Chi-squared test$", "Chi-squared test", m)
  m <- sub("^Fisher's Exact Test for Count Data$", "Fisher's exact test", m)
  m <- sub("^McNemar's Chi-squared test with continuity correction$",
           "McNemar's test (continuity correction)", m)
  m <- sub("^McNemar's Chi-squared test$", "McNemar's test", m)
  sub(" with continuity correction$", "", m)
}
