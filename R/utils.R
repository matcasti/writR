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
  if (is.numeric(v)) {
    inf <- which(is.infinite(v))
    if (length(inf))
      stop(sprintf(paste0("The variable \"%s\" has infinite values (Inf or -Inf) in %s %s. ",
                          "Fix them, or set them to NA to leave those rows out."),
                   name, if (length(inf) == 1L) "row" else "rows", .short_list(inf)),
           call. = FALSE)
    return(invisible(v))
  }
  txt <- trimws(as.character(v[!is.na(v)]))
  txt <- txt[nzchar(txt)]
  isnum <- grepl("^[-+]?([0-9]+([.,][0-9]*)?|[.,][0-9]+)([eE][-+]?[0-9]+)?$", txt)
  hint <- if (.looks_numeric(txt)) {
    odd <- unique(txt[!isnum])
    sprintf(paste0(" It holds numbers stored as text (for example \"%s\")%s. ",
                   "Read the file with read_data(), which turns them into numbers%s."),
            txt[isnum][1L],
            if (length(odd)) sprintf(", along with %s", .short_list(paste0("\"", odd, "\"")))
            else "",
            if (length(odd)) " and lets you mark those other entries as missing with `na`"
            else "")
  } else ""
  stop(sprintf("The response \"%s\" must be numeric, not %s.%s", name, class(v)[1L], hint),
       call. = FALSE)
}

#' Assert that a response is numeric and takes more than one value: with a
#' single value there is nothing to compare, and the tests would return a
#' statistic without a p value or an infinite one.
#' @noRd
.check_response <- function(v, name) {
  .check_numeric(v, name)
  # Fewer than two values are left to the checks of each test.
  v <- v[!is.na(v)]
  if (length(v) >= 2L && length(unique(v)) < 2L)
    stop(sprintf("The response \"%s\" has a single value, so there is nothing to test.", name),
         call. = FALSE)
  invisible(v)
}

#' Whether text holds numbers: at least 80% of its non-empty entries read
#' as numbers (with a dot or a comma as the decimal mark).
#' @noRd
.looks_numeric <- function(txt) {
  isnum <- grepl("^[-+]?([0-9]+([.,][0-9]*)?|[.,][0-9]+)([eE][-+]?[0-9]+)?$", txt)
  length(txt) > 0L && mean(isnum) >= 0.8
}

#' Stop when `x` or `y` is missing, with a hint when a formula was given.
#' @noRd
.stop_xy <- function(xe, fn, roles) {
  if (is.call(xe) && identical(xe[[1L]], as.name("~")) && length(xe) == 3L)
    stop(sprintf(paste0("writR takes the names of the columns, not a formula: ",
                        "write %s(data, x = %s, y = %s)."),
                 fn, deparse1(xe[[3L]]), deparse1(xe[[2L]])), call. = FALSE)
  stop(sprintf("`x` and `y` must both be given: %s.", roles), call. = FALSE)
}

#' Stop when the group and value columns look swapped.
#' @noRd
.check_swapped <- function(data, x, y, fn) {
  if (length(x) != 1L || length(y) != 1L || !all(c(x, y) %in% names(data))) return(invisible())
  xv <- data[[x]]
  yv <- data[[y]]
  if (!is.numeric(xv)) return(invisible())
  nx <- length(unique(xv[!is.na(xv)]))
  ny <- length(unique(yv[!is.na(yv)]))
  # `y` holding text, or few values while `x` has many distinct numbers
  # (half the rows or more), means the value column went to `x`.
  few_y <- !is.numeric(yv) || (ny <= 10L && nx >= 0.5 * sum(!is.na(xv)))
  if (nx > 10L && nx > ny && few_y)
    stop(sprintf(paste0("`x` and `y` look swapped: \"%s\" holds %d different numbers and ",
                        "\"%s\" only %d groups. `x` is the column of groups and `y` ",
                        "the column of values: write %s(data, x = \"%s\", y = \"%s\")."),
                 x, nx, y, ny, if (fn == "two_sample" && ny > 2L) "k_sample" else fn,
                 y, x), call. = FALSE)
  invisible()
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
  .warn_unknown(nm, allowed, .fn)
}

#' Warn that the arguments `nm` are not among `allowed`, suggesting the
#' closest allowed name, as `fn()`.
#' @noRd
.warn_unknown <- function(nm, allowed, .fn) {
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

#' The arguments in `dots` that one of the functions `fns` takes. The others
#' are reported once, as unknown arguments of `fn()` (the function the user
#' called), instead of by each function the call is passed to.
#' @noRd
.known_dots <- function(dots, fns, fn) {
  if (!length(dots)) return(dots)
  nm <- names(dots) %||% rep("", length(dots))
  allowed <- unique(unlist(lapply(fns, function(f) setdiff(names(formals(f)), "..."))))
  bad <- nm[!nm %in% allowed]
  if (length(bad)) .warn_unknown(ifelse(nzchar(bad), bad, "<unnamed>"), allowed, fn)
  dots[nm %in% allowed]
}

#' The arguments in `dots` that the function `f` takes.
#' @noRd
.dots_for <- function(dots, f) dots[names(dots) %in% names(formals(f))]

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
  # `data$col` and `data[["col"]]` name the column `col`.
  if (is.call(expr) && length(expr) == 3L && (identical(expr[[1L]], as.name("$")) ||
                                              identical(expr[[1L]], as.name("[[")))) {
    col <- expr[[3L]]
    if ((is.symbol(col) || is.character(col)) && as.character(col) %in% nms)
      return(as.character(col))
  }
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

#' Columns held in a variable, for the functions that read their arguments
#' with deparser().
#'
#' deparser() turns `v` into "v". When that is not a column of `data` but `v`
#' (as written by the caller, `expr`) evaluates in `env` to a character
#' vector, its value is used instead (`data` can also be the allowed names), so that `corr_test(d, a, v)` with
#' `v <- "b"` reads column "b", as linear_reg() and test_many() do.
#' @noRd
.held_cols <- function(cols, expr, data, env) {
  # `data` is the data frame, or the allowed names themselves (aov_pairs()).
  nms <- tryCatch(if (is.data.frame(data)) names(data) else if (is.character(data)) data,
                  error = function(e) NULL)
  if (!length(cols) || is.null(nms) || all(cols %in% nms)) return(cols)
  if (is.call(expr) && identical(expr[[1L]], as.name("c"))) return(cols)
  if (!is.symbol(expr) && !is.call(expr)) return(cols)
  val <- tryCatch(eval(expr, env), error = function(e) NULL)
  if (is.character(val) && length(val) && !anyNA(val)) val else cols
}

#' A test's name as it reads in a table: "Two-sample t-test", not
#' "Two Sample t-test".
#' @noRd
.test_name <- function(m) {
  if (.in_es()) return(.test_name_es(m))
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

#' The columns to use when `vars` is not given: all but `drop` and the
#' identifiers (text with a different value in each row, or a column named
#' "id" with one), which are kept in the "skipped" attribute.
#' @noRd
.default_vars <- function(data, drop) {
  vars <- setdiff(names(data), drop)
  id <- vapply(vars, function(v) {
    x <- data[[v]]
    x <- x[!is.na(x)]
    n <- length(x)
    n >= 10L && !anyDuplicated(x) &&
      (is.character(x) || is.factor(x) || grepl("(^|[_. ])id$", tolower(v)))
  }, NA)
  structure(vars[!id], skipped = vars[id])
}

#' A note on the identifiers left out of a table.
#' @noRd
.skipped_note <- function(skipped) {
  if (!length(skipped)) return(invisible())
  cat(sprintf("Left out %s (a different value in each row); name %s in `vars` to include %s.\n",
              .short_list(skipped), if (length(skipped) > 1L) "them" else "it",
              if (length(skipped) > 1L) "them" else "it"))
}
