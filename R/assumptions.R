#' Check normality
#'
#' Tests whether a numeric sample looks normally distributed, which is how
#' writR decides between a parametric and a non-parametric test. By default
#' it runs the Shapiro-Wilk test and returns `TRUE` when its p value is above
#' `alpha`.
#'
#' The Shapiro-Wilk test needs between 3 and 5000 values that are not all
#' equal. Outside that range `is_normal()` cannot test and returns `FALSE`
#' for fewer than 3 values or constant values (a mean-based test would not be
#' sensible), and `TRUE` above 5000 values, where the sampling distribution
#' of the mean is close to normal whatever the shape of the data.
#'
#' @param x Numeric vector, with or without missing values (they are removed).
#' @param alpha Significance level used to reject normality (default 0.05).
#' @param test Optional function of one numeric vector that returns a single
#'   p value, to use instead of the Shapiro-Wilk test.
#'
#' @returns A single `TRUE` or `FALSE`.
#'
#' @seealso [is_var_equal()] for the variance check, [check_assumptions()] to
#'   see every check that an automatic test selection makes.
#'
#' @references Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance
#'   test for normality (complete samples). *Biometrika*, 52(3-4), 591-611.
#'   \doi{10.1093/biomet/52.3-4.591}
#'
#' @examples
#' set.seed(1)
#' is_normal(rnorm(40))
#' is_normal(rexp(40))
#'
#' # Any other test that returns a p value
#' is_normal(rexp(40), test = function(v) ks.test(scale(v), "pnorm")$p.value)
#' @export
is_normal <- function(x, alpha = 0.05, test) {
  .check_scalar(alpha, "alpha", 0, 1, lower_open = TRUE, upper_open = TRUE)
  if (!missing(test)) {
    if (!is.function(test)) stop("`test` must be a function returning a p value.", call. = FALSE)
    x <- x[!is.na(x)]
    return(isTRUE(test(x) > alpha))
  }
  res <- .normality(x)
  if (is.na(res$p.value)) return(res$decision)
  res$p.value > alpha
}

#' Shapiro-Wilk test with the edge cases handled.
#' Returns statistic, p value, n, the decision used when the test cannot run,
#' and a note saying why.
#' @noRd
.normality <- function(x, alpha = 0.05) {
  x <- x[!is.na(x)]
  n <- length(x)
  out <- list(statistic = NA_real_, p.value = NA_real_, n = n, decision = NA, note = NA_character_)
  if (n < 3L) {
    out$decision <- FALSE
    out$note <- "fewer than 3 values"
  } else if (n > 5000L) {
    out$decision <- TRUE
    out$note <- "more than 5000 values (normal approximation of the mean)"
  } else if (diff(range(x)) == 0) {
    out$decision <- FALSE
    out$note <- "all values are equal"
  } else {
    sw <- stats::shapiro.test(x)
    out$statistic <- unname(sw$statistic)
    out$p.value <- sw$p.value
    out$decision <- sw$p.value > alpha
  }
  out
}

#' Check homogeneity of variances
#'
#' Tests whether two or more groups have the same variance, which writR uses
#' to choose between Student's and Welch's t-test (or Fisher's and Welch's
#' ANOVA). The default is Levene's test centred on the median (the
#' Brown-Forsythe variant), which stays valid when the data are not normal.
#'
#' @param y Numeric response.
#' @param x Grouping factor of the same length as `y`.
#' @param alpha Significance level used to reject equal variances (default 0.05).
#' @param test Which test to use: `"levene"` (default), `"bartlett"` or
#'   `"fligner"` (Fligner-Killeen). Only the first letter is needed.
#' @param center Function giving the centre of each group in Levene's test.
#'   `median` (the default) gives the Brown-Forsythe test, `mean` the
#'   original Levene test.
#'
#' @details Bartlett's test is more powerful when the data are normal but
#'   very sensitive to non-normality, which is why it is not the default (see
#'   the FAQ on the package website).
#'
#' @returns A single `TRUE` (variances can be treated as equal) or `FALSE`.
#'
#' @seealso [is_normal()], [check_assumptions()].
#'
#' @references Levene, H. (1960). Robust tests for equality of variances. In
#'   I. Olkin (Ed.), *Contributions to probability and statistics* (pp.
#'   278-292). Stanford University Press.
#'
#'   Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of
#'   variances. *Journal of the American Statistical Association*, 69(346),
#'   364-367. \doi{10.1080/01621459.1974.10482955}
#'
#' @examples
#' is_var_equal(PlantGrowth$weight, PlantGrowth$group)
#' is_var_equal(PlantGrowth$weight, PlantGrowth$group, test = "bartlett")
#' is_var_equal(InsectSprays$count, InsectSprays$spray)
#' @export
is_var_equal <- function(y, x, alpha = 0.05, test = "levene", center = stats::median) {
  .check_scalar(alpha, "alpha", 0, 1, lower_open = TRUE, upper_open = TRUE)
  res <- .variance_test(y, x, test = test, center = center)
  isTRUE(res$p.value > alpha)
}

#' @rdname is_var_equal
#' @description `is_var.equal()` is the name used up to version 1; it still
#'   works and calls `is_var_equal()`.
#' @export
is_var.equal <- function(y, x, alpha = 0.05, test = "levene", center = stats::median) {
  lifecycle::deprecate_soft("2.0.0", "is_var.equal()", "is_var_equal()")
  is_var_equal(y, x, alpha = alpha, test = test, center = center)
}

#' Variance test returning name, statistic, df and p value.
#' @noRd
.variance_test <- function(y, x, test = "levene", center = stats::median) {
  if (!is.character(test) || length(test) != 1L || !nzchar(test))
    stop("`test` must be \"levene\", \"bartlett\" or \"fligner\".", call. = FALSE)
  ok <- stats::complete.cases(y, x)
  y <- y[ok]
  x <- droplevels(factor(x[ok]))
  first <- substr(tolower(test), 1L, 1L)
  if (first == "l") {
    cen <- tapply(y, x, center)
    dev <- abs(y - cen[as.character(x)])
    if (all(dev == 0))
      return(list(test = "Levene", statistic = NA_real_, df = NA_real_, p.value = 1))
    a <- stats::anova(stats::lm(dev ~ x))
    centre <- if (identical(center, stats::median)) "median" else "mean"
    list(test = paste0("Levene's test (centred on the ", centre, ")"),
         statistic = a[["F value"]][1L], df = c(a$Df[1L], a$Df[2L]), p.value = a[["Pr(>F)"]][1L])
  } else if (first == "b") {
    b <- stats::bartlett.test(y, x)
    list(test = "Bartlett's test", statistic = unname(b$statistic), df = unname(b$parameter),
         p.value = b$p.value)
  } else if (first == "f") {
    f <- stats::fligner.test(y, x)
    list(test = "Fligner-Killeen test", statistic = unname(f$statistic), df = unname(f$parameter),
         p.value = f$p.value)
  } else {
    stop("`test` must be \"levene\", \"bartlett\" or \"fligner\".", call. = FALSE)
  }
}

#' Check the assumptions behind a group comparison
#'
#' Runs the checks that the automatic test selection of [two_sample()],
#' [k_sample()] and [one_sample()] relies on, and returns them as a table:
#' normality in each group (Shapiro-Wilk), equality of variances between
#' independent groups (Levene's test centred on the median) and, for three
#' or more repeated measures, sphericity (Mauchly's test).
#'
#' Every result of writR keeps this table, so that the choice of test can be
#' audited later with `check_assumptions(result)` (or
#' `attr(result, "assumptions")`) or explained with [methods_text()]. For
#' models ([linear_reg()], [mixed_reg()], [nonlinear_reg()]) this is the way
#' to see the full checks behind the one-line summary that `print()` shows.
#'
#' @inheritParams two_sample
#' @param data A data frame, or a result of writR to show the checks it
#'   kept (then `x` and `y` are left out).
#' @param alpha Significance level of the checks (default 0.05).
#'
#' @returns A `data.table` with one row per check and the columns `check`
#'   (`"normality"`, `"variance"` or `"sphericity"`), `group`, `test`,
#'   `statistic`, `p.value`, `met` (logical) and `note`.
#'
#' @seealso [is_normal()], [is_var_equal()], [sphericity_check()], and
#'   [methods_text()] to turn the checks into a sentence.
#'
#' @references Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance
#'   test for normality (complete samples). *Biometrika*, 52(3-4), 591-611.
#'   \doi{10.1093/biomet/52.3-4.591}
#'
#'   Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of
#'   variances. *Journal of the American Statistical Association*, 69(346),
#'   364-367. \doi{10.1080/01621459.1974.10482955}
#'
#'   Mauchly, J. W. (1940). Significance test for sphericity of a normal
#'   n-variate distribution. *The Annals of Mathematical Statistics*, 11(2),
#'   204-209. \doi{10.1214/aoms/1177731915}
#'
#' @examples
#' check_assumptions(PlantGrowth, group, weight)
#'
#' # Repeated measures: normality of each occasion and sphericity
#' check_assumptions(stroop, time, score, rowid = subject, paired = TRUE)
#'
#' # The checks kept by a result, such as a regression model
#' check_assumptions(linear_reg(mtcars, c(hp, wt), mpg))
#' @export
check_assumptions <- function(data, x, y, rowid = NULL, paired = FALSE,
                              alpha = 0.05, character.only = FALSE) {
  if (!missing(data) && missing(x) && missing(y) && !is.null(attr(data, "assumptions"))) {
    out <- data.table::copy(attr(data, "assumptions"))
    data.table::setattr(out, "alpha", alpha)
    data.table::setattr(out, "class", c("writR_checks", class(out)))
    return(out)
  }
  if (!missing(data) && missing(x) && missing(y) && inherits(data, c("writR_many", "writR_report")) &&
      !is.null(.many_of(data))) {
    # One table of the checks of every variable, as test_many() made them.
    res <- attr(.many_of(data), "results")
    out <- data.table::rbindlist(lapply(names(res), function(v) {
      a <- attr(res[[v]], "assumptions")
      if (is.null(a) || !nrow(a)) return(NULL)
      cbind(data.table::data.table(variable = v), a)
    }), fill = TRUE)
    if (!nrow(out)) stop("These tests were set by `type`, so no assumption checks were made.",
                         call. = FALSE)
    data.table::setattr(out, "alpha", alpha)
    data.table::setattr(out, "class", c("writR_checks", class(out)))
    return(out)
  }
  writr_classes <- c("writR", "writR_reg", "writR_aov", "writR_models", "writR_many", "writR_report",
                     "writR_pairs", "writR_pairwise", "writR_desc")
  if (!missing(data) && inherits(data, writr_classes))
    stop(if (inherits(data, "writR_models"))
           "A comparison keeps no checks of its own: use check_assumptions() on each model."
         else if (inherits(data, c("writR_pairs", "writR_pairwise")))
           "Pairwise comparisons keep no checks of their own: use check_assumptions() on the test of all groups."
         else if (inherits(data, "writR_desc"))
           "A descriptive table makes no tests, so it has no assumption checks."
         else "This result kept no assumption checks.", call. = FALSE)
  x <- deparser(x, character.only)
  x <- .held_cols(x, match.call()$x, data, parent.frame())
  y <- deparser(y, character.only)
  y <- .held_cols(y, match.call()$y, data, parent.frame())
  rowid <- deparser(rowid, character.only)
  rowid <- .held_cols(rowid, match.call()$rowid, data, parent.frame())
  .check_flag(paired, "paired")
  .check_scalar(alpha, "alpha", 0, 1, lower_open = TRUE, upper_open = TRUE)
  data <- clean_data(data, x, y, rowid, paired = paired, character.only = TRUE)
  out <- .assumption_table(data[[y]], data[[x]], paired = paired, rowid = data[["rowid"]],
                           alpha = alpha, variance = !paired, sphericity = paired)
  data.table::setattr(out, "alpha", alpha)
  data.table::setattr(out, "class", c("writR_checks", class(out)))
  out
}

#' @rdname check_assumptions
#' @param ... Not used; misspelled arguments are reported.
#' @export
print.writR_checks <- function(x, ...) {
  .check_dots(..., .fn = "print")
  alpha <- attr(x, "alpha") %||% 0.05
  cat(sprintf("<writR> Assumption checks (alpha = %s)\n", format(alpha)))
  print(.format_checks(x), row.names = FALSE, right = FALSE)
  failed <- unique(x$check[!is.na(x$met) & !x$met])
  cat(" ", if (length(failed)) sprintf("Not met: %s.", .and(failed)) else "All met.", "\n")
  invisible(x)
}

#' The assumption table with rounded statistics and p values, for printing.
#' @noRd
.format_checks <- function(x) {
  out <- data.frame(check = x$check, group = ifelse(is.na(x$group), "", x$group), test = x$test,
             statistic = ifelse(is.na(x$statistic), "", formatC(x$statistic, digits = 3, format = "fg",
                                                              flag = "#")),
             p = ifelse(is.na(x$p.value), "", style_p(x$p.value, relation = FALSE)),
             met = ifelse(is.na(x$met), "", ifelse(x$met, "yes", "no")),
             note = ifelse(is.na(x$note), "", x$note),
             stringsAsFactors = FALSE)
  if (!is.null(x$variable)) out <- cbind(variable = x$variable, out)
  if (all(out$note == "")) out$note <- NULL
  out
}

#' Build the assumption table used by the tests.
#' @noRd
.assumption_table <- function(y, g, paired = FALSE, rowid = NULL, alpha = 0.05,
                              variance = TRUE, sphericity = FALSE) {
  g <- droplevels(factor(g))
  lv <- levels(g)
  rows <- lapply(lv, function(l) {
    r <- .normality(y[g == l], alpha)
    data.table::data.table(check = "normality", group = l, test = "Shapiro-Wilk",
                           statistic = r$statistic, p.value = r$p.value,
                           met = r$decision, note = r$note)
  })
  if (variance && length(lv) >= 2L) {
    v <- .variance_test(y, g)
    rows[[length(rows) + 1L]] <- data.table::data.table(
      check = "variance", group = NA_character_, test = v$test,
      statistic = v$statistic, p.value = v$p.value, met = isTRUE(v$p.value > alpha),
      note = NA_character_)
  }
  if (sphericity && length(lv) >= 3L && !is.null(rowid)) {
    s <- .sphericity(.wide(y, g, rowid))
    rows[[length(rows) + 1L]] <- data.table::data.table(
      check = "sphericity", group = NA_character_, test = "Mauchly",
      statistic = s$W, p.value = s$p.value, met = is.na(s$p.value) || s$p.value > alpha,
      note = sprintf("Greenhouse-Geisser epsilon = %s, Huynh-Feldt epsilon = %s",
                     .fmt(s$gg, 3), .fmt(s$hf, 3)))
  }
  data.table::rbindlist(rows)
}

#' Subjects-by-conditions matrix from long data.
#' @noRd
.wide <- function(y, g, rowid) {
  g <- droplevels(factor(g))
  rowid <- factor(rowid)
  m <- matrix(NA_real_, nlevels(rowid), nlevels(g), dimnames = list(levels(rowid), levels(g)))
  m[cbind(as.integer(rowid), as.integer(g))] <- y
  m[stats::complete.cases(m), , drop = FALSE]
}

#' Mauchly's test and the Greenhouse-Geisser and Huynh-Feldt epsilons of a
#' subjects-by-conditions matrix, from orthonormal contrasts (exact formulas).
#' @noRd
.sphericity <- function(wide) {
  n <- nrow(wide)
  k <- ncol(wide)
  p <- k - 1L
  out <- list(W = NA_real_, p.value = NA_real_, gg = 1, hf = 1)
  if (k < 3L || n <= p) return(out)
  M <- stats::contr.poly(k)                      # k x p, orthonormal columns
  S <- crossprod(M, stats::cov(wide)) %*% M      # covariance of the contrasts
  tr <- sum(diag(S))
  if (!is.finite(tr) || tr <= 0) return(out)
  gg <- tr^2 / (p * sum(S * S))
  hf <- (n * p * gg - 2) / (p * (n - 1 - p * gg))
  # Mauchly's W with the chi-square approximation of Anderson (1958), as in
  # stats::mauchly.test()
  W <- det(S) / (tr / p)^p
  nu <- n - 1
  rho <- 1 - (2 * p^2 + p + 2) / (6 * p * nu)
  w2 <- (p + 2) * (p - 1) * (p - 2) * (2 * p^3 + 6 * p^2 + 3 * p + 2) / (288 * (nu * p * rho)^2)
  z <- -nu * rho * log(W)
  f <- p * (p + 1) / 2 - 1
  pr1 <- stats::pchisq(z, f, lower.tail = FALSE)
  pr2 <- stats::pchisq(z, f + 4, lower.tail = FALSE)
  list(W = W, p.value = if (is.finite(z)) pr1 + w2 * (pr2 - pr1) else NA_real_,
       gg = min(gg, 1), hf = min(hf, 1))
}

#' Choose a sphericity correction
#'
#' Given a repeated measures ANOVA fitted with `afex`, says which correction
#' of the degrees of freedom to apply: `"none"` when Mauchly's test does not
#' reject sphericity, `"HF"` (Huynh-Feldt) when the Greenhouse-Geisser
#' epsilon is above 0.75, and `"GG"` (Greenhouse-Geisser) otherwise, as
#' Girden (1992) recommends.
#'
#' @param model A model fitted with [afex::aov_ez()] (or another `afex`
#'   function) that has at least one within-subjects factor.
#'
#' @returns `"none"`, `"GG"` or `"HF"`.
#'
#' @seealso [aov_r()], which uses it, and [check_assumptions()].
#'
#' @references Mauchly, J. W. (1940). Significance test for sphericity of a
#'   normal n-variate distribution. *The Annals of Mathematical Statistics*,
#'   11(2), 204-209. \doi{10.1214/aoms/1177731915}
#'
#'   Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of
#'   profile data. *Psychometrika*, 24(2), 95-112. \doi{10.1007/BF02289823}
#'
#'   Huynh, H., & Feldt, L. S. (1976). Estimation of the Box correction for
#'   degrees of freedom from sample data in randomized block and split-plot
#'   designs. *Journal of Educational Statistics*, 1(1), 69-82.
#'   \doi{10.3102/10769986001001069}
#'
#'   Girden, E. R. (1992). *ANOVA: Repeated measures*. Sage.
#'
#' @examples
#' \donttest{
#' st <- stroop
#' m <- afex::aov_ez("subject", "score", st, within = "time", between = "gender")
#' sphericity_check(m)
#' }
#' @export
sphericity_check <- function(model) {
  if (!inherits(model, "afex_aov"))
    stop("`model` must be a model fitted with afex (class \"afex_aov\").", call. = FALSE)
  .m <- model$Anova
  if (is.null(.m$SSPE) || any(.m$singular)) return("none")
  p <- mauchly(model)
  if (!length(p) || all(p > 0.05)) return("none")
  gg <- GG(model)
  if (all(gg > 0.75, na.rm = TRUE)) "HF" else "GG"
}

#' Sphericity statistics of an afex model (internal)
#'
#' `mauchly()` returns the p values of Mauchly's test, `GG()` the
#' Greenhouse-Geisser and `HF()` the Huynh-Feldt epsilons, one per
#' within-subjects term with more than one degree of freedom. They are used by
#' [sphericity_check()].
#'
#' @param model A model fitted with `afex`.
#' @param gg Greenhouse-Geisser epsilons, computed when not supplied.
#' @returns A named numeric vector.
#' @keywords internal
#' @name sphericity-internals
mauchly <- function(model) {
  .m <- model$Anova
  pval <- vapply(.m$terms, function(i) {
    SSD <- .m$SSPE[[i]]
    if (is.null(SSD) || nrow(SSD) < 2) return(NA_real_)
    .mauchly_p(solve(crossprod(.m$P[[i]]), SSD), .m$error.df)
  }, 1)
  pval[!is.na(pval)]
}

#' @noRd
.mauchly_p <- function(U, nu) {
  p <- nrow(U)
  logW <- log(det(U)) - p * log(sum(diag(U)) / p)
  rho <- 1 - (2 * p^2 + p + 2) / (6 * p * nu)
  w2 <- (p + 2) * (p - 1) * (p - 2) * (2 * p^3 + 6 * p^2 + 3 * p + 2) / (288 * (nu * p * rho)^2)
  z <- -nu * rho * logW
  f <- p * (p + 1) / 2 - 1
  pr1 <- stats::pchisq(z, f, lower.tail = FALSE)
  pr2 <- stats::pchisq(z, f + 4, lower.tail = FALSE)
  pr1 + w2 * (pr2 - pr1)
}

#' @rdname sphericity-internals
GG <- function(model) {
  .m <- model$Anova
  vapply(.m$terms, function(i) {
    SSPE <- .m$SSPE[[i]]
    P <- .m$P[[i]]
    if (is.null(SSPE) || nrow(SSPE) < 2) return(NA_real_)
    lambda <- eigen(SSPE %*% solve(crossprod(P)), only.values = TRUE)$values
    lambda <- Re(lambda[Re(lambda) > 0])
    p <- nrow(SSPE)
    ((sum(lambda) / p)^2) / (sum(lambda^2) / p)
  }, 1)
}

#' @rdname sphericity-internals
HF <- function(model, gg = NULL) {
  if (!length(gg)) gg <- GG(model)
  .m <- model$Anova
  vapply(.m$terms, function(i) {
    SSPE <- .m$SSPE[[i]]
    if (is.null(SSPE) || nrow(SSPE) < 2) return(NA_real_)
    p <- ncol(.m$P[[i]])
    n <- .m$error.df
    ((n + 1) * p * gg[[i]] - 2) / (p * (n - p * gg[[i]]))
  }, 1)
}

#' Mauchly's test of sphericity, low level
#'
#' `r lifecycle::badge("deprecated")`
#'
#' The internal function of the stats package behind [stats::mauchly.test()],
#' exported by writR up to version 1. Use [stats::mauchly.test()] or
#' [check_assumptions()] instead.
#'
#' @param object Object of class `SSD` or `mlm`.
#' @param ... Further arguments of the stats function: `Sigma`, `T`, `M`, `X`
#'   and `idata`, as in [stats::mauchly.test()].
#'
#' @returns A list with the Greenhouse-Geisser and Huynh-Feldt epsilons, as
#'   returned by the stats package.
#'
#' @seealso [check_assumptions()], [sphericity_check()].
#'
#' @examples
#' wide <- matrix(c(10, 12, 15, 11, 14, 15, 9, 11, 14, 12, 12, 16, 10, 13, 17),
#'                ncol = 3, byrow = TRUE)
#' fit <- lm(wide ~ 1)
#' sphericity(SSD(fit), idata = data.frame(time = factor(1:3)), X = ~1)
#' @export
sphericity <- function(object, ...) {
  lifecycle::deprecate_soft("2.0.0", "sphericity()", "check_assumptions()")
  f <- utils::getFromNamespace("sphericity", "stats")
  f(object, ...)
}
