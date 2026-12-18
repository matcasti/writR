#' Correlation between two numeric variables
#'
#' Tests the association between two numeric variables and reports the
#' correlation coefficient with its confidence interval, in the same result
#' format as the other tests of the package.
#'
#' | `type` | Test | Coefficient | Confidence interval |
#' |---|---|---|---|
#' | `"p"` | Pearson's t test | Pearson's r | Fisher's z (exact under normality) |
#' | `"np"` | Spearman's (or Kendall's) rank test | rho (or tau) | Fisher's z with the Bonett-Wright (or Fieller) variance |
#' | `"r"` | Percentage bend test | percentage bend r | Percentile bootstrap |
#'
#' With `type = "auto"` (default) both variables are checked with the
#' Shapiro-Wilk test: Pearson's correlation is used when neither departs from
#' normality, and Spearman's otherwise.
#'
#' Spearman's and Kendall's p values are exact for small samples without ties
#' (as in [stats::cor.test()]); the statistic is then Spearman's S or
#' Kendall's T, and the standard normal z otherwise. The confidence interval
#' is always two-sided, also for a one-sided test.
#'
#' @param data A data frame.
#' @param x,y The two numeric variables, as bare names or (with
#'   `character.only = TRUE`) as strings.
#' @param type `"auto"` (default), `"p"` (parametric), `"np"` (rank based) or
#'   `"r"` (robust). Longer spellings such as `"parametric"` are accepted.
#' @param rank.method For `type = "np"`: `"spearman"` (default) or `"kendall"`.
#' @param beta Bending constant of the percentage bend correlation, between 0
#'   and 0.5. Default `0.2`.
#' @param nboot Bootstrap samples for the confidence interval of the
#'   percentage bend correlation. Default `1000`, as in the other tests.
#' @param alternative `"two.sided"` (default), `"greater"` (positive
#'   association) or `"less"` (negative association).
#' @param conf.level Confidence level of the interval. Default `0.95`.
#' @param character.only `TRUE` to give `x` and `y` as strings.
#' @param ... Not used; misspelled arguments are reported.
#'
#' @returns A [writR result][writR-result]. `statistic` is t (Pearson,
#'   percentage bend), S (Spearman), T or z (Kendall); `estimate` is the
#'   correlation and `attr(, "data")` holds the complete pairs.
#'
#' @seealso [corr_matrix()] for every pair of several variables,
#'   [simulate_correlation()] for practice data, [lablr()], [plot.writR()].
#'
#' @references Pearson, K. (1895). Notes on regression and inheritance in the
#'   case of two parents. *Proceedings of the Royal Society of London*, 58,
#'   240-242. \doi{10.1098/rspl.1895.0041}
#'
#'   Spearman, C. (1904). The proof and measurement of association between two
#'   things. *The American Journal of Psychology*, 15(1), 72-101.
#'   \doi{10.2307/1412159}
#'
#'   Kendall, M. G. (1938). A new measure of rank correlation. *Biometrika*,
#'   30(1-2), 81-93. \doi{10.1093/biomet/30.1-2.81}
#'
#'   Bonett, D. G., & Wright, T. A. (2000). Sample size requirements for
#'   estimating Pearson, Kendall and Spearman correlations. *Psychometrika*,
#'   65(1), 23-28. \doi{10.1007/BF02294183}
#'
#'   Wilcox, R. R. (1994). The percentage bend correlation coefficient.
#'   *Psychometrika*, 59(4), 601-616. \doi{10.1007/BF02294395}
#'
#' @examples
#' res <- corr_test(mtcars, wt, mpg)
#' res
#' lablr(res)$full
#'
#' # Rank correlation with Kendall's tau
#' corr_test(mtcars, wt, mpg, type = "np", rank.method = "kendall")
#'
#' # Robust to outliers in both variables
#' corr_test(mtcars, hp, qsec, type = "r", nboot = 200)
#' @export
corr_test <- function(data, x, y,
                      type = "auto",
                      rank.method = "spearman",
                      beta = 0.2,
                      nboot = 1000L,
                      alternative = "two.sided",
                      conf.level = 0.95,
                      character.only = FALSE,
                      ...) {
  .check_dots(..., .fn = "corr_test")
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(x) || missing(y))
    .stop_xy(if (!missing(x)) substitute(x), "corr_test",
             "`x` and `y` name the two numeric columns to correlate")
  x <- deparser(x, character.only)
  x <- .held_cols(x, match.call()$x, data, parent.frame())
  y <- deparser(y, character.only)
  y <- .held_cols(y, match.call()$y, data, parent.frame())
  .check_columns(data, x, "x")
  .check_columns(data, y, "y")
  type <- if (missing(type)) "auto" else .resolve_type(type)
  .check_choice(rank.method, "rank.method", c("spearman", "kendall"))
  .check_scalar(beta, "beta", 0, 0.5, lower_open = TRUE, upper_open = TRUE)
  .check_scalar(nboot, "nboot", 10, Inf)
  .check_choice(alternative, "alternative", c("two.sided", "less", "greater"))
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)

  d <- data.table::data.table(x = data[[x]], y = data[[y]])
  .check_numeric(d$x, x)
  .check_numeric(d$y, y)
  n_rows <- nrow(d)
  d <- d[stats::complete.cases(d)]
  if (nrow(d) < 4L)
    stop(sprintf(paste0("\"%s\" and \"%s\" have %d %s with both values present; ",
                        "a correlation needs at least four."),
                 x, y, nrow(d), if (nrow(d) == 1L) "row" else "rows"), call. = FALSE)
  for (v in c("x", "y")) if (stats::sd(d[[v]]) == 0)
    stop(sprintf("The variable \"%s\" has a single value, so it has no correlation.",
                 get(v)), call. = FALSE)

  selection <- if (type == "auto") "auto" else "user"
  checks <- .no_checks()
  if (type == "auto") {
    checks <- data.table::rbindlist(lapply(c(x, y), function(v) {
      r <- .normality(d[[if (v == x) "x" else "y"]])
      data.table::data.table(check = "normality", group = v, test = "Shapiro-Wilk",
                             statistic = r$statistic, p.value = r$p.value,
                             met = r$decision, note = r$note)
    }))
    type <- if (all(checks$met)) "p" else "np"
  }

  out <- switch(type,
                p = .corr_p(d$x, d$y, alternative, conf.level),
                np = .corr_np(d$x, d$y, rank.method, alternative, conf.level),
                r = .corr_r(d$x, d$y, beta, nboot, alternative, conf.level))
  data.table::setnames(d, c("x", "y"), c(x, y))
  .new_result("corr", y = y, x = x, statistic = out$statistic, df = out$df,
              p.value = out$p.value, method = out$method, alternative = alternative,
              es = out$es, effectsize = out$effectsize, n_obs = nrow(d),
              data = d, assumptions = checks,
              info = list(selection = selection, type = type, kind = "corr",
                          removed = .removed(n_rows - nrow(d)),
                          rank.method = if (type == "np") rank.method else NULL,
                          beta = if (type == "r") beta else NULL))
}

#' Pearson's product-moment correlation.
#' @noRd
.corr_p <- function(x, y, alternative, conf.level) {
  ct <- stats::cor.test(x, y, alternative = alternative)
  ci <- stats::cor.test(x, y, conf.level = conf.level)$conf.int
  list(statistic = unname(ct$statistic), df = unname(ct$parameter), p.value = ct$p.value,
       method = "Pearson's product-moment correlation",
       es = list(estimate = unname(ct$estimate), conf.level = conf.level,
                 conf.low = ci[1L], conf.high = ci[2L]),
       effectsize = "Pearson's r")
}

#' Spearman's rho or Kendall's tau, with a Fisher z interval.
#' @noRd
.corr_np <- function(x, y, rank.method, alternative, conf.level) {
  ct <- .quiet(stats::cor.test(x, y, method = rank.method, alternative = alternative))
  r <- unname(ct$estimate)
  n <- length(x)
  se <- if (rank.method == "spearman") sqrt((1 + r^2 / 2) / (n - 3)) else sqrt(0.437 / (n - 4))
  q <- stats::qnorm(1 - (1 - conf.level) / 2)
  ci <- tanh(atanh(r) + c(-1, 1) * q * se)
  stat <- names(ct$statistic)
  method <- if (rank.method == "spearman") "Spearman's rank correlation rho"
            else "Kendall's rank correlation tau"
  method <- paste0(method, if (stat == "z") " (normal approximation)" else
                     if (rank.method == "kendall") " (exact)" else "")
  list(statistic = unname(ct$statistic), df = NA_real_, p.value = ct$p.value,
       method = method,
       es = list(estimate = r, conf.level = conf.level, conf.low = ci[1L], conf.high = ci[2L]),
       effectsize = if (rank.method == "spearman") "Spearman's rho" else "Kendall's tau")
}

#' Percentage bend correlation (Wilcox, 1994).
#' @noRd
.corr_r <- function(x, y, beta, nboot, alternative, conf.level) {
  pb <- WRS2::pbcor(x, y, beta = beta)
  r <- unname(pb$cor)
  n <- length(x)
  t <- r * sqrt((n - 2) / (1 - r^2))
  p <- switch(alternative,
              two.sided = 2 * stats::pt(-abs(t), n - 2),
              greater = stats::pt(t, n - 2, lower.tail = FALSE),
              less = stats::pt(t, n - 2))
  boot <- vapply(seq_len(nboot), function(i) {
    s <- sample.int(n, n, replace = TRUE)
    if (stats::sd(x[s]) == 0 || stats::sd(y[s]) == 0) return(NA_real_)
    .quiet(WRS2::pbcor(x[s], y[s], beta = beta)$cor)
  }, 1)
  a <- (1 - conf.level) / 2
  ci <- unname(stats::quantile(boot, c(a, 1 - a), na.rm = TRUE, type = 6))
  list(statistic = t, df = n - 2, p.value = p,
       method = "Percentage bend correlation",
       es = list(estimate = r, conf.level = conf.level, conf.low = ci[1L], conf.high = ci[2L]),
       effectsize = "Percentage bend r")
}
