#' One-sample test against a reference value
#'
#' Tests whether the centre of a numeric variable differs from `test.value`
#' and returns the test, an effect size with its confidence interval, and the
#' checks behind the choice of test.
#'
#' With `type = "auto"` (the default) the Shapiro-Wilk test decides: if the
#' values look normal, a one-sample Student's t-test is used; otherwise the
#' Wilcoxon signed-rank test. You can force a family with `type`:
#'
#' | `type` | Test | Effect size |
#' |---|---|---|
#' | `"p"` | Student's t-test ([stats::t.test()]) | Hedges' g or Cohen's d |
#' | `"np"` | Wilcoxon signed-rank test ([stats::wilcox.test()]) | rank-biserial r |
#' | `"r"` | Test on the trimmed mean (Tukey and McLaughlin, 1963) | AKP robust d ([WRS2::dep.effect()]) |
#'
#' The robust test compares the `trim`-trimmed mean with `test.value` using
#' the winsorized variance, \eqn{t = (\bar{x}_t - \mu_0) / (s_w / ((1 - 2\gamma)\sqrt{n}))}
#' with \eqn{n - 2g - 1} degrees of freedom, where \eqn{g = \lfloor \gamma n \rfloor}.
#'
#' @param data A data frame.
#' @param y Name of the numeric response, quoted or not.
#' @param type Test family: `"auto"` (default), `"p"` (parametric), `"np"`
#'   (non-parametric) or `"r"` (robust). Longer spellings such as
#'   `"parametric"` are accepted.
#' @param test.value The reference value (\eqn{\mu_0}). Default `0`.
#' @param trim Proportion trimmed from each tail by the robust test. Default `0.2`.
#' @param nboot Bootstrap samples for the confidence interval of the robust
#'   effect size. Default `1000`.
#' @param effsize.type `"unbiased"` for Hedges' g (default) or `"biased"` for
#'   Cohen's d. Only used by the parametric test.
#' @param alternative `"two.sided"` (default), `"less"` or `"greater"`.
#' @param conf.level Confidence level of the effect-size interval. Default `0.95`.
#' @param character.only If `TRUE`, `y` is taken as a character string. Useful
#'   inside functions and loops.
#' @param ... Not used; unknown arguments give a warning.
#'
#' @returns A `writR` result (see [writR-result]). Print it, pass it to
#'   [lablr()] for inline text, to [methods_text()] for a methods paragraph or to
#'   [plot()][plot.writR] for a figure.
#'
#' @references
#' Student (1908). The probable error of a mean. *Biometrika*, 6(1), 1-25.
#' \doi{10.1093/biomet/6.1.1}
#'
#' Wilcoxon, F. (1945). Individual comparisons by ranking methods.
#' *Biometrics Bulletin*, 1(6), 80-83. \doi{10.2307/3001968}
#'
#' Tukey, J. W., & McLaughlin, D. H. (1963). Less vulnerable confidence and
#' significance procedures for location based on a single sample. *Sankhya A*,
#' 25(3), 331-352.
#'
#' Algina, J., Keselman, H. J., & Penfield, R. D. (2005). An alternative to
#' Cohen's standardized mean difference effect size. *Psychological Methods*,
#' 10(3), 317-328. \doi{10.1037/1082-989X.10.3.317}
#'
#' @seealso [two_sample()] for two groups, [autest()] to choose the function
#'   from the data, [check_assumptions()] for the checks alone.
#'
#' @examples
#' # Is the mean tooth length different from 20?
#' one_sample(ToothGrowth, len, test.value = 20)
#'
#' # Force the non-parametric test and get the text for a report
#' res <- one_sample(ToothGrowth, len, type = "np", test.value = 20)
#' lablr(res)$full
#'
#' \donttest{
#' # Robust test on the 20% trimmed mean
#' one_sample(ToothGrowth, len, type = "r", test.value = 20)
#' }
#' @export
one_sample <- function(data, y,
                       type = "auto",
                       test.value = 0,
                       trim = 0.2,
                       nboot = 1000L,
                       effsize.type = "unbiased",
                       alternative = "two.sided",
                       conf.level = 0.95,
                       character.only = FALSE,
                       ...) {
  .check_dots(..., .fn = "one_sample")
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(y)) stop("`y` must be given.", call. = FALSE)
  y <- deparser(y, character.only)
  y <- .held_cols(y, match.call()$y, data, parent.frame())
  .check_columns(data, y, "y")
  type <- if (missing(type)) "auto" else .resolve_type(type)
  .check_scalar(test.value, "test.value")
  .check_scalar(trim, "trim", 0, 0.5, upper_open = TRUE)
  .check_scalar(nboot, "nboot", 10, Inf)
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  .check_choice(alternative, "alternative", c("two.sided", "less", "greater"))
  es_code <- .es_two(effsize.type)

  v <- data[[y]]
  .check_response(v, y)
  v <- v[!is.na(v)]
  if (length(v) < 2L) stop("`y` needs at least two non-missing values.", call. = FALSE)

  checks <- .assumption_table(v, rep("all", length(v)), variance = FALSE)
  selection <- if (type == "auto") "auto" else "user"
  if (type == "auto") type <- if (isTRUE(checks$met[1L])) "p" else "np"
  if (selection == "user") checks <- .no_checks()

  out <- switch(type,
    p = .one_p(v, test.value, es_code, alternative, conf.level),
    np = .one_np(v, test.value, alternative, conf.level),
    r = .one_r(v, test.value, trim, nboot, alternative, conf.level)
  )

  .new_result("one", y = y, x = NULL, statistic = out$statistic, df = out$df,
              p.value = out$p.value, method = out$method, alternative = alternative,
              es = out$es, effectsize = out$effectsize, n_obs = length(v),
              data = data.table::data.table(y = v),
              assumptions = checks,
              info = list(selection = selection, type = type, test_value = test.value,
                          removed = .removed(length(data[[y]]) - length(v)),
                          trim = if (type == "r") trim else NULL, paired = FALSE,
                          kind = "one"))
}

#' One-sample t-test.
#' @noRd
.one_p <- function(v, mu, es_code, alternative, conf.level) {
  tt <- stats::t.test(v, mu = mu, alternative = alternative)
  f <- if (es_code == "g") effectsize::hedges_g else effectsize::cohens_d
  es <- .quiet(f(v, mu = mu, ci = conf.level, alternative = "two.sided", verbose = FALSE))
  list(statistic = tt$statistic, df = tt$parameter, p.value = tt$p.value,
       method = "One Sample t-test", es = .es_parts(es, conf.level),
       effectsize = if (es_code == "g") "Hedges' g" else "Cohen's d")
}

#' One-sample Wilcoxon signed-rank test.
#' @noRd
.one_np <- function(v, mu, alternative, conf.level) {
  wt <- .quiet(stats::wilcox.test(v, mu = mu, alternative = alternative))
  es <- .quiet(effectsize::rank_biserial(v, mu = mu, ci = conf.level,
                                         alternative = "two.sided", verbose = FALSE))
  list(statistic = wt$statistic, df = NA_real_, p.value = wt$p.value,
       method = "Wilcoxon signed rank test", es = .es_parts(es, conf.level),
       effectsize = "rank-biserial correlation")
}

#' One-sample test on the trimmed mean (Tukey-McLaughlin).
#' @noRd
.one_r <- function(v, mu, trim, nboot, alternative, conf.level) {
  tm <- .trim_test(v, mu, trim)
  p <- .p_from_t(tm$statistic, tm$df, alternative)
  es <- .quiet(WRS2::dep.effect(v - mu, rep(0, length(v)), tr = trim, nboot = nboot))
  list(statistic = tm$statistic, df = tm$df, p.value = p,
       method = "One sample trimmed mean t-test",
       es = .akp_dep(es, conf.level), effectsize = "AKP robust d")
}

#' Trimmed-mean t statistic and degrees of freedom for one sample.
#' @noRd
.trim_test <- function(v, mu, trim) {
  n <- length(v)
  g <- floor(trim * n)
  se <- sqrt(.winvar(v, trim)) / ((1 - 2 * trim) * sqrt(n))
  list(statistic = (mean(v, trim = trim) - mu) / se, df = n - 2 * g - 1)
}

#' Winsorized variance.
#' @noRd
.winvar <- function(v, trim) {
  s <- sort(v)
  n <- length(s)
  g <- floor(trim * n)
  if (g > 0) {
    s[seq_len(g)] <- s[g + 1L]
    s[(n - g + 1L):n] <- s[n - g]
  }
  stats::var(s)
}

#' p value of a t statistic for a given alternative.
#' @noRd
.p_from_t <- function(t, df, alternative) {
  switch(alternative,
         two.sided = 2 * stats::pt(abs(t), df, lower.tail = FALSE),
         less = stats::pt(t, df),
         greater = stats::pt(t, df, lower.tail = FALSE))
}

#' AKP row of a WRS2 dep.effect() table. Its interval is always 95%.
#' @noRd
.akp_dep <- function(tab, conf.level) {
  row <- tab["AKP", ]
  ok <- isTRUE(all.equal(conf.level, 0.95))
  list(estimate = unname(row[["Est"]]), conf.level = conf.level,
       conf.low = if (ok) unname(row[["ci.low"]]) else NA_real_,
       conf.high = if (ok) unname(row[["ci.up"]]) else NA_real_)
}
