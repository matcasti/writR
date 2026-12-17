#' Compare two groups
#'
#' Compares a numeric response between the two levels of `x`, for independent
#' groups or for repeated measures (`paired = TRUE`), and returns the test, an
#' effect size with its confidence interval, and the checks behind the choice.
#'
#' With `type = "auto"` (the default) the Shapiro-Wilk test decides between a
#' parametric and a non-parametric test. For independent groups each group is
#' checked, and Levene's test (centred on the median) decides between
#' Student's and Welch's t-test. For paired data the differences are checked,
#' since that is what the paired t-test assumes.
#'
#' | `type` | Independent groups | Paired | Effect size |
#' |---|---|---|---|
#' | `"p"` | Student's or Welch's t-test | paired t-test | Hedges' g or Cohen's d |
#' | `"np"` | Wilcoxon rank-sum (Mann-Whitney) | Wilcoxon signed-rank | rank-biserial r |
#' | `"r"` | Yuen's test on trimmed means | Yuen's paired test | AKP robust d |
#'
#' The effect size compares the first level of `x` with the second, so a
#' positive value means the first group is higher.
#'
#' @inheritParams one_sample
#' @param x Name of the grouping variable, with two levels (after dropping
#'   missing values).
#' @param rowid Name of the subject identifier, for paired data. If `NULL`,
#'   values are paired by their order within each level of `x`.
#' @param paired `TRUE` for repeated measures (the same subjects in both
#'   levels). Default `FALSE`.
#' @param var.equal For the parametric test on independent groups: `TRUE` for
#'   Student's t-test, `FALSE` (default) for Welch's. With `type = "auto"`
#'   Levene's test decides.
#'
#' @returns A `writR` result (see [writR-result]).
#'
#' @references
#' Welch, B. L. (1947). The generalization of 'Student's' problem when several
#' different population variances are involved. *Biometrika*, 34(1-2), 28-35.
#' \doi{10.1093/biomet/34.1-2.28}
#'
#' Mann, H. B., & Whitney, D. R. (1947). On a test of whether one of two random
#' variables is stochastically larger than the other. *The Annals of
#' Mathematical Statistics*, 18(1), 50-60. \doi{10.1214/aoms/1177730491}
#'
#' Yuen, K. K. (1974). The two-sample trimmed t for unequal population
#' variances. *Biometrika*, 61(1), 165-170. \doi{10.1093/biomet/61.1.165}
#'
#' Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect
#' size and related estimators. *Journal of Educational Statistics*, 6(2),
#' 107-128. \doi{10.3102/10769986006002107}
#'
#' Kerby, D. S. (2014). The simple difference formula: An approach to teaching
#' nonparametric correlation. *Comprehensive Psychology*, 3, 11.IT.3.1.
#' \doi{10.2466/11.IT.3.1}
#'
#' @seealso [k_sample()] for more than two groups, [pairwise_test()] for every
#'   pair of levels, [autest()] to choose the function from the data.
#'
#' @examples
#' # Independent groups: tooth length by supplement
#' two_sample(ToothGrowth, supp, len)
#'
#' # Paired data: the same subjects at two times
#' st <- stroop[stroop$time != "post", ]
#' two_sample(st, time, score, rowid = subject, paired = TRUE)
#'
#' # Force Welch's t-test and report it in Markdown
#' res <- two_sample(ToothGrowth, supp, len, type = "p")
#' lablr(res, markdown = TRUE)$full
#'
#' \donttest{
#' # Robust comparison of 20% trimmed means
#' two_sample(ToothGrowth, supp, len, type = "r")
#' }
#' @export
two_sample <- function(data, x, y,
                       rowid = NULL,
                       type = "auto",
                       paired = FALSE,
                       var.equal = FALSE,
                       trim = 0.2,
                       nboot = 1000L,
                       effsize.type = "unbiased",
                       alternative = "two.sided",
                       conf.level = 0.95,
                       character.only = FALSE,
                       ...) {
  .check_dots(..., .fn = "two_sample")
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(x) || missing(y))
    .stop_xy(if (!missing(x)) substitute(x), "two_sample",
             "`x` names the column of groups and `y` the column of values")
  x <- deparser(x, character.only)
  x <- .held_cols(x, match.call()$x, data, parent.frame())
  y <- deparser(y, character.only)
  y <- .held_cols(y, match.call()$y, data, parent.frame())
  rowid <- deparser(rowid, character.only)
  rowid <- .held_cols(rowid, match.call()$rowid, data, parent.frame())
  type <- if (missing(type)) "auto" else .resolve_type(type)
  .check_flag(paired, "paired")
  .check_flag(var.equal, "var.equal")
  .check_scalar(trim, "trim", 0, 0.5, upper_open = TRUE)
  .check_scalar(nboot, "nboot", 10, Inf)
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  .check_choice(alternative, "alternative", c("two.sided", "less", "greater"))
  es_code <- .es_two(effsize.type)

  .check_swapped(data, x, y, "two_sample")
  d <- clean_data(data, x, y, rowid, paired = paired, character.only = TRUE)
  .check_response(d[[y]], y)
  g <- d[[x]]
  lv <- levels(g)
  if (length(lv) != 2L)
    stop(sprintf("`%s` must have two levels, not %d. %s", x, length(lv),
                 if (length(lv) > 2L) "Use k_sample() for more than two groups." else ""),
         call. = FALSE)
  y1 <- d[[y]][g == lv[1L]]
  y2 <- d[[y]][g == lv[2L]]
  if (length(y1) < 2L || length(y2) < 2L)
    stop("Each group needs at least two values.", call. = FALSE)

  selection <- if (type == "auto") "auto" else "user"
  checks <- if (paired) .paired_checks(y1, y2, lv) else .assumption_table(d[[y]], g)
  if (type == "auto") {
    normal <- all(checks[check == "normality", met])
    type <- if (normal) "p" else "np"
    if (normal && !paired) var.equal <- isTRUE(checks[check == "variance", met])
  }
  if (selection == "user") checks <- .no_checks()

  out <- switch(type,
    p = .two_p(y1, y2, paired, var.equal, es_code, alternative, conf.level),
    np = .two_np(y1, y2, paired, alternative, conf.level),
    r = .two_r(y1, y2, paired, trim, nboot, alternative, conf.level)
  )

  .new_result("two", y = y, x = x, statistic = out$statistic, df = out$df,
              p.value = out$p.value, method = out$method, alternative = alternative,
              es = out$es, effectsize = out$effectsize,
              n_obs = if (paired) length(y1) else length(y1) + length(y2),
              data = d, assumptions = checks,
              info = list(selection = selection, type = type, paired = paired,
                          var.equal = if (type == "p" && !paired) var.equal else NULL,
                          trim = if (type == "r") trim else NULL, levels = lv,
                          kind = "two"))
}

check <- met <- NULL

#' Normality of the paired differences.
#' @noRd
.paired_checks <- function(y1, y2, lv) {
  r <- .normality(y1 - y2)
  data.table::data.table(check = "normality",
                         group = sprintf("difference (%s - %s)", lv[1L], lv[2L]),
                         test = "Shapiro-Wilk", statistic = r$statistic,
                         p.value = r$p.value, met = r$decision, note = r$note)
}

#' Two-sample t-test (Student, Welch or paired).
#' @noRd
.two_p <- function(y1, y2, paired, var.equal, es_code, alternative, conf.level) {
  tt <- if (paired) stats::t.test(y1, y2, paired = TRUE, alternative = alternative)
        else stats::t.test(y1, y2, var.equal = var.equal, alternative = alternative)
  f <- if (es_code == "g") effectsize::hedges_g else effectsize::cohens_d
  es <- .quiet(f(y1, y2, paired = paired, pooled_sd = paired || var.equal,
                 ci = conf.level, alternative = "two.sided", verbose = FALSE))
  list(statistic = tt$statistic, df = tt$parameter, p.value = tt$p.value,
       method = trimws(tt$method), es = .es_parts(es, conf.level),
       effectsize = if (es_code == "g") "Hedges' g" else "Cohen's d")
}

#' Wilcoxon rank-sum or signed-rank test.
#' @noRd
.two_np <- function(y1, y2, paired, alternative, conf.level) {
  wt <- .quiet(stats::wilcox.test(y1, y2, paired = paired, alternative = alternative))
  es <- .quiet(effectsize::rank_biserial(y1, y2, paired = paired, ci = conf.level,
                                         alternative = "two.sided", verbose = FALSE))
  list(statistic = wt$statistic, df = NA_real_, p.value = wt$p.value,
       method = trimws(wt$method), es = .es_parts(es, conf.level),
       effectsize = "rank-biserial correlation")
}

#' Yuen's test on trimmed means, with the AKP robust effect size.
#' @noRd
.two_r <- function(y1, y2, paired, trim, nboot, alternative, conf.level) {
  if (paired) {
    yt <- WRS2::yuend(y1, y2, tr = trim)
    es <- .akp_dep(.quiet(WRS2::dep.effect(y1, y2, tr = trim, nboot = nboot)), conf.level)
    method <- "Yuen's test on trimmed means for dependent samples"
  } else {
    dd <- data.frame(y = c(y1, y2), g = factor(rep(c("a", "b"), c(length(y1), length(y2)))))
    yt <- WRS2::yuen(y ~ g, data = dd, tr = trim)
    ak <- .quiet(WRS2::akp.effect(y ~ g, data = dd, EQVAR = TRUE, tr = trim,
                                  nboot = nboot, alpha = 1 - conf.level))
    es <- list(estimate = ak$AKPeffect, conf.level = conf.level,
               conf.low = ak$AKPci[1L], conf.high = ak$AKPci[2L])
    method <- "Yuen's test on trimmed means for independent samples"
  }
  t <- sign(yt$diff) * abs(yt$test)
  list(statistic = t, df = yt$df, p.value = .p_from_t(t, yt$df, alternative),
       method = method, es = es, effectsize = "AKP robust d")
}
