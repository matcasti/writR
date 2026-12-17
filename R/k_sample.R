#' Compare more than two groups
#'
#' Compares a numeric response across the levels of `x`, for independent
#' groups or for repeated measures (`paired = TRUE`), and returns the omnibus
#' test, an effect size with its confidence interval, and the checks behind the
#' choice. Follow it with [pairwise_test()] to see which levels differ.
#'
#' With `type = "auto"` (the default) the Shapiro-Wilk test is run in every
#' group. If all look normal a parametric test is used: for independent groups
#' Levene's test (centred on the median) decides between Fisher's and Welch's
#' ANOVA; for repeated measures [rm_anova()] applies the sphericity correction
#' that Mauchly's test calls for. Otherwise the rank-based test is used.
#'
#' | `type` | Independent groups | Repeated measures | Effect size |
#' |---|---|---|---|
#' | `"p"` | Fisher's or Welch's ANOVA | repeated-measures ANOVA | omega or eta squared (partial) |
#' | `"np"` | Kruskal-Wallis | Friedman | epsilon squared / Kendall's W |
#' | `"r"` | ANOVA on trimmed means ([WRS2::t1way()]) | RM ANOVA on trimmed means ([WRS2::rmanova()]) | explanatory measure xi / none |
#'
#' @inheritParams two_sample
#' @param x Name of the grouping variable (two or more levels).
#' @param sphericity Correction for repeated measures with the parametric
#'   test: `"auto"` (default; from Mauchly's test), `"none"`, `"GG"`
#'   (Greenhouse-Geisser) or `"HF"` (Huynh-Feldt).
#' @param effsize.type `"unbiased"` for omega squared (default) or `"biased"`
#'   for eta squared. Only used by the parametric tests.
#' @param nboot Bootstrap samples for the confidence interval of the robust
#'   effect size (independent groups). Default `1000`, as in the other tests.
#'
#' @returns A `writR` result (see [writR-result]).
#'
#' @references
#' Welch, B. L. (1951). On the comparison of several mean values: An
#' alternative approach. *Biometrika*, 38(3-4), 330-336.
#' \doi{10.1093/biomet/38.3-4.330}
#'
#' Kruskal, W. H., & Wallis, W. A. (1952). Use of ranks in one-criterion
#' variance analysis. *Journal of the American Statistical Association*,
#' 47(260), 583-621. \doi{10.1080/01621459.1952.10483441}
#'
#' Friedman, M. (1937). The use of ranks to avoid the assumption of normality
#' implicit in the analysis of variance. *Journal of the American Statistical
#' Association*, 32(200), 675-701. \doi{10.1080/01621459.1937.10503522}
#'
#' Mair, P., & Wilcox, R. (2020). Robust statistical methods in R using the
#' WRS2 package. *Behavior Research Methods*, 52, 464-488.
#' \doi{10.3758/s13428-019-01246-w}
#'
#' @seealso [rm_anova()] for the repeated-measures ANOVA alone,
#'   [pairwise_test()] for post-hoc comparisons, [aov_r()] for factorial
#'   designs.
#'
#' @examples
#' # Independent groups: sepal length by species
#' k_sample(iris, Species, Sepal.Length)
#'
#' # Repeated measures: the same subjects at three times
#' k_sample(stroop, time, score, rowid = subject, paired = TRUE)
#'
#' # Force the Kruskal-Wallis test
#' k_sample(iris, Species, Sepal.Length, type = "np")
#' @export
k_sample <- function(data, x, y,
                     rowid = NULL,
                     type = "auto",
                     paired = FALSE,
                     var.equal = FALSE,
                     sphericity = "auto",
                     trim = 0.2,
                     nboot = 1000L,
                     effsize.type = "unbiased",
                     conf.level = 0.95,
                     character.only = FALSE,
                     ...) {
  dots <- list(...)
  sphericity <- .v1_sphericity(dots, sphericity, "k_sample")
  dots$is_spherical <- dots$adjust <- NULL
  do.call(.check_dots, c(dots, .fn = "k_sample"))
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(x) || missing(y))
    .stop_xy(if (!missing(x)) substitute(x), "k_sample",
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
  .check_choice(sphericity, "sphericity", c("auto", "none", "GG", "HF"))
  .check_scalar(trim, "trim", 0, 0.5, upper_open = TRUE)
  .check_scalar(nboot, "nboot", 10, Inf)
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  es_code <- .es_k(effsize.type)

  .check_swapped(data, x, y, "k_sample")
  d <- clean_data(data, x, y, rowid, paired = paired, character.only = TRUE)
  .check_response(d[[y]], y)
  g <- d[[x]]
  if (nlevels(g) < 2L) stop(sprintf("`%s` must have at least two levels.", x), call. = FALSE)
  if (any(table(g) < 2L)) stop("Each group needs at least two values.", call. = FALSE)

  selection <- if (type == "auto") "auto" else "user"
  checks <- .assumption_table(d[[y]], g, paired = paired, rowid = d$rowid,
                              variance = !paired, sphericity = paired)
  if (type == "auto") {
    normal <- all(checks[check == "normality", met])
    type <- if (normal) "p" else "np"
    if (normal && !paired) var.equal <- isTRUE(checks[check == "variance", met])
  }
  if (selection == "user" && !(type == "p" && paired && sphericity == "auto"))
    checks <- .no_checks()
  else if (selection == "user") checks <- checks[check == "sphericity"]

  out <- if (paired) {
    switch(type,
      p = .rm_core(.wide(d[[y]], g, d$rowid), sphericity, es_code, conf.level),
      np = .k_friedman(d[[y]], g, d$rowid, conf.level),
      r = .k_rmanova(d[[y]], g, d$rowid, trim, conf.level))
  } else {
    switch(type,
      p = .k_oneway(d[[y]], g, var.equal, es_code, conf.level),
      np = .k_kruskal(d[[y]], g, conf.level),
      r = .k_t1way(d[[y]], g, trim, nboot, conf.level))
  }

  .new_result("k", y = y, x = x, statistic = out$statistic, df = out$df,
              df.error = out$df.error %||% NA_real_, p.value = out$p.value,
              method = out$method, es = out$es, effectsize = out$effectsize,
              n_obs = if (paired) nlevels(droplevels(d$rowid)) else nrow(d),
              data = d, assumptions = checks,
              info = c(list(selection = selection, type = type, paired = paired,
                            var.equal = if (type == "p" && !paired) var.equal else NULL,
                            trim = if (type == "r") trim else NULL, levels = levels(g),
                            kind = "k"),
                       out$info))
}

#' Fisher's or Welch's one-way ANOVA.
#' @noRd
.k_oneway <- function(v, g, var.equal, es_code, conf.level) {
  ow <- stats::oneway.test(v ~ g, var.equal = var.equal)
  F <- unname(ow$statistic)
  df <- unname(ow$parameter)
  list(statistic = F, df = df[1L], df.error = df[2L], p.value = ow$p.value,
       method = if (var.equal) "Fisher's ANOVA" else "Welch's ANOVA",
       es = .es_from_F(F, df[1L], df[2L], es_code, conf.level),
       effectsize = .es_k_name(es_code))
}

#' Partial omega or eta squared, with a two-sided interval, from an F test.
#' @noRd
.es_from_F <- function(F, df, df.error, es_code, conf.level) {
  f <- if (es_code == "omega") effectsize::F_to_omega2 else effectsize::F_to_eta2
  .es_parts(.quiet(f(F, df, df.error, ci = conf.level, alternative = "two.sided")), conf.level)
}

#' Name of the ANOVA effect size.
#' @noRd
.es_k_name <- function(es_code) {
  if (es_code == "omega") "Omega-squared (partial)" else "Eta-squared (partial)"
}

#' Kruskal-Wallis test with rank epsilon squared.
#' @noRd
.k_kruskal <- function(v, g, conf.level) {
  kw <- stats::kruskal.test(v, g)
  es <- .quiet(effectsize::rank_epsilon_squared(v, g, ci = conf.level,
                                                alternative = "two.sided", verbose = FALSE))
  list(statistic = kw$statistic, df = kw$parameter, p.value = kw$p.value,
       method = "Kruskal-Wallis rank sum test", es = .es_parts(es, conf.level),
       effectsize = "Epsilon-squared (rank)")
}

#' Friedman test with Kendall's W.
#' @noRd
.k_friedman <- function(v, g, id, conf.level) {
  fr <- stats::friedman.test(v, g, id)
  es <- .quiet(effectsize::kendalls_w(v, g, id, ci = conf.level,
                                      alternative = "two.sided", verbose = FALSE))
  list(statistic = fr$statistic, df = fr$parameter, p.value = fr$p.value,
       method = "Friedman rank sum test", es = .es_parts(es, conf.level),
       effectsize = "Kendall's W")
}

#' Heteroscedastic one-way ANOVA on trimmed means (WRS2::t1way).
#' @noRd
.k_t1way <- function(v, g, trim, nboot, conf.level) {
  dd <- data.frame(v = v, g = g)
  tw <- .quiet(WRS2::t1way(v ~ g, data = dd, tr = trim, alpha = 1 - conf.level, nboot = nboot))
  list(statistic = tw$test, df = tw$df1, df.error = tw$df2, p.value = tw$p.value,
       method = "Heteroscedastic one-way ANOVA for trimmed means",
       es = list(estimate = tw$effsize, conf.level = conf.level,
                 conf.low = tw$effsize_ci[1L], conf.high = tw$effsize_ci[2L]),
       effectsize = "Explanatory measure of effect size")
}

#' Repeated-measures ANOVA on trimmed means (WRS2::rmanova). It has no effect size.
#' @noRd
.k_rmanova <- function(v, g, id, trim, conf.level) {
  rm <- WRS2::rmanova(v, g, id, tr = trim)
  list(statistic = rm$test, df = rm$df1, df.error = rm$df2, p.value = rm$p.value,
       method = "Repeated measures ANOVA for trimmed means",
       es = .es_none(conf.level), effectsize = NA_character_)
}
