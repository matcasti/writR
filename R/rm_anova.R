#' One-way repeated-measures ANOVA
#'
#' Fits a one-way repeated-measures ANOVA from the subject-by-condition table
#' and applies the sphericity correction, either the one you choose or the one
#' that Mauchly's test calls for.
#'
#' The sums of squares are computed exactly from the wide table of complete
#' subjects: \eqn{SS_{cond} = n \sum_j (\bar{y}_{.j} - \bar{y})^2},
#' \eqn{SS_{subj} = k \sum_i (\bar{y}_{i.} - \bar{y})^2} and
#' \eqn{SS_{error} = SS_{total} - SS_{cond} - SS_{subj}}, with
#' \eqn{F = MS_{cond} / MS_{error}} on \eqn{k - 1} and \eqn{(n - 1)(k - 1)}
#' degrees of freedom. A correction multiplies both degrees of freedom by the
#' Greenhouse-Geisser or Huynh-Feldt epsilon, estimated from orthonormal
#' polynomial contrasts.
#'
#' With `sphericity = "auto"`: no correction if Mauchly's test is not
#' significant (or there are only two levels); otherwise Greenhouse-Geisser
#' when its epsilon is 0.75 or less, and Huynh-Feldt when it is larger.
#'
#' The effect size is computed from the uncorrected F and degrees of freedom
#' (the correction changes the test, not the size of the effect); for partial
#' eta squared this equals \eqn{SS_{cond} / (SS_{cond} + SS_{error})}.
#'
#' @inheritParams k_sample
#' @param rowid Name of the subject identifier. If `NULL`, values are paired
#'   by their order within each level of `x`.
#'
#' @returns A `writR` result (see [writR-result]). Its `info` attribute holds
#'   the epsilons, Mauchly's test and the correction used.
#'
#' @references
#' Mauchly, J. W. (1940). Significance test for sphericity of a normal n-variate
#' distribution. *The Annals of Mathematical Statistics*, 11(2), 204-209.
#' \doi{10.1214/aoms/1177731915}
#'
#' Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of
#' profile data. *Psychometrika*, 24(2), 95-112. \doi{10.1007/BF02289823}
#'
#' Huynh, H., & Feldt, L. S. (1976). Estimation of the Box correction for
#' degrees of freedom from sample data in randomized block and split-plot
#' designs. *Journal of Educational Statistics*, 1(1), 69-82.
#' \doi{10.3102/10769986001001069}
#'
#' Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
#' statistics: Measures of effect size for some common research designs.
#' *Psychological Methods*, 8(4), 434-447. \doi{10.1037/1082-989X.8.4.434}
#'
#' @seealso [k_sample()], which calls this function for normal repeated
#'   measures, [sphericity_check()], [pairwise_test()].
#'
#' @examples
#' rm_anova(stroop, time, score, rowid = subject)
#'
#' # Force the Greenhouse-Geisser correction
#' res <- rm_anova(stroop, time, score, rowid = subject, sphericity = "GG")
#' attr(res, "info")$epsilon
#' @export
rm_anova <- function(data, x, y,
                     rowid = NULL,
                     sphericity = "auto",
                     effsize.type = "unbiased",
                     conf.level = 0.95,
                     character.only = FALSE,
                     ...) {
  dots <- list(...)
  sphericity <- .v1_sphericity(dots, sphericity, "rm_anova")
  dots$is_spherical <- dots$adjust <- NULL
  do.call(.check_dots, c(dots, .fn = "rm_anova"))
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(x) || missing(y))
    .stop_xy(if (!missing(x)) substitute(x), "rm_anova",
             "`x` names the column of conditions or times and `y` the column of values")
  x <- deparser(x, character.only)
  x <- .held_cols(x, match.call()$x, data, parent.frame())
  y <- deparser(y, character.only)
  y <- .held_cols(y, match.call()$y, data, parent.frame())
  rowid <- deparser(rowid, character.only)
  rowid <- .held_cols(rowid, match.call()$rowid, data, parent.frame())
  .check_choice(sphericity, "sphericity", c("auto", "none", "GG", "HF"))
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  es_code <- .es_k(effsize.type)

  d <- clean_data(data, x, y, rowid, paired = TRUE, character.only = TRUE)
  .check_response(d[[y]], y)
  g <- d[[x]]
  if (nlevels(g) < 2L) stop(sprintf("`%s` must have at least two levels.", x), call. = FALSE)
  wide <- .wide(d[[y]], g, d$rowid)
  out <- .rm_core(wide, sphericity, es_code, conf.level)
  checks <- if (sphericity == "auto")
    .assumption_table(d[[y]], g, paired = TRUE, rowid = d$rowid, variance = FALSE,
                      sphericity = TRUE)[check == "sphericity"]
  else .no_checks()

  .new_result("k", y = y, x = x, statistic = out$statistic, df = out$df,
              df.error = out$df.error, p.value = out$p.value, method = out$method,
              es = out$es, effectsize = out$effectsize, n_obs = nrow(wide),
              data = d, assumptions = checks,
              info = c(list(selection = "user", type = "p", paired = TRUE,
                            levels = levels(g), kind = "k"), out$info))
}

#' Repeated-measures ANOVA from a complete subject x condition matrix.
#' @noRd
.rm_core <- function(wide, sphericity, es_code, conf.level) {
  n <- nrow(wide)
  k <- ncol(wide)
  if (n < 2L) stop("Repeated measures need at least two complete subjects.", call. = FALSE)
  grand <- mean(wide)
  ss_cond <- n * sum((colMeans(wide) - grand)^2)
  ss_subj <- k * sum((rowMeans(wide) - grand)^2)
  ss_err <- sum((wide - grand)^2) - ss_cond - ss_subj
  df1 <- k - 1
  df2 <- (n - 1) * (k - 1)
  F <- if (ss_err > 0) (ss_cond / df1) / (ss_err / df2) else Inf

  sph <- .sphericity(wide)
  corr <- sphericity
  if (corr == "auto") {
    corr <- if (k < 3L || is.na(sph$p.value) || sph$p.value > 0.05) "none"
            else if (sph$gg <= 0.75) "GG" else "HF"
  }
  eps <- switch(corr, none = 1, GG = sph$gg, HF = sph$hf)
  method <- switch(corr,
                   none = "Repeated measures ANOVA",
                   GG = "Repeated measures ANOVA with Greenhouse-Geisser correction",
                   HF = "Repeated measures ANOVA with Huynh-Feldt correction")
  list(statistic = F, df = df1 * eps, df.error = df2 * eps,
       p.value = stats::pf(F, df1 * eps, df2 * eps, lower.tail = FALSE),
       method = method, es = .es_from_F(F, df1, df2, es_code, conf.level),
       effectsize = .es_k_name(es_code),
       info = list(correction = corr, sphericity = sphericity,
                   epsilon = c(GG = sph$gg, HF = sph$hf),
                   mauchly = c(W = sph$W, p.value = sph$p.value),
                   ss = c(condition = ss_cond, subject = ss_subj, error = ss_err)))
}
