#' Tests for categorical data
#'
#' Tests the counts of one or two categorical variables and returns the test,
#' an effect size with its confidence interval, and the checks behind the
#' choice.
#'
#' * With `x` only: the chi-squared goodness-of-fit test against `ratio`
#'   (equal proportions by default), with Pearson's contingency coefficient C.
#' * With `x` and `y` (independent): Pearson's chi-squared test of
#'   independence with Cramer's V (bias-adjusted). With `type = "auto"`
#'   (default) Fisher's exact test is used instead when any expected count is
#'   below 5 (Cochran's rule); for a 2 x 2 table its effect size is the
#'   conditional maximum-likelihood odds ratio.
#' * With `paired = TRUE`: McNemar's test for the same subjects measured twice
#'   (`x` is the first measurement, `y` the second), with Cohen's g.
#'
#' Confidence intervals are two-sided.
#'
#' @param data A data frame with one row per observation (subject).
#' @param x Name of the first categorical variable.
#' @param y Name of the second categorical variable, or `NULL` for a
#'   goodness-of-fit test.
#' @param paired `TRUE` when `x` and `y` are the same variable measured twice
#'   on the same subjects (McNemar's test). Default `FALSE`. The data need one
#'   row per subject, with the first measurement in `x` and the second in `y`,
#'   sharing the same categories.
#' @param ratio Expected proportions for the goodness-of-fit test, one per
#'   level of `x`; rescaled to sum one. Default: equal proportions.
#' @param type `"auto"` (default) chooses between the chi-squared test and
#'   Fisher's exact test from the expected counts; `"p"` forces the
#'   chi-squared test, `"exact"` forces Fisher's exact test.
#' @param conf.level Confidence level of the effect-size interval. Default `0.95`.
#' @param character.only If `TRUE`, `x` and `y` are taken as character strings.
#' @param ... Not used; unknown arguments give a warning.
#'
#' @returns A `writR` result (see [writR-result]). Its `data` attribute holds
#'   the table of counts.
#'
#' @references
#' Pearson, K. (1900). On the criterion that a given system of deviations from
#' the probable in the case of a correlated system of variables is such that
#' it can be reasonably supposed to have arisen from random sampling.
#' *Philosophical Magazine*, 50(302), 157-175. \doi{10.1080/14786440009463897}
#'
#' Fisher, R. A. (1922). On the interpretation of chi-squared from contingency
#' tables, and the calculation of P. *Journal of the Royal Statistical
#' Society*, 85(1), 87-94. \doi{10.2307/2340521}
#'
#' McNemar, Q. (1947). Note on the sampling error of the difference between
#' correlated proportions or percentages. *Psychometrika*, 12(2), 153-157.
#' \doi{10.1007/BF02295996}
#'
#' Cochran, W. G. (1954). Some methods for strengthening the common chi-squared
#' tests. *Biometrics*, 10(4), 417-451. \doi{10.2307/3001616}
#'
#' @seealso [two_sample()] and [k_sample()] for numeric responses,
#'   [autest()] to choose the function from the data.
#'
#' @examples
#' # Goodness of fit: are the three cylinder counts equally common?
#' contingency(mtcars, cyl)
#'
#' # Independence: transmission and engine shape (small counts -> Fisher)
#' contingency(mtcars, am, vs)
#'
#' # Same voters asked twice (McNemar)
#' contingency(approval, first, second, paired = TRUE)
#' @export
contingency <- function(data, x, y = NULL,
                        paired = FALSE,
                        ratio = NULL,
                        type = "auto",
                        conf.level = 0.95,
                        character.only = FALSE,
                        ...) {
  .check_dots(..., .fn = "contingency")
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(x)) stop("`x` must be given.", call. = FALSE)
  x <- deparser(x, character.only)
  x <- .held_cols(x, match.call()$x, data, parent.frame())
  y <- deparser(y, character.only)
  y <- .held_cols(y, match.call()$y, data, parent.frame())
  .check_columns(data, x, "x")
  if (length(y)) .check_columns(data, y, "y")
  .check_flag(paired, "paired")
  .check_choice(type, "type", c("auto", "p", "exact"))
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  if (paired && !length(y)) stop("A paired test needs both `x` and `y`.", call. = FALSE)

  if (!length(y)) {
    out <- .gof(data[[x]], ratio, conf.level)
  } else if (paired) {
    out <- .mcnemar(data[[x]], data[[y]], conf.level, c(x, y))
  } else {
    out <- .independence(data[[x]], data[[y]], type, conf.level)
  }
  .new_result("contingency", y = y, x = x, statistic = out$statistic, df = out$df,
              p.value = out$p.value, method = out$method, es = out$es,
              effectsize = out$effectsize, n_obs = sum(out$table),
              data = out$table, assumptions = out$checks %||% .no_checks(),
              info = list(selection = out$selection %||% "user",
                          type = out$type %||% "p", paired = paired,
                          removed = .removed(nrow(data) - sum(out$table)),
                          kind = "contingency"))
}

#' Expected-count check of a chi-squared test.
#' @noRd
.expected_check <- function(expected) {
  small <- mean(expected < 5)
  data.table::data.table(check = "expected counts", group = NA_character_,
                         test = "Cochran's rule", statistic = min(expected),
                         p.value = NA_real_, met = all(expected >= 5),
                         note = sprintf("smallest expected count %s; %s%% of cells below 5",
                                        .fmt(min(expected), 2), round(100 * small)))
}

#' Chi-squared goodness of fit.
#' @noRd
.gof <- function(v, ratio, conf.level) {
  tab <- table(v)
  if (length(tab) < 2L) stop("`x` needs at least two categories.", call. = FALSE)
  p <- if (is.null(ratio)) rep(1 / length(tab), length(tab)) else {
    if (!is.numeric(ratio) || length(ratio) != length(tab) || any(ratio < 0) || sum(ratio) <= 0)
      stop(sprintf("`ratio` must have %d non-negative values, one per level of `x`.",
                   length(tab)), call. = FALSE)
    ratio / sum(ratio)
  }
  ct <- .quiet(stats::chisq.test(tab, p = p))
  es <- .quiet(effectsize::pearsons_c(tab, p = p, ci = conf.level, alternative = "two.sided"))
  list(statistic = ct$statistic, df = ct$parameter, p.value = ct$p.value,
       method = "Chi-squared test for given probabilities", es = .es_parts(es, conf.level),
       effectsize = "Pearson's C", table = tab, checks = .expected_check(ct$expected),
       selection = "user")
}

#' McNemar's test with Cohen's g.
#' @noRd
.mcnemar <- function(a, b, conf.level, names = c("x", "y")) {
  la <- levels(droplevels(factor(a)))
  lb <- levels(droplevels(factor(b)))
  if (!length(intersect(la, lb)))
    stop(sprintf(paste0("With `paired = TRUE`, `%s` and `%s` must be the same variable measured ",
                        "twice, one row per subject, with the same categories; `%s` has %s and ",
                        "`%s` has %s."),
                 names[1L], names[2L], names[1L], .short_list(la), names[2L], .short_list(lb)),
         call. = FALSE)
  lv <- union(la, lb)
  tab <- table(factor(a, lv), factor(b, lv), dnn = c("first", "second"))
  if (nrow(tab) < 2L) stop("McNemar's test needs at least two categories.", call. = FALSE)
  off <- tab + t(tab)
  pairs_with_data <- off[upper.tri(off)] > 0
  if (!any(pairs_with_data))
    stop(sprintf(paste0("No subject changed category between `%s` and `%s`, so McNemar's ",
                        "test has nothing to compare: report that all %d subjects kept ",
                        "their category."), names[1L], names[2L], sum(tab)), call. = FALSE)
  mt <- stats::mcnemar.test(tab)
  if (is.nan(mt$statistic)) {
    # Bowker's test with pairs of categories that no subject moved between:
    # those pairs add nothing, so they are left out of the sum and the df.
    d <- (tab - t(tab))[upper.tri(tab)][pairs_with_data]
    stat <- sum(d^2 / off[upper.tri(off)][pairs_with_data])
    df <- sum(pairs_with_data)
    mt <- list(statistic = c("McNemar's chi-squared" = stat), parameter = c(df = df),
               p.value = stats::pchisq(stat, df, lower.tail = FALSE), method = mt$method)
  }
  es <- .quiet(effectsize::cohens_g(tab, ci = conf.level, alternative = "two.sided"))
  list(statistic = mt$statistic, df = mt$parameter, p.value = mt$p.value,
       method = trimws(mt$method), es = .es_parts(es, conf.level), effectsize = "Cohen's g",
       table = tab)
}

#' Chi-squared test of independence, or Fisher's exact test.
#' @noRd
.independence <- function(a, b, type, conf.level) {
  tab <- table(a, b)
  tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
  if (nrow(tab) < 2L || ncol(tab) < 2L)
    stop("Both variables need at least two categories with data.", call. = FALSE)
  expected <- outer(rowSums(tab), colSums(tab)) / sum(tab)
  checks <- .expected_check(expected)
  selection <- if (type == "auto") "auto" else "user"
  if (type == "auto") type <- if (checks$met) "p" else "exact"
  if (selection == "user") checks <- NULL

  if (type == "exact") {
    two <- all(dim(tab) == 2L)
    ft <- if (two) stats::fisher.test(tab, conf.level = conf.level)
          else tryCatch(stats::fisher.test(tab, workspace = 2e7),
                        error = function(e) stats::fisher.test(tab, simulate.p.value = TRUE,
                                                               B = 1e5))
    if (two) {
      es <- list(estimate = unname(ft$estimate), conf.level = conf.level,
                 conf.low = ft$conf.int[1L], conf.high = ft$conf.int[2L])
      es_name <- "Odds ratio"
    } else {
      es <- .es_parts(.quiet(effectsize::cramers_v(tab, ci = conf.level,
                                                   alternative = "two.sided")), conf.level)
      es_name <- "Cramer's V"
    }
    return(list(statistic = NA_real_, df = NA_real_, p.value = ft$p.value,
                method = if (grepl("simulated", ft$method)) "Fisher's exact test (simulated p value)"
                         else "Fisher's exact test", es = es, effectsize = es_name,
                table = tab, checks = checks, selection = selection, type = "exact"))
  }
  ct <- .quiet(stats::chisq.test(tab))
  es <- .quiet(effectsize::cramers_v(tab, ci = conf.level, alternative = "two.sided"))
  list(statistic = ct$statistic, df = ct$parameter, p.value = ct$p.value,
       method = trimws(ct$method), es = .es_parts(es, conf.level), effectsize = "Cramer's V",
       table = tab, checks = checks, selection = selection, type = "p")
}
