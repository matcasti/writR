#' Linear mixed model
#'
#' Fits a linear mixed model (a regression with random effects) for data in
#' which observations are grouped: repeated measures of the same subjects,
#' patients within clinics, students within schools. It returns one row per
#' fixed coefficient, with its confidence interval, t test and standardized
#' coefficient, ready for [lablr()], [results_text()] and [methods_text()],
#' like [linear_reg()].
#'
#' Name the fixed predictors in `x`, the response in `y` and the column that
#' identifies the groups in `group`; each group gets its own intercept
#' (`random = "intercept"`) or its own intercept and slopes
#' (`random = "slope"`). Give a `formula` in the syntax of [lme4::lmer()] for
#' anything else: nested groups (`(1 | school / class)`), crossed groups
#' (`(1 | subject) + (1 | item)`) or uncorrelated random effects
#' (`(1 + time || subject)`).
#'
#' **Estimation.** The model is fitted by restricted maximum likelihood
#' (REML, the default) with [lme4::lmer()] (Bates et al., 2015). Factors enter
#' as indicator variables contrasting each level with the first, as in
#' [linear_reg()].
#'
#' **Tests and intervals.** The t tests and confidence intervals of the
#' coefficients, the test of each term and the test of the whole model use
#' the Satterthwaite (1946) approximation to the degrees of freedom
#' (`df.method = "satterthwaite"`, default) or that of Kenward and Roger
#' (1997), which also corrects the standard errors for small samples
#' (`df.method = "kenward-roger"`), as computed by lmerTest (Kuznetsova et
#' al., 2017) and pbkrtest (Halekoh & Hojsgaard, 2014). The degrees of
#' freedom therefore differ between coefficients and need not be whole
#' numbers. Terms with more than one coefficient (a factor with three levels)
#' are tested with a type III F test, kept in `attr(, "info")$anova`.
#'
#' **Variance explained.** The marginal R squared is the share of the
#' variance explained by the fixed effects, the conditional R squared that
#' explained by the fixed and random effects together (Nakagawa &
#' Schielzeth, 2013; Johnson, 2014, for random slopes), and the intraclass
#' correlation (ICC) the share of the variance not explained by the fixed
#' effects that lies between groups (the adjusted ICC of Nakagawa et al.,
#' 2017).
#'
#' **Checks.** The residuals and the random effects of each group are checked
#' for normality (Shapiro-Wilk), the residuals for constant variance (a
#' studentized Breusch-Pagan test of the squared residuals on the fitted
#' values), the fixed predictors for multicollinearity (generalized variance
#' inflation factors, for models without interactions or powers), and the
#' fit for a boundary (singular) solution, in which a variance is estimated
#' as zero or a correlation as -1 or 1, and for convergence. A warning is
#' given when a grouping factor has fewer than 5 groups, too few to estimate
#' its variance.
#'
#' **Standardized coefficients.** `beta` is the change in the response, in
#' standard deviations, per standard deviation of a numeric term, or between
#' the levels of a factor, as in [linear_reg()].
#'
#' **Large data.** The model is fitted with sparse matrices, so the time
#' grows with the number of rows and groups rather than with their square.
#' Above 100,000 rows the numerical check of the gradient, which can take
#' longer than the fit, is skipped and convergence is judged from the
#' optimizer alone. A million rows in 20,000 groups take about 20 seconds.
#'
#' @param data A data frame, in long format (one row per observation).
#' @param x Fixed predictors, named with or without quotes, in `c()` or as a
#'   range. Ignored when `formula` is given.
#' @param y The numeric response. Ignored when `formula` is given.
#' @param group The column, or columns, that identify the groups (subjects,
#'   clinics). With two or more columns, each gets its own random effects
#'   (crossed groups). Ignored when `formula` is given.
#' @param formula A model formula with random effects in the syntax of
#'   [lme4::lmer()], such as `y ~ time + (1 | subject)`.
#' @param random `"intercept"` (default): each group has its own intercept.
#'   `"slope"`: each group also has its own slope for every numeric predictor
#'   in `x` that changes within groups (the linear term only, when `degree`
#'   is above 1), correlated with its intercept.
#' @param df.method `"satterthwaite"` (default) or `"kenward-roger"`. See
#'   Details.
#' @param degree Degree of the polynomial for each numeric predictor in `x`.
#' @param REML Fit by restricted maximum likelihood (`TRUE`, default) or by
#'   maximum likelihood (`FALSE`). [compare_models()] refits by maximum
#'   likelihood when needed.
#' @param conf.level Confidence level of the intervals. Default `0.95`.
#' @param character.only `TRUE` to give the column names as strings held in
#'   variables; names with or without quotes are read either way.
#' @param ... Not used; unknown arguments give a warning.
#'
#' @returns A `writR_reg` table (a `data.table`) with one row per fixed
#'   coefficient and the columns of a [writR result][writR-result], as from
#'   [linear_reg()]: `x` holds the coefficient, `estimate` the coefficient
#'   *b* with its confidence interval, `statistic` and `df` its t test;
#'   `std.error`, `beta`, `beta.low` and `beta.high` are added.
#'   `attr(, "info")` holds the test of the model (`$fit`, with the marginal
#'   and conditional R squared, the ICC, AIC and BIC), the test of each term
#'   (`$anova`), the standard deviations of the random effects (`$random`) and
#'   their correlations (`$correlations`); the checks are in
#'   [check_assumptions()] and the fitted model in `attr(, "model")`.
#'
#' @references
#' Bates, D., Maechler, M., Bolker, B., & Walker, S. (2015). Fitting linear
#' mixed-effects models using lme4. *Journal of Statistical Software*,
#' 67(1), 1-48. \doi{10.18637/jss.v067.i01}
#'
#' Halekoh, U., & Hojsgaard, S. (2014). A Kenward-Roger approximation and
#' parametric bootstrap methods for tests in linear mixed models: The R
#' package pbkrtest. *Journal of Statistical Software*, 59(9), 1-32.
#' \doi{10.18637/jss.v059.i09}
#'
#' Johnson, P. C. D. (2014). Extension of Nakagawa & Schielzeth's R2GLMM to
#' random slopes models. *Methods in Ecology and Evolution*, 5(9), 944-946.
#' \doi{10.1111/2041-210X.12225}
#'
#' Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed
#' effects from restricted maximum likelihood. *Biometrics*, 53(3), 983-997.
#' \doi{10.2307/2533558}
#'
#' Kuznetsova, A., Brockhoff, P. B., & Christensen, R. H. B. (2017). lmerTest
#' package: Tests in linear mixed effects models. *Journal of Statistical
#' Software*, 82(13), 1-26. \doi{10.18637/jss.v082.i13}
#'
#' Nakagawa, S., & Schielzeth, H. (2013). A general and simple method for
#' obtaining R2 from generalized linear mixed-effects models. *Methods in
#' Ecology and Evolution*, 4(2), 133-142.
#' \doi{10.1111/j.2041-210x.2012.00261.x}
#'
#' Nakagawa, S., Johnson, P. C. D., & Schielzeth, H. (2017). The coefficient
#' of determination R2 and intra-class correlation coefficient from
#' generalized linear mixed-effects models revisited and expanded. *Journal
#' of the Royal Society Interface*, 14(134), 20170213.
#' \doi{10.1098/rsif.2017.0213}
#'
#' Satterthwaite, F. E. (1946). An approximate distribution of estimates of
#' variance components. *Biometrics Bulletin*, 2(6), 110-114.
#' \doi{10.2307/3002019}
#'
#' @seealso [linear_reg()] for models without random effects,
#'   [compare_models()] to compare models, [aov_r()] for repeated-measures
#'   and mixed ANOVA of balanced designs.
#'
#' @examples
#' # Repeated measures: each subject has its own intercept
#' fit <- mixed_reg(stroop, c(time, gender), score, group = subject)
#' fit
#' results_text(fit)
#'
#' # Reaction time over days of sleep deprivation: each subject has its own
#' # intercept and slope
#' slopes <- mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject,
#'                     random = "slope")
#' slopes
#' plot(slopes)
#'
#' # Is the random slope needed? (likelihood-ratio test)
#' intercepts <- mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject)
#' compare_models(intercepts = intercepts, slopes = slopes)
#'
#' # Any lme4 formula
#' mixed_reg(stroop, formula = score ~ time * gender + (1 | subject))
#' @export
mixed_reg <- function(data, x, y, group, formula = NULL, random = "intercept",
                      df.method = "satterthwaite", degree = 1, REML = TRUE,
                      conf.level = 0.95, character.only = FALSE, ...) {
  .check_dots(..., .fn = "mixed_reg")
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  .check_flag(character.only, "character.only")
  .check_choice(random, "random", c("intercept", "slope"))
  .check_choice(df.method, "df.method", c("satterthwaite", "kenward-roger"))
  .check_flag(REML, "REML")
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  .check_scalar(degree, "degree", 1, 5)
  if (degree != round(degree)) stop("`degree` must be a whole number.", call. = FALSE)
  if (df.method == "kenward-roger" && !REML)
    stop(paste("Kenward-Roger degrees of freedom need a REML fit: use REML = TRUE, or",
               "df.method = \"satterthwaite\"."), call. = FALSE)
  env <- parent.frame()
  if (is.null(formula)) {
    if (!missing(x) && !missing(y) && missing(group))
      stop(paste("`group` must name the column that identifies who or what was measured",
                 "repeatedly (such as group = subject); without it, use linear_reg()."),
           call. = FALSE)
    if (missing(x) || missing(y))
      stop("Give the predictors `x`, the response `y` and the groups `group`, or a `formula`.",
           call. = FALSE)
    if (!character.only) x <- .select_cols(substitute(x), data, env, "x")
    if (!character.only) y <- .select_cols(substitute(y), data, env, "y")
    if (!character.only) group <- .select_cols(substitute(group), data, env, "group")
    .check_columns(data, c(x, y, group), "x")
    if (length(y) != 1L) stop("`y` must name one column.", call. = FALSE)
    if (y %in% x) stop("The response cannot also be a predictor.", call. = FALSE)
    if (any(group %in% c(x, y)))
      stop("The groups cannot also be the response or a fixed predictor.", call. = FALSE)
    .check_response(data[[y]], y)
    formula <- .mixed_formula(data, x, y, group, random, degree)
  } else {
    if (!inherits(formula, "formula") || length(formula) != 3L)
      stop("`formula` must be a two-sided formula, such as y ~ time + (1 | subject).",
           call. = FALSE)
    miss <- setdiff(all.vars(formula), names(data))
    if (length(miss))
      stop(sprintf("`formula` uses %s, which %s not in `data`.%s",
                   .and(sprintf("\"%s\"", miss)), if (length(miss) == 1L) "is" else "are",
                   .did_you_mean(miss[1L], names(data))), call. = FALSE)
    if (is.null(.findbars(formula)))
      stop(paste("`formula` has no random effects, such as (1 | subject). Add them, or use",
                 "linear_reg() for a model without random effects."), call. = FALSE)
    environment(formula) <- env
  }

  # Grouping columns are factors: a numeric id would otherwise be read as a
  # number in nested groups (school / class).
  gv <- unique(unlist(lapply(.findbars(formula), function(b) all.vars(b[[3L]]))))
  gv <- gv[vapply(gv, function(v) !is.factor(data[[v]]), NA)]
  if (length(gv)) {
    data <- as.data.frame(data)
    for (v in gv) data[[v]] <- factor(data[[v]])
  }
  # Warnings and messages of lme4 are kept for the convergence check rather
  # than printed.
  conds <- character()
  fit <- withCallingHandlers(
    tryCatch(lme4::lmer(formula, data = data, REML = REML, na.action = stats::na.omit,
                        control = lme4::lmerControl(calc.derivs = nrow(data) <= 1e5,
                                                    check.rankX = "stop.deficient")),
             error = function(e) stop(.lmer_error(conditionMessage(e), data, all.vars(formula)),
                                      call. = FALSE)),
    warning = function(w) {
      conds <<- c(conds, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      conds <<- c(conds, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  mf <- stats::model.frame(fit)
  yv <- stats::model.response(mf)
  ylab <- deparse(formula[[2L]])
  .check_response(yv, ylab)
  n <- nrow(mf)
  ng <- lme4::ngrps(fit)
  ng <- ng[!duplicated(names(ng))]
  few <- ng < 5L
  if (any(few))
    warning(sprintf(paste("Only %s of %s: the variance between groups is poorly estimated with",
                          "fewer than 5 groups. Consider entering %s as a fixed factor with",
                          "linear_reg()."),
                    .and(sprintf("%d groups", ng[few])), .and(names(ng)[few]),
                    .and(names(ng)[few])), call. = FALSE)

  mt <- .quiet(lmerTest::as_lmerModLmerTest(fit))
  ddf <- if (df.method == "kenward-roger") "Kenward-Roger" else "Satterthwaite"
  X <- lme4::getME(fit, "X")
  b <- lme4::fixef(fit)
  p <- length(b)
  ct <- .quiet(lmerTest::contest(mt, diag(p), joint = FALSE, ddf = ddf, confint = TRUE,
                                 level = conf.level))
  tm <- .term_info(stats::terms(fit), names(b), mf, X)
  sc <- .lmm_beta_scale(X, tm, yv)
  method <- sprintf("Linear mixed model (%s df)", ddf)
  res <- data.table::data.table(
    y = ylab, x = tm$label, statistic = ct[["t value"]], df = ct[["df"]], df.error = NA_real_,
    p.value = ct[["Pr(>|t|)"]], method = method, alternative = "two.sided",
    estimate = unname(b), conf.level = conf.level, conf.low = ct[["lower"]],
    conf.high = ct[["upper"]], effectsize = "Unstandardized coefficient", n_obs = n,
    std.error = ct[["Std. Error"]], beta = unname(b) * sc, beta.low = ct[["lower"]] * sc,
    beta.high = ct[["upper"]] * sc)
  alone <- vapply(seq_len(nrow(tm)), function(i)
    !tm$intercept[i] && .simple_term(tm, i) != "other", NA)
  res[!alone, c("beta", "beta.low", "beta.high") := NA_real_]

  vars <- all.vars(stats::delete.response(stats::terms(fit)))
  checks <- .lmm_checks(fit, X, conds)
  data.table::setattr(res, "model", mt)
  data.table::setattr(res, "assumptions", checks)
  data.table::setattr(res, "info", list(
    kind = "lmm", type = "p", selection = "user", predictors = vars, response = ylab,
    vcov = as.matrix(stats::vcov(fit)), data = .used_data(data, formula, mf), terms = tm,
    degree = degree, formula = formula, df.method = df.method, ddf = ddf, REML = REML,
    groups = ng, random = .lmm_random(fit), correlations = .lmm_cor(fit),
    anova = .lmm_anova(mt, ddf, tm), fit = .lmm_fit_stats(fit, mt, ddf, tm, n),
    removed = .removed(nrow(data) - n, "rows")))
  data.table::setattr(res, "class", c("writR_reg", class(res)))
  res[]
}

#' The formula of a mixed model named by columns: the fixed part of
#' linear_reg() and one random part per grouping column.
#' @noRd
.mixed_formula <- function(data, x, y, group, random, degree) {
  q <- function(v) sprintf("`%s`", gsub("`", "\\\\`", v))
  fixed <- .reg_formula(data, x, y, degree)
  num <- x[vapply(x, function(v) is.numeric(data[[v]]), NA)]
  rnd <- vapply(group, function(g) {
    if (random == "intercept") return(sprintf("(1 | %s)", q(g)))
    # A slope can only vary between groups if the predictor changes within
    # them.
    within <- num[vapply(num, function(v) .varies_within(data[[v]], data[[g]]), NA)]
    if (!length(within))
      stop(sprintf(paste("No numeric predictor changes within the groups of %s, so random slopes",
                         "cannot be estimated. Use random = \"intercept\"."), g), call. = FALSE)
    sprintf("(1 + %s | %s)", paste(q(within), collapse = " + "), q(g))
  }, "")
  stats::as.formula(sprintf("%s + %s", deparse1(fixed), paste(rnd, collapse = " + ")),
                    env = baseenv())
}

#' Whether `v` takes more than one value inside at least one group.
#' @noRd
.varies_within <- function(v, g) {
  ok <- !is.na(v) & !is.na(g)
  d <- data.table::data.table(v = v[ok], g = g[ok])
  any(d[, data.table::uniqueN(v), by = g]$V1 > 1L)
}

#' Readable errors for the usual reasons lme4 cannot fit a model.
#' @noRd
.lmer_error <- function(msg, data = NULL, vars = NULL) {
  if (grepl("rank deficient", msg))
    return(paste("The fixed predictors are collinear, so their coefficients cannot be",
                 "estimated. Drop one of the predictors involved."))
  if (grepl("number of levels of each grouping factor must be < number of observations", msg,
            fixed = TRUE) || grepl("number of observations \\(=[0-9]+\\) <=", msg))
    return(paste("There are not more observations than random effects: each group needs",
                 "more than one observation (and more than one per random slope)."))
  if (grepl("grouping factors must have > 1 sampled level", msg, fixed = TRUE))
    return("The groups column has a single group; random effects need two or more groups.")
  if (grepl("contrasts can be applied only to factors with 2 or more levels", msg, fixed = TRUE))
    return(.one_level_msg(data, vars))
  sprintf("The model could not be fitted: %s", msg)
}

#' Readable error for a categorical predictor left with a single level.
#' @noRd
.one_level_msg <- function(data = NULL, vars = NULL) {
  one <- character()
  if (!is.null(data) && length(vars)) {
    vars <- intersect(vars, names(data))
    cc <- stats::complete.cases(as.data.frame(data)[vars])
    one <- vars[vapply(vars, function(v) {
      val <- data[[v]][cc]
      (is.character(val) || is.factor(val) || is.logical(val)) &&
        length(unique(val)) < 2L
    }, NA)]
  }
  sprintf(paste0("%s has a single level in the rows with complete data, so it cannot be ",
                 "compared: a categorical predictor needs at least two levels with data."),
          if (length(one)) .and(sprintf("`%s`", one)) else "A categorical predictor")
}

#' beta = b times SD of the term over SD of the response (numeric terms),
#' b over SD of the response (factors), from the fixed design matrix.
#' @noRd
.lmm_beta_scale <- function(X, terms, y) {
  n <- nrow(X)
  cm <- colMeans(X)
  sx <- sqrt(pmax(colSums(X^2) - n * cm^2, 0) / (n - 1))
  unname(ifelse(terms$kind == "numeric", sx / stats::sd(y),
                ifelse(terms$kind == "factor", 1 / stats::sd(y), NA_real_)))
}

#' Standard deviations of the random effects and of the residuals.
#' @noRd
.lmm_random <- function(fit) {
  vc <- as.data.frame(lme4::VarCorr(fit))
  vc <- vc[is.na(vc$var2), , drop = FALSE]
  data.table::data.table(group = vc$grp,
                         term = ifelse(is.na(vc$var1), "Residual", vc$var1),
                         variance = vc$vcov, sd = vc$sdcor)
}

#' Correlations between the random effects of a group.
#' @noRd
.lmm_cor <- function(fit) {
  vc <- as.data.frame(lme4::VarCorr(fit))
  vc <- vc[!is.na(vc$var2), , drop = FALSE]
  data.table::data.table(group = vc$grp, term1 = vc$var1, term2 = vc$var2, r = vc$sdcor)
}

#' Type III F test of every term, with the chosen degrees of freedom.
#' @noRd
.lmm_anova <- function(mt, ddf, tm) {
  if (!any(!tm$intercept)) return(NULL)
  a <- .quiet(stats::anova(mt, type = 3, ddf = ddf))
  data.table::data.table(term = rownames(a), statistic = a[["F value"]], df = a[["NumDF"]],
                         df.error = a[["DenDF"]], p.value = a[["Pr(>F)"]])
}

#' Marginal and conditional R squared (Nakagawa & Schielzeth, 2013, with
#' random slopes as in Johnson, 2014) and the adjusted ICC (Nakagawa et al.,
#' 2017). The variance of a random term is the mean over rows of z' S z, with
#' z the row of its model matrix and S its covariance matrix.
#' @noRd
.lmm_r2 <- function(fit) {
  vf <- stats::var(drop(lme4::getME(fit, "X") %*% lme4::fixef(fit)))
  mm <- lme4::getME(fit, "mmList")
  vc <- lme4::VarCorr(fit)
  vr <- sum(vapply(seq_along(mm), function(k) {
    Z <- mm[[k]]
    S <- vc[[k]]
    mean(rowSums((Z %*% S) * Z))
  }, 0))
  s2 <- stats::sigma(fit)^2
  tot <- vf + vr + s2
  list(r2m = vf / tot, r2c = (vf + vr) / tot, icc = vr / (vr + s2),
       var_fixed = vf, var_random = vr, var_residual = s2)
}

#' Test of all fixed effects, variance explained, residual SD and criteria.
#' @noRd
.lmm_fit_stats <- function(fit, mt, ddf, tm, n) {
  p <- nrow(tm)
  int <- any(tm$intercept)
  stat <- pval <- df1 <- df2 <- NA_real_
  if (p > int) {
    L <- diag(p)[!tm$intercept, , drop = FALSE]
    jt <- .quiet(lmerTest::contest(mt, L, joint = TRUE, ddf = ddf))
    stat <- jt[["F value"]]
    df1 <- jt[["NumDF"]]
    df2 <- jt[["DenDF"]]
    pval <- jt[["Pr(>F)"]]
  }
  r2 <- .lmm_r2(fit)
  ll <- stats::logLik(fit)
  k <- attr(ll, "df")
  list(statistic = stat, df = df1, df.error = df2, p.value = pval, r2 = r2$r2m,
       r2c = r2$r2c, icc = r2$icc, adj.r2 = NA_real_, variances = r2[4:6],
       sigma = stats::sigma(fit), logLik = as.numeric(ll), aic = stats::AIC(fit),
       bic = stats::BIC(fit), n_par = k, n = n,
       test = sprintf("F test (%s df)", ddf))
}

#' The checks of a linear mixed model.
#' @noRd
.lmm_checks <- function(fit, X, conds, alpha = 0.05) {
  row <- function(check, group, test, statistic, p.value, met, note)
    data.table::data.table(check = check, group = group, test = test, statistic = statistic,
                           p.value = p.value, met = met, note = note)
  e <- stats::residuals(fit)
  nr <- .normality(e, alpha)
  rows <- list(row("normality", "residuals", "Shapiro-Wilk", nr$statistic, nr$p.value,
                   nr$decision, nr$note))
  # Random effects: one check per group and term, except those estimated as
  # zero (the singular-fit check reports them).
  re <- lme4::ranef(fit)
  sds <- .lmm_random(fit)
  for (g in names(re)) {
    for (term in names(re[[g]])) {
      s <- sds$sd[sds$group == g & sds$term == term]
      if (!length(s) || s[1L] < 1e-6 * stats::sigma(fit)) next
      nrm <- .normality(re[[g]][[term]], alpha)
      rows[[length(rows) + 1L]] <- row(
        "normality", sprintf("random %s (%s)", if (term == "(Intercept)") "intercepts"
                             else sprintf("slopes of %s", term), g),
        "Shapiro-Wilk", nrm$statistic, nrm$p.value, nrm$decision, nrm$note)
    }
  }
  fv <- stats::fitted(fit)
  if (stats::var(fv) > 0) {
    u <- e^2
    bp <- length(e) * stats::cor(u, fv)^2
    pv <- stats::pchisq(bp, 1, lower.tail = FALSE)
    rows[[length(rows) + 1L]] <- row("variance", "residuals",
                                     "Breusch-Pagan (studentized, on the fitted values)", bp, pv,
                                     pv > alpha, "df = 1")
  }
  g <- .gvif(stats::terms(fit), X)
  if (!is.null(g)) {
    worst <- which.max(g$adj)
    rows[[length(rows) + 1L]] <- row("multicollinearity", "predictors",
                                     "Variance inflation factor", g$gvif[worst], NA_real_,
                                     all(g$adj <= sqrt(5)),
                                     sprintf("largest for %s", g$term[worst]))
  }
  sing <- lme4::isSingular(fit)
  rows[[length(rows) + 1L]] <- row(
    "singular fit", "random effects", "Boundary (singular) fit", NA_real_, NA_real_, !sing,
    if (sing) "a variance is estimated as zero or a correlation as -1 or 1" else NA_character_)
  cv <- .lmm_converged(fit, conds)
  rows[[length(rows) + 1L]] <- row("convergence", "optimizer", "Gradient at the optimum",
                                   cv$gradient, NA_real_, cv$ok, cv$note)
  data.table::rbindlist(rows)
}

#' Convergence: the optimizer's own code and, when lme4 computed the
#' derivatives, the scaled gradient at the optimum (below 0.001, as in the
#' lme4 documentation, ?lme4::convergence).
#' @noRd
.lmm_converged <- function(fit, conds) {
  oi <- fit@optinfo
  ok <- identical(as.integer(oi$conv$opt), 0L)
  grad <- NA_real_
  d <- oi$derivs
  if (!is.null(d) && !is.null(d$Hessian)) {
    rel <- tryCatch(solve(d$Hessian, d$gradient), error = function(e) NULL)
    if (!is.null(rel)) {
      grad <- max(pmin(abs(rel), abs(d$gradient)))
      ok <- ok && grad < 0.001
    }
  }
  bad <- grep("unidentifiable|failed to converge|degenerate", conds, value = TRUE)
  if (is.na(grad) && length(bad)) ok <- FALSE
  note <- if (ok) NA_character_ else if (is.na(grad))
    "the optimizer did not report convergence" else
    "the gradient at the optimum is not close to zero; rescale the predictors or simplify the random part"
  list(ok = ok, gradient = grad, note = note)
}

# The formula helpers moved from lme4 to reformulas (lme4 >= 1.1-36); use
# reformulas where it is installed, so that newer lme4 gives no warning.
.findbars <- function(f) {
  if (requireNamespace("reformulas", quietly = TRUE)) reformulas::findbars(f)
  else lme4::findbars(f)
}
.nobars <- function(f) {
  if (requireNamespace("reformulas", quietly = TRUE)) reformulas::nobars(f)
  else lme4::nobars(f)
}
