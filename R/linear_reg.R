#' Linear regression
#'
#' Fits a linear model by ordinary least squares, checks its assumptions and
#' returns one row per coefficient, with its confidence interval, t test and
#' standardized coefficient, ready for [lablr()], [results_text()] and
#' [methods_text()].
#'
#' Name the predictors in `x` and the response in `y` for simple, multiple and
#' polynomial regression, or give a `formula` for anything [stats::lm()]
#' accepts: interactions (`a * b`), transformations (`log(dose)`) or splines
#' (`splines::ns(age, 3)`).
#'
#' **Checks.** The residuals are checked for normality (Shapiro-Wilk, up to
#' 5000 residuals; above that the coefficients are approximately normal
#' whatever the residuals), constant variance (the studentized Breusch-Pagan
#' test of Koenker, 1981), multicollinearity (generalized variance inflation
#' factors, Fox & Monette, 1992, for models without interactions or powers,
#' where they are not meaningful) and influential rows (Cook's distance
#' above 1).
#'
#' **Standard errors.** With `type = "auto"` (default), the usual standard
#' errors are kept when the variance of the residuals is constant and replaced
#' by the heteroscedasticity-consistent HC3 estimator (Long & Ervin, 2000)
#' when the Breusch-Pagan test rejects it. `type = "p"` always uses the usual
#' ones and `type = "r"` always uses HC3. The model F test follows the same
#' choice (a Wald test with HC3).
#'
#' **Standardized coefficients.** `beta` is the change in the response, in
#' standard deviations, per standard deviation of a numeric term, or between
#' the levels of a factor (standardizing only the response). It is left
#' empty for terms that mix factors and numbers.
#'
#' **Large data.** Everything is computed from the QR decomposition that
#' [stats::lm()] already holds, without matrices of size n by n, so the time
#' grows linearly with the number of rows.
#'
#' @param data A data frame.
#' @param x Predictors, named with or without quotes, in `c()` or as a range
#'   (`age:bmi`). Ignored when `formula` is given.
#' @param y The numeric response. Ignored when `formula` is given.
#' @param formula A model formula (`y ~ a + b`), for models that `x` and `y`
#'   cannot describe.
#' @param type `"auto"` (default), `"p"` (usual standard errors) or `"r"`
#'   (HC3 standard errors). See Details.
#' @param degree Degree of the polynomial for each numeric predictor in `x`
#'   (1, the default, is a straight line; 2 adds a squared term).
#' @param conf.level Confidence level of the intervals. Default `0.95`.
#' @param character.only `TRUE` to give the column names as strings held in
#'   variables; names with or without quotes are read either way.
#' @param ... Not used; unknown arguments give a warning.
#'
#' @returns A `writR_reg` table (a `data.table`) with one row per
#'   coefficient and the columns of a [writR result][writR-result]: `x` holds
#'   the coefficient, `estimate` the unstandardized coefficient *b* with its
#'   confidence interval, `statistic` and `df` its t test; `std.error`,
#'   `beta`, `beta.low` and `beta.high` are added. The model test, R squared,
#'   adjusted R squared, AIC and BIC are in `attr(, "info")$fit`, the checks in
#'   [check_assumptions()] and the fitted [stats::lm()] model in
#'   `attr(, "model")`.
#'
#' @references
#' Cook, R. D. (1977). Detection of influential observation in linear
#' regression. *Technometrics*, 19(1), 15-18. \doi{10.1080/00401706.1977.10489493}
#'
#' Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics.
#' *Journal of the American Statistical Association*, 87(417), 178-183.
#' \doi{10.1080/01621459.1992.10475190}
#'
#' Koenker, R. (1981). A note on studentizing a test for heteroscedasticity.
#' *Journal of Econometrics*, 17(1), 107-112. \doi{10.1016/0304-4076(81)90062-2}
#'
#' Long, J. S., & Ervin, L. H. (2000). Using heteroscedasticity consistent
#' standard errors in the linear regression model. *The American
#' Statistician*, 54(3), 217-224. \doi{10.1080/00031305.2000.10474549}
#'
#' @seealso [mixed_reg()] for grouped or repeated data, [nonlinear_reg()]
#'   for curves that are not linear in their parameters, [compare_models()] to choose between models, [corr_test()]
#'   for the association of two variables.
#'
#' @examples
#' # Simple regression
#' fit <- linear_reg(clinic, sbp_pre, sbp_post)
#' fit
#' results_text(fit)
#'
#' # Multiple regression with a factor
#' linear_reg(clinic, c(sbp_pre, age, arm), sbp_post)
#'
#' # A curve: a quadratic term for each numeric predictor
#' linear_reg(mtcars, hp, mpg, degree = 2)
#'
#' # Any model formula: an interaction
#' linear_reg(clinic, formula = sbp_post ~ sbp_pre * arm)
#' @export
linear_reg <- function(data, x, y, formula = NULL, type = "auto", degree = 1,
                       conf.level = 0.95, character.only = FALSE, ...) {
  .check_dots(..., .fn = "linear_reg")
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  .check_flag(character.only, "character.only")
  type <- .resolve_type(type)
  if (type == "np")
    stop("`type` must be \"auto\", \"p\" or \"r\"; rank-based regression is not available.",
         call. = FALSE)
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  .check_scalar(degree, "degree", 1, 5)
  if (degree != round(degree)) stop("`degree` must be a whole number.", call. = FALSE)
  env <- parent.frame()
  if (is.null(formula)) {
    if (missing(x) || missing(y))
      stop("Give the predictors `x` and the response `y`, or a `formula`.", call. = FALSE)
    if (!character.only) x <- .select_cols(substitute(x), data, env, "x")
    if (!character.only) y <- .select_cols(substitute(y), data, env, "y")
    .check_columns(data, c(x, y), "x")
    if (length(y) != 1L) stop("`y` must name one column.", call. = FALSE)
    if (y %in% x) stop("The response cannot also be a predictor.", call. = FALSE)
    .check_response(data[[y]], y)
    formula <- .reg_formula(data, x, y, degree)
  } else {
    if (!inherits(formula, "formula") || length(formula) != 3L)
      stop("`formula` must be a two-sided formula, such as y ~ a + b.", call. = FALSE)
    if (length(.findbars(formula)))
      stop("`formula` has random effects, such as (1 | subject): fit it with mixed_reg().",
           call. = FALSE)
    miss <- setdiff(all.vars(formula), names(data))
    if (length(miss))
      stop(sprintf("`formula` uses %s, which %s not in `data`.%s",
                   .and(sprintf("\"%s\"", miss)), if (length(miss) == 1L) "is" else "are",
                   .did_you_mean(miss[1L], names(data))), call. = FALSE)
    environment(formula) <- env
  }

  fit <- tryCatch(stats::lm(formula, data = data, na.action = stats::na.omit),
                  error = function(e) {
                    msg <- conditionMessage(e)
                    stop(if (grepl("contrasts can be applied only to factors", msg, fixed = TRUE))
                           .one_level_msg(data, all.vars(formula))
                         else sprintf("The model could not be fitted: %s", msg), call. = FALSE)
                  })
  mf <- fit$model
  yv <- stats::model.response(mf)
  .check_response(yv, deparse(formula[[2L]]))
  n <- nrow(mf)
  if (fit$rank < length(stats::coef(fit))) {
    al <- names(stats::coef(fit))[is.na(stats::coef(fit))]
    stop(sprintf("The predictors are collinear: %s cannot be estimated. Drop one of the predictors involved.",
                 .and(al)), call. = FALSE)
  }
  if (fit$df.residual < 1L)
    stop("There are not more rows than coefficients, so the model cannot be tested.",
         call. = FALSE)

  core <- .lm_core(fit)
  checks <- .lm_checks(fit, core)
  selection <- if (type == "auto") "auto" else "user"
  if (type == "auto") type <- if (isFALSE(checks[check == "variance", met][1L])) "r" else "p"
  V <- if (type == "r") core$hc3 else core$vcov
  tab <- .coef_table(fit, V, conf.level)
  info_terms <- .term_info(stats::terms(fit), names(stats::coef(fit)), mf, core$X,
                            fit$xlevels)
  sc <- .beta_scale(core, info_terms, yv)

  ylab <- deparse(formula[[2L]])
  method <- if (type == "r") "Linear regression with HC3 standard errors" else "Linear regression"
  res <- data.table::data.table(
    y = ylab, x = info_terms$label, statistic = tab$t, df = fit$df.residual,
    df.error = NA_real_, p.value = tab$p, method = method, alternative = "two.sided",
    estimate = tab$b, conf.level = conf.level, conf.low = tab$lo, conf.high = tab$hi,
    effectsize = "Unstandardized coefficient", n_obs = n,
    std.error = tab$se, beta = tab$b * sc, beta.low = tab$lo * sc, beta.high = tab$hi * sc)
  # A standardized coefficient is read alone, so it is left out for the
  # intercept and for terms read together with others (powers, interactions,
  # transformations).
  alone <- vapply(seq_len(nrow(info_terms)), function(i)
    !info_terms$intercept[i] && .simple_term(info_terms, i) != "other", NA)
  res[!alone, c("beta", "beta.low", "beta.high") := NA_real_]
  vars <- setdiff(all.vars(stats::delete.response(stats::terms(fit))), character())
  data.table::setattr(res, "model", fit)
  data.table::setattr(res, "assumptions", checks)
  data.table::setattr(res, "info", list(
    kind = "lm", type = type, selection = selection, predictors = vars,
    response = ylab, vcov = V, data = .used_data(data, formula, mf),
    terms = info_terms, degree = degree, formula = formula,
    fit = .lm_fit_stats(fit, core, V, type),
    removed = .removed(nrow(data) - n, "rows")))
  data.table::setattr(res, "class", c("writR_reg", class(res)))
  res[]
}

beta <- beta.low <- beta.high <- check <- met <- NULL

#' The rows and columns of `data` that the model used, for plots.
#' @noRd
.used_data <- function(data, formula, mf) {
  vars <- intersect(all.vars(formula), names(data))
  # The model frame already holds the variables that enter the model as they
  # are, so a copy is kept only for transformed ones (log(dose)).
  if (all(vars %in% names(mf))) return(NULL)
  out <- data.table::as.data.table(as.data.frame(data)[vars])
  omit <- attr(mf, "na.action")
  if (length(omit)) out <- out[-as.integer(omit)]
  out
}

#' The formula of a regression named by columns, with powers of the numeric
#' predictors up to `degree`.
#' @noRd
.reg_formula <- function(data, x, y, degree) {
  q <- function(v) sprintf("`%s`", gsub("`", "\\\\`", v))
  terms <- unlist(lapply(x, function(v) {
    if (is.numeric(data[[v]]) && degree > 1L)
      c(q(v), sprintf("I(%s^%d)", q(v), seq.int(2L, degree)))
    else q(v)
  }))
  stats::as.formula(sprintf("%s ~ %s", q(y), paste(terms, collapse = " + ")),
                    env = baseenv())
}

#' Quantities shared by every computation on a fitted lm, from its QR
#' decomposition.
#' @noRd
.lm_core <- function(fit, X = stats::model.matrix(fit)) {
  core <- .ls_core(fit$qr, X, stats::residuals(fit),
                   fit$df.residual, names(stats::coef(fit)))
  core$qr <- fit$qr
  core
}

#' Least-squares quantities from the QR decomposition of the design (or, for
#' nonlinear models, gradient) matrix `X`: (X'X)^-1, leverages, the residual
#' variance and the usual and HC3 covariance matrices of the coefficients.
#' Nothing of size n by n is formed, so the cost is linear in the rows.
#' @noRd
.ls_core <- function(qr, X, e, df, nm) {
  p <- qr$rank
  Rinv <- backsolve(qr.R(qr)[seq_len(p), seq_len(p), drop = FALSE], diag(p))
  ord <- order(qr$pivot[seq_len(p)])
  XtXi <- tcrossprod(Rinv)[ord, ord, drop = FALSE]
  # Leverages from Q = X R^-1 (with the pivoting of the decomposition),
  # one matrix product instead of forming Q from the Householder reflections.
  Q <- X[, qr$pivot[seq_len(p)], drop = FALSE] %*% Rinv
  h <- pmin(rowSums(Q^2), 1 - 1e-12)
  s2 <- sum(e^2) / df
  # HC3: the sandwich with each squared residual inflated by its leverage.
  meat <- crossprod(X * (e / (1 - h)))
  hc3 <- XtXi %*% meat %*% XtXi
  dimnames(XtXi) <- dimnames(hc3) <- list(nm, nm)
  list(XtXi = XtXi, vcov = s2 * XtXi, hc3 = hc3, h = h, e = e, s2 = s2, X = X,
       R = qr.R(qr)[seq_len(p), seq_len(p), drop = FALSE], pivot = qr$pivot[seq_len(p)])
}

#' Coefficients, standard errors, t tests and confidence intervals.
#' @noRd
.coef_table <- function(fit, V, conf.level) {
  b <- stats::coef(fit)
  se <- sqrt(diag(V))
  t <- b / se
  df <- fit$df.residual
  q <- stats::qt(1 - (1 - conf.level) / 2, df)
  list(b = unname(b), se = unname(se), t = unname(t),
       p = unname(2 * stats::pt(abs(t), df, lower.tail = FALSE)),
       lo = unname(b - q * se), hi = unname(b + q * se))
}

#' Model test, R squared, adjusted R squared, residual SD, AIC and BIC.
#' @noRd
.lm_fit_stats <- function(fit, core, V, type) {
  y <- stats::model.response(stats::model.frame(fit))
  n <- length(y)
  int <- attr(stats::terms(fit), "intercept") == 1L
  rss <- sum(core$e^2)
  tss <- if (int) sum((y - mean(y))^2) else sum(y^2)
  p <- fit$rank
  q <- p - int
  df2 <- fit$df.residual
  r2 <- if (tss > 0) 1 - rss / tss else NA_real_
  adj <- if (is.na(r2)) NA_real_ else 1 - (1 - r2) * (n - int) / df2
  stat <- pval <- NA_real_
  if (q > 0L) {
    idx <- if (int) -1L else seq_len(p)
    b <- stats::coef(fit)[idx]
    if (type == "r") {
      stat <- drop(crossprod(b, solve(V[idx, idx, drop = FALSE], b))) / q
    } else {
      stat <- ((tss - rss) / q) / (rss / df2)
    }
    pval <- stats::pf(stat, q, df2, lower.tail = FALSE)
  }
  ll <- -n / 2 * (log(2 * pi) + log(rss / n) + 1)
  k <- p + 1
  list(statistic = stat, df = q, df.error = df2, p.value = pval, r2 = r2, adj.r2 = adj,
       sigma = sqrt(core$s2), logLik = ll, aic = -2 * ll + 2 * k, bic = -2 * ll + log(n) * k,
       n_par = k, n = n, test = if (type == "r") "Wald F test with HC3 standard errors"
                               else "F test")
}

#' Names and kinds of the coefficients: "arm [exercise]", "age^2", "a x b".
#' @noRd
.term_info <- function(tt, nm, mf, X, xlev = NULL) {
  assign <- attr(X, "assign")
  labs <- attr(tt, "term.labels")
  fac <- attr(tt, "factors")
  is_fac <- vapply(mf, function(v) is.factor(v) || is.character(v) || is.logical(v), NA)
  kind <- character(length(nm))
  label <- nm
  variable <- rep(NA_character_, length(nm))
  level <- reference <- rep(NA_character_, length(nm))
  for (j in seq_along(nm)) {
    a <- assign[j]
    if (a == 0L) {
      kind[j] <- "intercept"
      label[j] <- "(Intercept)"
      next
    }
    tl <- labs[a]
    used <- rownames(fac)[fac[, tl] > 0]
    fv <- used[is_fac[used]]
    variable[j] <- tl
    kind[j] <- if (!length(fv)) "numeric" else if (length(fv) == length(used)) "factor" else "mixed"
    pieces <- strsplit(nm[j], ":", fixed = TRUE)[[1L]]
    if (length(pieces) != length(used)) pieces <- rep(nm[j], length(used))
    shown <- vapply(seq_along(used), function(i) {
      u <- used[i]
      pc <- pieces[i]
      clean <- gsub("`", "", pc)
      if (is_fac[u]) {
        lev <- substring(clean, nchar(u) + 1L)
        if (length(used) == 1L) {
          level[j] <<- lev
          reference[j] <<- (xlev[[u]] %||% levels(factor(mf[[u]])))[1L]
        }
        return(sprintf("%s [%s]", u, lev))
      }
      .pretty_term(clean)
    }, "")
    label[j] <- paste(shown, collapse = paste0(" ", .sym("\u00d7", "x"), " "))
  }
  data.table::data.table(coef = nm, label = label, variable = variable, kind = kind,
                         level = level, reference = reference, intercept = kind == "intercept")
}

#' "I(age^2)" reads as "age^2".
#' @noRd
.pretty_term <- function(s) {
  s <- sub("^I\\((.*)\\)$", "\\1", s)
  s
}

#' Factor that turns b into beta: SD of the term over SD of the response for
#' numeric terms, 1 over SD of the response for factors, NA when mixed.
#' @noRd
.beta_scale <- function(core, terms, y) {
  sy <- stats::sd(y)
  n <- nrow(core$X)
  cm <- colMeans(core$X)
  # Column sums of squares from R (X'X = R'R), so X is not copied again.
  p <- ncol(core$XtXi)
  ss <- numeric(p)
  ss[core$pivot] <- colSums(core$R^2)
  sx <- sqrt(pmax(ss - n * cm^2, 0) / (n - 1))
  out <- ifelse(terms$kind == "numeric", sx / sy,
                ifelse(terms$kind == "factor", 1 / sy, NA_real_))
  unname(out)
}

#' The assumption checks of a linear model, all from its QR decomposition.
#' @noRd
.lm_checks <- function(fit, core, alpha = 0.05) {
  rows <- list()
  nr <- .normality(core$e, alpha)
  rows[[1L]] <- data.table::data.table(check = "normality", group = "residuals",
                                       test = "Shapiro-Wilk", statistic = nr$statistic,
                                       p.value = nr$p.value, met = nr$decision, note = nr$note)
  p <- fit$rank
  n <- length(core$e)
  if (p > 1L) {
    # Studentized Breusch-Pagan (Koenker): n R^2 of e^2 on the predictors.
    u <- core$e^2
    # Fitted values of u on X through (X'X)^-1, without another pass of the
    # Householder reflections.
    fu <- drop(core$X %*% (core$XtXi %*% crossprod(core$X, u)))
    r2 <- sum((fu - mean(u))^2) / sum((u - mean(u))^2)
    bp <- n * r2
    pv <- stats::pchisq(bp, p - 1L, lower.tail = FALSE)
    rows[[2L]] <- data.table::data.table(check = "variance", group = "residuals",
                                         test = "Breusch-Pagan (studentized)", statistic = bp,
                                         p.value = pv, met = pv > alpha,
                                         note = sprintf("df = %d", p - 1L))
  }
  g <- .gvif(stats::terms(fit), core$X)
  if (!is.null(g)) {
    worst <- which.max(g$adj)
    rows[[length(rows) + 1L]] <- data.table::data.table(
      check = "multicollinearity", group = "predictors", test = "Variance inflation factor",
      statistic = g$gvif[worst], p.value = NA_real_, met = all(g$adj <= sqrt(5)),
      note = sprintf("largest for %s", g$term[worst]))
  }
  cook <- core$e^2 / (p * core$s2) * core$h / (1 - core$h)^2
  w <- which.max(cook)
  rows[[length(rows) + 1L]] <- data.table::data.table(
    check = "influence", group = "rows", test = "Cook's distance", statistic = cook[w],
    p.value = NA_real_, met = cook[w] <= 1,
    note = sprintf("largest at row %s", names(core$e)[w] %||% w))
  data.table::rbindlist(rows)
}

#' Generalized variance inflation factors (Fox & Monette, 1992), one per term,
#' for models with an intercept, two or more terms and neither interactions
#' nor powers.
#' @noRd
.gvif <- function(tt, X) {
  labs <- attr(tt, "term.labels")
  if (attr(tt, "intercept") != 1L || length(labs) < 2L) return(NULL)
  if (any(attr(tt, "order") > 1L) || any(grepl("^I\\(|^poly\\(|\\^", labs))) return(NULL)
  a <- attr(X, "assign")[-1L]
  X <- X[, -1L, drop = FALSE]
  R <- stats::cor(X)
  dR <- det(R)
  gv <- vapply(seq_along(labs), function(k) {
    i <- which(a == k)
    det(R[i, i, drop = FALSE]) * det(R[-i, -i, drop = FALSE]) / dR
  }, 0)
  dfk <- tabulate(a, length(labs))
  list(term = labs, gvif = gv, adj = gv^(1 / (2 * dfk)))
}

