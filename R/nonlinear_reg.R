#' Nonlinear regression
#'
#' Fits a curve that is not linear in its parameters (growth, saturation or
#' decay) by nonlinear least squares, checks the residuals and returns one row
#' per parameter, with its confidence interval and t test, ready for
#' [lablr()], [results_text()] and [methods_text()].
#'
#' The built-in models find their own starting values, so only the data are
#' needed:
#'
#' | `model` | Curve | Parameters |
#' |---|---|---|
#' | `"logistic"` | \eqn{Asym / (1 + e^{(xmid - x) / scal})} | upper asymptote, x at half of it, scale |
#' | `"gompertz"` | \eqn{Asym \, e^{-b_2 b_3^x}} | upper asymptote, displacement, rate |
#' | `"michaelis-menten"` | \eqn{Vm \, x / (K + x)} | maximum, x at half of it |
#' | `"asymptotic"` | \eqn{Asym + (R0 - Asym) e^{-e^{lrc} x}} | asymptote, value at 0, log rate |
#' | `"exponential"` | \eqn{a \, e^{b x}} | value at 0, rate |
#' | `"power"` | \eqn{a \, x^b} | value at 1, exponent |
#'
#' For any other curve give a `formula` with the parameters as names that are
#' not columns of `data`, and their starting values in `start`, for example
#' `formula = y ~ a * (1 - exp(-k * x))` and `start = c(a = 10, k = 0.1)`.
#'
#' **Checks.** The residuals are checked for normality (Shapiro-Wilk) and for
#' constant variance (studentized Breusch-Pagan test of the squared residuals
#' on the fitted values). With `type = "auto"` (default) the usual standard
#' errors are replaced by HC3 heteroscedasticity-consistent ones, computed
#' from the gradient of the curve, when the variance is not constant.
#'
#' **Intervals.** Confidence intervals are Wald intervals from the t
#' distribution, which are exact for a model that is linear in its parameters
#' and close to exact when the curve is nearly linear around the estimates.
#'
#' @inheritParams linear_reg
#' @param x The numeric predictor (the x axis of the curve). Ignored when
#'   `formula` is given.
#' @param model The curve: `"logistic"` (default), `"gompertz"`,
#'   `"michaelis-menten"`, `"asymptotic"`, `"exponential"` or `"power"`.
#'   Ignored when `formula` is given.
#' @param formula A model formula with parameters, such as
#'   `y ~ a * exp(b * x)`, for a curve that `model` does not cover.
#' @param start Starting values of the parameters of `formula`, as a named
#'   vector or list. Required with `formula`; with `model` they replace the
#'   automatic starting values.
#' @param type `"auto"` (default), `"p"` (usual standard errors) or `"r"`
#'   (HC3 standard errors).
#'
#' @returns A `writR_reg` table (a `data.table`) with one row per parameter
#'   and the columns of a [writR result][writR-result]: `x` holds the
#'   parameter and `estimate` its value with its confidence interval;
#'   `std.error` and `description` (what the parameter means) are added. The
#'   residual standard deviation, pseudo R squared, AIC and BIC are in
#'   `attr(, "info")$fit`, the checks in [check_assumptions()] and the
#'   fitted [stats::nls()] model in `attr(, "model")`.
#'
#' @references
#' Bates, D. M., & Watts, D. G. (1988). *Nonlinear regression analysis and
#' its applications*. Wiley. \doi{10.1002/9780470316757}
#'
#' Pinheiro, J. C., & Bates, D. M. (2000). *Mixed-effects models in S and
#' S-PLUS*. Springer. \doi{10.1007/b98882}
#'
#' @seealso [linear_reg()] for models linear in their parameters (including
#'   polynomials), [compare_models()] to choose between curves.
#'
#' @examples
#' # Saturation: reaction rate by substrate concentration
#' treated <- Puromycin[Puromycin$state == "treated", ]
#' fit <- nonlinear_reg(treated, conc, rate, model = "michaelis-menten")
#' fit
#' results_text(fit)
#'
#' # Growth: height of loblolly pines by age
#' nonlinear_reg(Loblolly, age, height, model = "asymptotic")
#'
#' # Any curve, with starting values
#' nonlinear_reg(treated, formula = rate ~ Vm * conc / (K + conc),
#'               start = c(Vm = 200, K = 0.1))
#' @export
nonlinear_reg <- function(data, x, y, model = "logistic", formula = NULL, start = NULL,
                          type = "auto", conf.level = 0.95, character.only = FALSE, ...) {
  .check_dots(..., .fn = "nonlinear_reg")
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  .check_flag(character.only, "character.only")
  type <- .resolve_type(type)
  if (type == "np")
    stop("`type` must be \"auto\", \"p\" or \"r\"; rank-based regression is not available.",
         call. = FALSE)
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  if (!is.null(start) && (is.null(names(start)) || any(!nzchar(names(start))) ||
                          !all(vapply(start, function(v) is.numeric(v) && length(v) == 1L &&
                                        is.finite(v), NA))))
    stop("`start` must be named numbers, such as c(a = 10, b = 0.1).", call. = FALSE)
  env <- parent.frame()
  if (is.null(formula)) {
    if (missing(x) || missing(y))
      stop("Give the predictor `x` and the response `y`, or a `formula` with `start`.",
           call. = FALSE)
    if (!character.only) x <- .select_cols(substitute(x), data, env, "x")
    if (!character.only) y <- .select_cols(substitute(y), data, env, "y")
    .check_columns(data, c(x, y), "x")
    if (length(x) != 1L || length(y) != 1L)
      stop("`x` and `y` must each name one column.", call. = FALSE)
    model <- .check_choice(tolower(model), "model", names(.nls_models))
    spec <- .nls_models[[model]]
    d <- stats::na.omit(data.frame(x = data[[x]], y = data[[y]]))
    .check_numeric(d$x, x)
    .check_response(d$y, y)
    removed <- nrow(data) - nrow(d)
    if (nrow(d) <= length(spec$par))
      stop(sprintf("The %s model has %d parameters and needs more rows than that.",
                   model, length(spec$par)), call. = FALSE)
    st <- if (is.null(start)) spec$start(d) else {
      if (!setequal(names(start), spec$par))
        stop(sprintf("`start` must give %s for the %s model.",
                     .and(spec$par), model), call. = FALSE)
      start
    }
    fit <- .nls_fit(spec$formula, d, st, spec$self_start && is.null(start))
    xvar <- "x"
    yvar <- "y"
    resp <- y
    pred <- x
    desc <- spec$desc
    model_name <- model
    shown <- spec$shown
  } else {
    if (!inherits(formula, "formula") || length(formula) != 3L)
      stop("`formula` must be a two-sided formula, such as y ~ a * exp(b * x).", call. = FALSE)
    if (is.null(start))
      stop("Give the starting values of the parameters of `formula` in `start`.", call. = FALSE)
    vars <- intersect(all.vars(formula), names(data))
    par <- setdiff(all.vars(formula[[3L]]), names(data))
    miss <- setdiff(par, names(start))
    if (length(miss))
      stop(sprintf("`start` has no value for %s; it must name every parameter of `formula`.",
                   .and(miss)), call. = FALSE)
    if (length(extra <- setdiff(names(start), par)))
      stop(sprintf("%s in `start` %s not a parameter of `formula`.", .and(extra),
                   if (length(extra) == 1L) "is" else "are"), call. = FALSE)
    resp <- deparse(formula[[2L]])
    if (!all(all.vars(formula[[2L]]) %in% names(data)))
      stop(sprintf("The response of `formula` uses a variable that is not in `data`."),
           call. = FALSE)
    d <- stats::na.omit(as.data.frame(data)[vars])
    removed <- nrow(data) - nrow(d)
    if (nrow(d) <= length(par))
      stop("The model needs more rows than parameters.", call. = FALSE)
    environment(formula) <- env
    fit <- .nls_fit(formula, d, start, FALSE)
    pred <- setdiff(vars, all.vars(formula[[2L]]))
    xvar <- pred[1L]
    yvar <- all.vars(formula[[2L]])[1L]
    desc <- stats::setNames(rep(NA_character_, length(par)), par)
    model_name <- "custom"
    shown <- deparse1(formula[[3L]])
  }

  b <- stats::coef(fit)
  e <- stats::residuals(fit)
  n <- length(e)
  df <- n - length(b)
  J <- fit$m$gradient()
  qrJ <- qr(J)
  if (qrJ$rank < length(b))
    stop("The parameters of the curve cannot all be estimated from these data (the gradient is singular).",
         call. = FALSE)
  core <- .ls_core(qrJ, J, e, df, names(b))
  checks <- .nls_checks(fit, e, alpha = 0.05)
  selection <- if (type == "auto") "auto" else "user"
  if (type == "auto") type <- if (isFALSE(checks[check == "variance", met][1L])) "r" else "p"
  V <- if (type == "r") core$hc3 else core$vcov
  se <- sqrt(diag(V))
  t <- b / se
  q <- stats::qt(1 - (1 - conf.level) / 2, df)
  method <- if (type == "r") "Nonlinear regression with HC3 standard errors"
            else "Nonlinear regression"
  res <- data.table::data.table(
    y = resp, x = names(b), statistic = unname(t), df = df, df.error = NA_real_,
    p.value = unname(2 * stats::pt(abs(t), df, lower.tail = FALSE)), method = method,
    alternative = "two.sided", estimate = unname(b), conf.level = conf.level,
    conf.low = unname(b - q * se), conf.high = unname(b + q * se),
    effectsize = "Parameter estimate", n_obs = n, std.error = unname(se),
    description = unname(desc[names(b)]))
  yfit <- stats::fitted(fit)
  yobs <- yfit + e
  rss <- sum(e^2)
  tss <- sum((yobs - mean(yobs))^2)
  ll <- as.numeric(stats::logLik(fit))
  k <- length(b) + 1
  data.table::setattr(res, "model", fit)
  data.table::setattr(res, "assumptions", checks)
  data.table::setattr(res, "info", list(
    kind = "nls", type = type, selection = selection, predictors = pred, response = resp,
    model_name = model_name, curve = shown, vcov = V, data = data.table::as.data.table(d),
    xvar = xvar, yvar = yvar, start = if (is.null(start)) NULL else unlist(start),
    degree = 1L,
    fit = list(statistic = NA_real_, df = NA_real_, df.error = df, p.value = NA_real_,
               r2 = if (tss > 0) 1 - rss / tss else NA_real_, adj.r2 = NA_real_,
               sigma = sqrt(rss / df), logLik = ll, aic = -2 * ll + 2 * k,
               bic = -2 * ll + log(n) * k, n_par = k, n = n,
               iterations = fit$convInfo$finIter),
    removed = .removed(removed, "rows")))
  data.table::setattr(res, "class", c("writR_reg", class(res)))
  res[]
}

description <- NULL

#' Fit with nls, with a message that helps when it does not converge.
#' @noRd
.nls_fit <- function(formula, d, start, self_start) {
  # With many rows, the self-starting values come from 5000 rows spread over
  # the range of x, and the curve is then fitted to every row from there.
  if (self_start && nrow(d) > 10000L) {
    idx <- order(d$x)[unique(round(seq(1, nrow(d), length.out = 5000L)))]
    pre <- tryCatch(stats::coef(stats::nls(formula, data = d[idx, , drop = FALSE])),
                    error = function(e) NULL)
    if (!is.null(pre)) {
      start <- pre
      self_start <- FALSE
    }
  }
  fit <- tryCatch(
    if (self_start) stats::nls(formula, data = d)
    else stats::nls(formula, data = d, start = as.list(start)),
    error = function(e) {
      stop(sprintf(paste("The curve could not be fitted: %s. Check that the model suits the",
                         "shape of the data, or give starting values close to the expected",
                         "parameters in `start`."),
                   sub("\\.$", "", conditionMessage(e))), call. = FALSE)
    })
  fit
}

#' The built-in curves: formula on columns x and y, parameters, what they
#' mean, and how to start.
#' @noRd
.nls_models <- list(
  logistic = list(
    formula = y ~ SSlogis(x, Asym, xmid, scal), par = c("Asym", "xmid", "scal"),
    self_start = TRUE, shown = "Asym / (1 + exp((xmid - x) / scal))",
    desc = c(Asym = "upper asymptote", xmid = "x at half the asymptote",
             scal = "x units to rise from half to 73% of the asymptote"),
    start = function(d) NULL),
  gompertz = list(
    formula = y ~ SSgompertz(x, Asym, b2, b3), par = c("Asym", "b2", "b3"),
    self_start = TRUE, shown = "Asym * exp(-b2 * b3^x)",
    desc = c(Asym = "upper asymptote", b2 = "displacement along x",
             b3 = "rate (between 0 and 1; smaller is faster)"),
    start = function(d) NULL),
  "michaelis-menten" = list(
    formula = y ~ SSmicmen(x, Vm, K), par = c("Vm", "K"),
    self_start = TRUE, shown = "Vm * x / (K + x)",
    desc = c(Vm = "upper asymptote", K = "x at half the asymptote"),
    start = function(d) NULL),
  asymptotic = list(
    formula = y ~ SSasymp(x, Asym, R0, lrc), par = c("Asym", "R0", "lrc"),
    self_start = TRUE, shown = "Asym + (R0 - Asym) * exp(-exp(lrc) * x)",
    desc = c(Asym = "asymptote", R0 = "value at x = 0",
             lrc = "natural logarithm of the rate constant"),
    start = function(d) NULL),
  exponential = list(
    formula = y ~ a * exp(b * x), par = c("a", "b"), self_start = FALSE,
    shown = "a * exp(b * x)",
    desc = c(a = "value at x = 0", b = "rate (growth if positive, decay if negative)"),
    start = function(d) {
      if (any(d$y <= 0))
        stop("The exponential model needs starting values in `start` when `y` has values of zero or below.",
             call. = FALSE)
      cf <- stats::coef(stats::lm(log(y) ~ x, data = d))
      c(a = exp(cf[[1L]]), b = cf[[2L]])
    }),
  power = list(
    formula = y ~ a * x^b, par = c("a", "b"), self_start = FALSE, shown = "a * x^b",
    desc = c(a = "value at x = 1", b = "exponent"),
    start = function(d) {
      if (any(d$y <= 0) || any(d$x <= 0))
        stop("The power model needs starting values in `start` when `x` or `y` has values of zero or below.",
             call. = FALSE)
      cf <- stats::coef(stats::lm(log(y) ~ log(x), data = d))
      c(a = exp(cf[[1L]]), b = cf[[2L]])
    })
)

Asym <- xmid <- scal <- b2 <- b3 <- Vm <- K <- R0 <- lrc <- NULL

#' Normality and constant variance of the residuals of a nonlinear model.
#' @noRd
.nls_checks <- function(fit, e, alpha = 0.05) {
  nr <- .normality(e, alpha)
  f <- stats::fitted(fit)
  u <- e^2
  n <- length(e)
  r2 <- if (stats::var(f) > 0) stats::cor(u, f)^2 else 0
  bp <- n * r2
  pv <- stats::pchisq(bp, 1, lower.tail = FALSE)
  data.table::data.table(
    check = c("normality", "variance"), group = "residuals",
    test = c("Shapiro-Wilk", "Breusch-Pagan (studentized, on the fitted values)"),
    statistic = c(nr$statistic, bp), p.value = c(nr$p.value, pv),
    met = c(nr$decision, pv > alpha), note = c(nr$note, "df = 1"))
}
