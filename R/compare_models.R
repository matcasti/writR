#' Compare regression models
#'
#' Compares two or more models of the same response, fitted to the same rows
#' with [linear_reg()], [mixed_reg()] or [nonlinear_reg()], by their
#' information criteria and, for nested models, by a test of what the larger
#' model adds: an F test for linear models and a likelihood-ratio test for
#' mixed models.
#'
#' **Information criteria.** For each model the table gives the AIC (Akaike,
#' 1974) and BIC (Schwarz, 1978), each model's distance from the best
#' (`delta_aic`, `delta_bic`) and its Akaike weight, the relative support for
#' the model among those compared (Burnham & Anderson, 2002). Lower AIC and
#' BIC are better; models within 2 AIC units of the best have similar
#' support. Criteria work for any models of the same data, nested or not, so
#' a straight line, a polynomial and a saturation curve can be compared.
#'
#' **F test.** When a linear model contains every term of the model listed
#' before it, the extra sum-of-squares F test asks whether the added terms
#' improve the fit. List the models from the simplest to the most complex to
#' test each step.
#'
#' **Mixed models.** Mixed models fitted by REML are refitted by maximum
#' likelihood, so that all criteria compare likelihoods of the same kind (a
#' REML likelihood depends on the fixed effects and cannot compare models
#' that differ in them; Pinheiro & Bates, 2000). When a mixed model contains
#' every fixed term and every random effect of the model before it, a
#' likelihood-ratio test (Wilks, 1938) compares them. A test that adds random
#' effects is conservative, because it tests a variance at zero, the boundary
#' of its range; the methods text says so. The R squared column holds the
#' marginal R squared of mixed models.
#'
#' @param ... Two or more results of [linear_reg()], [mixed_reg()] or
#'   [nonlinear_reg()],
#'   named to label them (`line = fit1, curve = fit2`).
#'
#' @returns A `writR_models` table (a `data.table`) with one row per model
#'   and the columns of a [writR result][writR-result]: `x` names the model,
#'   `estimate` is its Akaike weight, and `statistic`, `df`, `df.error` and
#'   `p.value` hold the F test or likelihood-ratio test against the model
#'   before it, when the two are nested linear or mixed models. `model`
#'   describes the model; `n_par` is the number of parameters counted by AIC
#'   and BIC (the coefficients, the residual variance and, for mixed models,
#'   the variances and correlations of the random effects); `r2` (the
#'   marginal R squared for mixed models), `adj.r2`, `aic`, `bic`,
#'   `delta_aic`, `delta_bic` and `weight` are added.
#'
#' @references
#' Akaike, H. (1974). A new look at the statistical model identification.
#' *IEEE Transactions on Automatic Control*, 19(6), 716-723.
#' \doi{10.1109/TAC.1974.1100705}
#'
#' Burnham, K. P., & Anderson, D. R. (2002). *Model selection and multimodel
#' inference* (2nd ed.). Springer. \doi{10.1007/b97636}
#'
#' Pinheiro, J. C., & Bates, D. M. (2000). *Mixed-effects models in S and
#' S-PLUS*. Springer. \doi{10.1007/b98882}
#'
#' Schwarz, G. (1978). Estimating the dimension of a model. *The Annals of
#' Statistics*, 6(2), 461-464. \doi{10.1214/aos/1176344136}
#'
#' Wilks, S. S. (1938). The large-sample distribution of the likelihood
#' ratio for testing composite hypotheses. *The Annals of Mathematical
#' Statistics*, 9(1), 60-62. \doi{10.1214/aoms/1177732360}
#'
#' @seealso [linear_reg()], [mixed_reg()], [nonlinear_reg()].
#'
#' @examples
#' # Is a curve better than a line?
#' line <- linear_reg(mtcars, hp, mpg)
#' quadratic <- linear_reg(mtcars, hp, mpg, degree = 2)
#' exponential <- nonlinear_reg(mtcars, hp, mpg, model = "exponential")
#' cmp <- compare_models(line = line, quadratic = quadratic, exponential = exponential)
#' cmp
#' results_text(cmp)
#' @export
compare_models <- function(...) {
  fits <- list(...)
  if (length(fits) < 2L) stop("Give two or more models to compare.", call. = FALSE)
  if (!all(vapply(fits, inherits, NA, "writR_reg")))
    stop("Every model must be a result of linear_reg(), nonlinear_reg() or mixed_reg().",
         call. = FALSE)
  lab <- names(fits) %||% character(length(fits))
  auto <- !nzchar(lab)
  lab[auto] <- sprintf("Model %d", which(auto))
  if (anyDuplicated(lab)) stop("Give each model a different name.", call. = FALSE)
  info <- lapply(fits, attr, "info")
  yobs <- lapply(fits, function(f) {
    m <- attr(f, "model")
    as.numeric(stats::fitted(m)) + as.numeric(stats::residuals(m))
  })
  same <- vapply(yobs[-1L], function(v) length(v) == length(yobs[[1L]]) &&
                   isTRUE(all.equal(v, yobs[[1L]])), NA)
  if (!all(same))
    stop(paste("The models must be fitted to the same response and the same rows; check that",
               "they use the same data and that no model left out other rows with missing values."),
         call. = FALSE)
  # Mixed models fitted by REML are refitted by maximum likelihood, so that
  # every criterion compares likelihoods of the same kind.
  fit <- lapply(fits, .ml_fit)
  aic <- vapply(fit, `[[`, 0, "aic")
  bic <- vapply(fit, `[[`, 0, "bic")
  d_aic <- aic - min(aic)
  w <- exp(-d_aic / 2) / sum(exp(-d_aic / 2))
  n <- length(yobs[[1L]])
  ftest <- lapply(seq_along(fits), function(i) {
    if (i == 1L) return(NULL)
    .nested_f(fits[[i - 1L]], fits[[i]]) %||% .nested_lrt(fits[[i - 1L]], fits[[i]],
                                                          fit[[i - 1L]], fit[[i]])
  })
  get <- function(k) vapply(ftest, function(t) if (is.null(t)) NA_real_ else t[[k]], 0)
  res <- data.table::data.table(
    y = info[[1L]]$response, x = lab, statistic = get("statistic"), df = get("df"),
    df.error = get("df.error"), p.value = get("p.value"),
    method = vapply(ftest, function(t) if (is.null(t)) "Information criteria" else t$method, ""),
    alternative = NA_character_, estimate = w, conf.level = NA_real_, conf.low = NA_real_,
    conf.high = NA_real_, effectsize = "Akaike weight", n_obs = n,
    model = vapply(fits, .model_label, ""), n_par = vapply(fit, `[[`, 0, "n_par"),
    r2 = vapply(fit, `[[`, 0, "r2"), adj.r2 = vapply(fit, `[[`, 0, "adj.r2"), aic = aic,
    bic = bic, delta_aic = d_aic, delta_bic = bic - min(bic), weight = w)
  data.table::setattr(res, "fits", stats::setNames(fits, lab))
  data.table::setattr(res, "info", list(
    kind = "models", response = info[[1L]]$response, auto_names = auto,
    refit = any(vapply(info, function(i) identical(i$kind, "lmm") && isTRUE(i$REML), NA)),
    mixed = vapply(info, function(i) identical(i$kind, "lmm"), NA),
    boundary = any(vapply(ftest, function(t) isTRUE(t$boundary), NA))))
  data.table::setattr(res, "class", c("writR_models", class(res)))
  res[]
}

weight <- delta_aic <- NULL

#' The model in a few words: "hp + hp^2" or "exponential curve".
#' @noRd
.model_label <- function(f) {
  info <- attr(f, "info")
  if (info$kind == "nls")
    return(if (info$model_name == "custom") info$curve
           else sub("^an? ", "", .curve_name(info)))
  # Terms as written in the model formula (time + gender, hp + hp^2), not
  # the names of the coefficients (time [mid], poly(hp, 2)1).
  fx <- if (info$kind == "lmm") .nobars(info$formula) else info$formula
  tl <- attr(stats::terms(fx), "term.labels")
  tl <- gsub(":", paste0(" ", .sym("\u00d7", "x"), " "), sub("^I\\((.*)\\)$", "\\1", tl))
  fixed <- if (length(tl)) paste(tl, collapse = " + ")
           else if (info$kind == "lmm") "1" else "intercept only"
  if (info$kind != "lmm") return(fixed)
  bars <- vapply(.findbars(info$formula), function(b) sprintf("(%s)", deparse1(b)), "")
  paste(c(if (nzchar(fixed)) fixed, bars), collapse = " + ")
}

#' Log-likelihood, AIC, BIC and number of parameters by maximum likelihood:
#' as stored for linear and nonlinear models, refitted for mixed models
#' fitted by REML.
#' @noRd
.ml_fit <- function(f) {
  info <- attr(f, "info")
  out <- info$fit
  if (identical(info$kind, "lmm") && isTRUE(info$REML)) {
    m <- .quiet(lme4::refitML(attr(f, "model")))
    ll <- stats::logLik(m)
    out$logLik <- as.numeric(ll)
    out$aic <- stats::AIC(m)
    out$bic <- stats::BIC(m)
    out$n_par <- attr(ll, "df")
  }
  out
}

#' Likelihood-ratio test of two mixed models when one contains every fixed
#' term and every random effect of the other; NULL otherwise. A test that
#' adds random effects is marked, as its p value is conservative (the
#' variance is tested at the boundary of its range).
#' @noRd
.nested_lrt <- function(a, b, fa, fb) {
  if (attr(a, "info")$kind != "lmm" || attr(b, "info")$kind != "lmm") return(NULL)
  sa <- .lmm_structure(attr(a, "model"))
  sb <- .lmm_structure(attr(b, "model"))
  within <- function(s, l) all(s$fixed %in% l$fixed) && all(s$random %in% l$random)
  if (fa$n_par < fb$n_par && within(sa, sb)) {
    small <- fa
    big <- fb
    rs <- sa$random
    rb <- sb$random
  } else if (fb$n_par < fa$n_par && within(sb, sa)) {
    small <- fb
    big <- fa
    rs <- sb$random
    rb <- sa$random
  } else return(NULL)
  df <- big$n_par - small$n_par
  stat <- max(2 * (big$logLik - small$logLik), 0)
  list(statistic = stat, df = df, df.error = NA_real_,
       p.value = stats::pchisq(stat, df, lower.tail = FALSE), method = "Likelihood-ratio test",
       boundary = !setequal(rs, rb))
}

#' Fixed terms and random effects ("group: term") of a mixed model.
#' @noRd
.lmm_structure <- function(m) {
  cn <- lme4::getME(m, "cnms")
  list(fixed = c(if (attr(stats::terms(m), "intercept") == 1L) "(Intercept)",
                 attr(stats::terms(m), "term.labels")),
       random = unlist(lapply(seq_along(cn), function(k)
         sprintf("%s: %s", sub("\\.[0-9]+$", "", names(cn)[k]), cn[[k]]))))
}

#' Extra sum-of-squares F test of two linear models when one contains every
#' term of the other; NULL otherwise.
#' @noRd
.nested_f <- function(a, b) {
  if (attr(a, "info")$kind != "lm" || attr(b, "info")$kind != "lm") return(NULL)
  ma <- attr(a, "model")
  mb <- attr(b, "model")
  ta <- attr(stats::terms(ma), "term.labels")
  tb <- attr(stats::terms(mb), "term.labels")
  ia <- attr(stats::terms(ma), "intercept")
  ib <- attr(stats::terms(mb), "intercept")
  if (all(ta %in% tb) && ia <= ib) {
    small <- ma
    big <- mb
  } else if (all(tb %in% ta) && ib <= ia) {
    small <- mb
    big <- ma
  } else return(NULL)
  df1 <- small$df.residual - big$df.residual
  if (df1 < 1L) return(NULL)
  rs <- sum(stats::residuals(small)^2)
  rb <- sum(stats::residuals(big)^2)
  stat <- ((rs - rb) / df1) / (rb / big$df.residual)
  list(statistic = stat, df = df1, df.error = big$df.residual,
       p.value = stats::pf(stat, df1, big$df.residual, lower.tail = FALSE),
       method = "Extra sum-of-squares F test")
}

#' @export
print.writR_models <- function(x, ...) {
  .check_dots(..., .fn = "print")
  cat(sprintf("<writR> Comparison of %d models of %s (n = %s)\n", nrow(x), x$y[1L], x$n_obs[1L]))
  print(.models_table(x, markdown = FALSE), row.names = FALSE, right = FALSE)
  best <- which.min(x$aic)
  cat(sprintf("  Lowest AIC: %s.\n", x$x[best]))
  invisible(x)
}

#' The comparison as a formatted table.
#' @noRd
.models_table <- function(x, markdown) {
  r2 <- if (markdown) .math("*R*^2^", "*R*\u00b2") else .sym("R\u00b2", "R2")
  delta <- .sym("\u0394", "delta ")
  lab <- lablr(x, markdown = markdown)
  out <- data.frame(Model = .model_names(x), Terms = x$model, Parameters = x$n_par,
                    R2 = .drop_zero(.fmt(x$r2, 2)), AIC = .fmt(x$aic, 1),
                    dAIC = .fmt(x$delta_aic, 2),
                    w = ifelse(x$weight < 0.005, "< .01", .drop_zero(.fmt(x$weight, 2))),
                    BIC = .fmt(x$bic, 1),
                    Test = ifelse(is.na(x$statistic), "",
                                  paste(lab$stats, lab$p, sep = ", ")),
                    check.names = FALSE, stringsAsFactors = FALSE)
  # A mixed model's R squared is the marginal one (fixed effects only).
  mixed <- attr(x, "info")$mixed
  if (any(mixed)) r2 <- if (all(mixed)) paste(.tr("Marginal", "Marginal"), r2)
                       else paste0(r2, .tr(" (marginal if mixed)", " (marginal si es mixto)"))
  names(out)[c(4L, 6L, 7L)] <- c(r2, paste0(delta, "AIC"), "Akaike weight")
  if (all(out$Test == "")) out$Test <- NULL
  else names(out)[names(out) == "Test"] <- if (all(x$method %in% c("Information criteria",
                                                                    "Extra sum-of-squares F test")))
    "F test (vs previous)" else "Test (vs previous)"
  names(out) <- .header(names(out))
  out
}

#' report_table() of a comparison.
#' @noRd
.models_report <- function(x, markdown) {
  structure(.models_table(x, markdown), class = c("writR_report", "data.frame"))
}

#' @rdname plot.writR
#' @export
plot.writR_models <- function(x, title = NULL, subtitle = NULL, ...) {
  .plot_symbols()
  .check_dots(..., .fn = "plot")
  fits <- attr(x, "fits")
  col <- writr_colors()
  curves <- lapply(fits, .reg_curve)
  ok <- all(vapply(curves, function(cv) !is.null(cv) && is.null(cv$group), NA)) &&
    length(unique(vapply(curves, function(cv) cv$xlab, ""))) == 1L
  sub <- subtitle %||% sprintf("Lowest AIC: %s (Akaike weight = %s)", x$x[which.min(x$aic)],
                               .drop_zero(.fmt(max(x$weight), 2)))
  if (ok) {
    cv1 <- curves[[1L]]
    d <- as.data.frame(cv1$data)
    if (nrow(d) > 5000L) d <- d[unique(round(seq(1, nrow(d), length.out = 5000L))), ]
    g <- data.table::rbindlist(lapply(names(curves), function(nm)
      data.frame(curves[[nm]]$grid, .model = nm)))
    g$.model <- factor(g$.model, levels = names(curves))
    k <- length(curves)
    p <- ggplot2::ggplot() +
      ggplot2::geom_point(data = d, ggplot2::aes(.data[[cv1$x]], .data[[cv1$y]]),
                          colour = col[["points"]], alpha = 0.6, size = 1.8) +
      ggplot2::geom_line(data = g, ggplot2::aes(.data$.x, .data$fit, colour = .data$.model),
                         linewidth = 1) +
      ggplot2::scale_colour_manual(values = .group_cols(k)) +
      ggplot2::labs(title = title %||% "Fitted models", subtitle = sub, x = cv1$xlab,
                    y = cv1$ylab, colour = NULL)
    return(p + .writr_theme())
  }
  d <- data.frame(model = factor(x$x, levels = rev(x$x)), delta = x$delta_aic)
  ggplot2::ggplot(d, ggplot2::aes(.data$delta, .data$model)) +
    ggplot2::geom_vline(xintercept = 2, colour = col[["neutral"]], linetype = "dashed") +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = .data$delta, yend = .data$model),
                          colour = col[["light"]], linewidth = 1) +
    ggplot2::geom_point(size = 3, colour = col[["main"]]) +
    ggplot2::labs(title = title %||% "Distance from the best model",
                  subtitle = sub, x = .sym("\u0394AIC", "delta AIC"), y = NULL) +
    .writr_theme()
}

#' The names of the models, with those writR gave ("Model 1") in the
#' language in use ("Modelo 1").
#' @noRd
.model_names <- function(x) {
  auto <- attr(x, "info")$auto_names %||% rep(FALSE, nrow(x))
  ifelse(auto & grepl("^Model [0-9]+$", x$x), sub("^Model", .tr("Model", "Modelo"), x$x), x$x)
}

#' @rdname results_text
#' @export
results_text.writR_models <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                      markdown = FALSE,
                                      lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown, lang)
  nm <- .model_names(x)
  o <- order(x$aic)
  best <- o[1L]
  delta <- if (markdown) .math("$\\Delta$AIC", "\u0394AIC") else .sym("\u0394AIC", "delta AIC")
  first <- sprintf(.tr("Of the %d models of %s, %s (%s) had the lowest AIC (Akaike weight = %s)",
                       "De los %d modelos de %s, %s (%s) tuvo el menor AIC (peso de Akaike = %s)"),
                   nrow(x), .lab_name(x$y[1L], labels), nm[best], x$model[best],
                   .drop_zero(.fmt(x$weight[best], 2)))
  first <- if (nrow(x) > 1L)
    sprintf(.tr("%s, followed by %s (%s = %s).", "%s, seguido de %s (%s = %s)."), first, nm[o[2L]],
            delta, .fmt(x$delta_aic[o[2L]], 2))
  else paste0(first, ".")
  lab <- lablr(x, markdown = markdown)
  tests <- vapply(which(!is.na(x$statistic)), function(i) {
    sprintf("%s %s %s, %s, %s.", .cap(nm[i]),
            if (x$p.value[i] < alpha) .tr("fitted significantly better than", "se ajust\u00f3 significativamente mejor que")
            else .tr("did not fit significantly better than", "no se ajust\u00f3 significativamente mejor que"),
            nm[i - 1L], lab$stats[i], lab$p[i])
  }, "")
  .as_text(c(first, tests))
}

#' @rdname methods_text
#' @export
methods_text.writR_models <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "methods_text")
  .use_lang(lang)
  .check_flag(software, "software")
  s <- .tr(paste("Models were compared with the Akaike and Bayesian information criteria (AIC and",
                 "BIC), and Akaike weights were computed as the relative support for each model."),
           paste("Los modelos se compararon con los criterios de informaci\u00f3n de Akaike y bayesiano",
                 "(AIC y BIC), y se calcularon los pesos de Akaike como el apoyo relativo a cada modelo."))
  info <- attr(x, "info")
  keys <- c("akaike1974", "schwarz1978", "burnham2002")
  if (isTRUE(info$refit))
    s <- c(s, .tr(paste("Mixed models fitted by restricted maximum likelihood were refitted by",
                        "maximum likelihood for the comparison."),
                  paste("Los modelos mixtos ajustados por m\u00e1xima verosimilitud restringida se",
                        "reajustaron por m\u00e1xima verosimilitud para la comparaci\u00f3n.")))
  if (any(x$method == "Extra sum-of-squares F test"))
    s <- c(s, .tr("Nested linear models were also compared with the extra sum-of-squares F test.",
                  "Los modelos lineales anidados tambi\u00e9n se compararon con la prueba F de suma de cuadrados extra."))
  if (any(x$method == "Likelihood-ratio test")) {
    s <- c(s, .tr("Nested mixed models were also compared with likelihood-ratio tests.",
                  "Los modelos mixtos anidados tambi\u00e9n se compararon con pruebas de raz\u00f3n de verosimilitudes."))
    keys <- c(keys, "wilks1938")
    if (isTRUE(info$boundary)) {
      s <- c(s, .tr(paste("Tests of added random effects are conservative, because the variance",
                          "under the null hypothesis lies at the boundary of its range."),
                    paste("Las pruebas de efectos aleatorios a\u00f1adidos son conservadoras, porque la",
                          "varianza bajo la hip\u00f3tesis nula est\u00e1 en el l\u00edmite de su rango.")))
      keys <- c(keys, "pinheiro2000")
    }
  }
  .finish_methods(s, keys, software)
}
