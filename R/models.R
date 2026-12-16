# Methods shared by the model results: linear_reg(), nonlinear_reg().

#' @export
print.writR_reg <- function(x, ...) {
  info <- attr(x, "info")
  if (is.null(info)) return(NextMethod())
  .check_dots(..., .fn = "print")
  f <- info$fit
  cat(sprintf("<writR> %s of %s\n", .reg_title(x), x$y[1L]))
  rm <- .removed_text(info$removed)
  grp <- if (info$kind == "lmm")
    sprintf(" in %s", .and(sprintf("%s groups of %s", format(info$groups, big.mark = ","),
                                   names(info$groups)))) else ""
  cat(sprintf("  n = %s%s%s\n", f$n, grp, if (is.null(rm)) "" else sprintf(" (%s)", rm)))
  cat("  Model:", .fit_text(x, markdown = FALSE), "\n")
  tb <- data.table::data.table(term = x$x, b = .fmt_coef(x$estimate, 2),
                               CI = sprintf("[%s, %s]", .fmt_coef(x$conf.low, 2, x$estimate),
                                            .fmt_coef(x$conf.high, 2, x$estimate)),
                               SE = .fmt_coef(x$std.error, 2),
                               t = .fmt(x$statistic, 2), p = style_p(x$p.value, relation = FALSE))
  if (info$kind == "lmm") tb[, "df" := .fmt_df(x$df)]
  if (info$kind == "lmm") data.table::setcolorder(tb, c("term", "b", "CI", "SE", "df", "t", "p"))
  if (!is.null(x$beta) && any(!is.na(x$beta)))
    tb[, beta := ifelse(is.na(x$beta), "", .fmt(x$beta, 2))]
  if (info$kind == "nls") data.table::setnames(tb, "b", "estimate")
  data.table::setnames(tb, "CI", sprintf("%s%% CI", format(100 * x$conf.level[1L])))
  if ("beta" %in% names(tb)) data.table::setnames(tb, "beta", .sym("\u03b2", "beta"))
  print(tb, row.names = FALSE)
  if (info$kind == "lmm") .print_lmm_parts(info)
  .print_check_line(attr(x, "assumptions"), info)
  invisible(x)
}

#' The random effects of a mixed model and the F tests of terms with more
#' than one coefficient.
#' @noRd
.print_lmm_parts <- function(info) {
  rd <- info$random
  cat("  Random effects (SD):",
      paste(sprintf("%s%s %s", ifelse(rd$group == "Residual", "", paste0(rd$group, ": ")),
                    .re_name(rd$term), .fmt_coef(rd$sd, 2)), collapse = "; "), "\n")
  cr <- info$correlations
  if (!is.null(cr) && nrow(cr))
    cat("  Correlation of random effects:",
        paste(sprintf("%s: %s with %s %s", cr$group, .re_name(cr$term1), .re_name(cr$term2),
                      .drop_zero(.fmt(cr$r, 2))), collapse = "; "), "\n")
  av <- info$anova
  if (!is.null(av) && any(av$df > 1))
    cat("  Terms:", paste(sprintf("%s F(%s, %s) = %s, p %s", av$term, .fmt_df(av$df),
                                  .fmt_df(av$df.error), .fmt(av$statistic, 2),
                                  style_p(av$p.value)), collapse = "; "), "\n")
  invisible()
}

#' "intercept", "slope of Days", "residual" for the terms of the random part.
#' @noRd
.re_name <- function(term) {
  if (.in_es())
    return(ifelse(term == "(Intercept)", "el intercepto",
                  ifelse(term == "Residual", "el residuo", sprintf("la pendiente de %s", term))))
  ifelse(term == "(Intercept)", "intercept",
         ifelse(term == "Residual", "residual", sprintf("slope of %s", term)))
}

#' One line on the checks, under the table.
#' @noRd
.print_check_line <- function(checks, info) {
  if (is.null(checks) || !nrow(checks)) return(invisible())
  bad <- checks$check[!checks$met %in% TRUE]
  cat(sprintf("  Checks: %s", if (length(bad)) sprintf("not met: %s.", .and(unique(bad)))
              else "all met."))
  if (identical(info$selection, "auto") && identical(info$type, "r"))
    cat(" HC3 standard errors were used.")
  cat("\n")
  invisible()
}

#' "Linear regression", "Multiple linear regression", "Polynomial regression".
#' @noRd
.reg_title <- function(x) {
  info <- attr(x, "info")
  if (.in_es()) {
    if (info$kind == "nls")
      return(sprintf("Regresi\u00f3n no lineal (%s)", sub("^(una|un) ", "", .curve_name(info))))
    if (info$kind == "lmm") return("Modelo lineal mixto")
    if (info$degree > 1L) return("Regresi\u00f3n polin\u00f3mica")
    return(if (length(info$predictors) > 1L) "Regresi\u00f3n lineal m\u00faltiple" else "Regresi\u00f3n lineal")
  }
  if (info$kind == "nls")
    return(sprintf("Nonlinear regression (%s)", sub("^an? ", "", .curve_name(info))))
  if (info$kind == "lmm") return("Linear mixed model")
  if (info$degree > 1L) return("Polynomial regression")
  if (length(info$predictors) > 1L) "Multiple linear regression" else "Linear regression"
}

#' The model test as text: "F(2, 117) = 5.31, p = .006, R2 = .08, adjusted R2 = .07".
#' @noRd
.fit_text <- function(x, markdown = FALSE) {
  f <- attr(x, "info")$fit
  r2 <- if (markdown) .math("*R*^2^", "*R*\u00b2") else .sym("R\u00b2", "R2")
  if (attr(x, "info")$kind == "nls")
    return(sprintf(.tr("pseudo-%s = %s, residual SD = %s, AIC = %s",
                       "pseudo-%s = %s, DE residual = %s, AIC = %s"), r2, .drop_zero(.fmt(f$r2, 2)),
                   .fmt(f$sigma, 2), .fmt(f$aic, 1)))
  fsym <- if (markdown) "*F*" else "F"
  test <- if (is.na(f$statistic)) "" else
    sprintf("%s(%s, %s) = %s, %s, ", fsym, .fmt_df(f$df), .fmt_df(f$df.error),
            .fmt(f$statistic, 2), .p_text(f$p.value, markdown))
  if (attr(x, "info")$kind == "lmm")
    return(sprintf(.tr("%smarginal %s = %s, conditional %s = %s, ICC = %s",
                       "%s%s marginal = %s, %s condicional = %s, CCI = %s"), test, r2,
                   .drop_zero(.fmt(f$r2, 2)), r2, .drop_zero(.fmt(f$r2c, 2)),
                   .drop_zero(.fmt(f$icc, 2))))
  sprintf(.tr("%s%s = %s, adjusted %s = %s", "%s%s = %s, %s ajustado = %s"), test, r2,
          .drop_zero(.fmt(f$r2, 2)), r2, .drop_zero(.fmt(f$adj.r2, 2)))
}

#' Coefficients and parameters: `digits` decimals, or more for values below
#' 1, so that two significant digits always show (0.064, 0.00042). `ref` sets
#' the decimals, so that an estimate and its interval share them.
#' @noRd
.fmt_coef <- function(v, digits = 2, ref = v) {
  a <- abs(ref)
  d <- ifelse(!is.na(a) & a > 0 & a < 1, pmax(digits, 1 - floor(log10(a))), digits)
  out <- vapply(seq_along(v), function(i)
    if (is.na(v[i])) NA_character_ else .fmt(v[i], d[i]), "")
  out
}

#' @rdname plot.writR
#' @export
plot.writR_reg <- function(x, title = NULL, subtitle = NULL, ...) {
  .plot_symbols()
  .check_dots(..., .fn = "plot")
  info <- attr(x, "info")
  curve <- .reg_curve(x)
  p <- if (is.null(curve)) .plot_coefs(x) else .plot_curve(x, curve)
  p + ggplot2::labs(title = title %||% p$labels$title,
                    subtitle = subtitle %||% .fit_text(x, markdown = FALSE)) +
    .writr_theme()
}

#' Points of the fitted curve with its confidence band, on a grid of the one
#' numeric predictor (and every level of at most one factor), or NULL when the
#' model has no such curve.
#' @noRd
.reg_curve <- function(x, n_grid = 200L) {
  info <- attr(x, "info")
  fit <- attr(x, "model")
  lmm <- info$kind == "lmm"
  d <- info$data %||% if (lmm) stats::model.frame(fit) else fit$model
  conf <- x$conf.level[1L]
  if (info$kind == "nls") {
    xv <- info$xvar
    if (length(info$predictors) != 1L || !is.numeric(d[[xv]])) return(NULL)
    g <- data.frame(seq(min(d[[xv]]), max(d[[xv]]), length.out = n_grid))
    names(g) <- xv
    b <- stats::coef(fit)
    f <- function(th) {
      env <- c(as.list(g), as.list(stats::setNames(th, names(b))))
      as.numeric(eval(fit$m$formula()[[3L]], env, environment(fit$m$formula())))
    }
    est <- f(b)
    # Gradient of the curve by central differences, for the delta method.
    G <- vapply(seq_along(b), function(j) {
      h <- 1e-6 * max(abs(b[j]), 1e-3)
      up <- dn <- b
      up[j] <- b[j] + h
      dn[j] <- b[j] - h
      (f(up) - f(dn)) / (2 * h)
    }, numeric(n_grid))
    se <- sqrt(rowSums((G %*% info$vcov) * G))
    q <- stats::qt(1 - (1 - conf) / 2, info$fit$df.error)
    return(list(grid = data.frame(.x = g[[xv]], .group = NA, fit = est, lo = est - q * se,
                                  hi = est + q * se),
                x = xv, y = info$yvar, group = NULL, data = d,
                xlab = .lab_name(info$predictors, NULL), ylab = .lab_name(info$response, NULL)))
  }
  vars <- info$predictors
  num <- vars[vapply(vars, function(v) is.numeric(d[[v]]), NA)]
  fac <- setdiff(vars, num)
  if (length(num) != 1L || length(fac) > 1L) return(NULL)
  rng <- seq(min(d[[num]]), max(d[[num]]), length.out = n_grid)
  lev <- if (length(fac)) {
    v <- d[[fac]]
    if (is.factor(v)) factor(levels(v), levels(v)) else sort(unique(v))
  } else NA
  g <- expand.grid(.x = rng, .group = lev, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  nd <- data.frame(g$.x)
  names(nd) <- num
  if (length(fac)) nd[[fac]] <- g$.group
  resp <- all.vars(info$formula[[2L]])
  if (length(resp) != 1L || !identical(deparse(info$formula[[2L]]), resp)) return(NULL)
  if (lmm) {
    xlev <- lapply(fac, function(v) levels(factor(d[[v]])))
    names(xlev) <- fac
    X0 <- stats::model.matrix(stats::delete.response(stats::terms(fit)), nd, xlev = xlev)
    # Each point of the line with its own degrees of freedom, as the
    # coefficients.
    ct <- .quiet(lmerTest::contest(fit, X0, joint = FALSE, ddf = info$ddf, confint = TRUE,
                                   level = conf))
    grid <- data.frame(g, fit = ct[["Estimate"]], lo = ct[["lower"]], hi = ct[["upper"]])
  } else {
    X0 <- stats::model.matrix(stats::delete.response(stats::terms(fit)), nd, xlev = fit$xlevels)
    est <- drop(X0 %*% stats::coef(fit))
    se <- sqrt(rowSums((X0 %*% info$vcov) * X0))
    q <- stats::qt(1 - (1 - conf) / 2, fit$df.residual)
    grid <- data.frame(g, fit = est, lo = est - q * se, hi = est + q * se)
  }
  list(grid = grid, x = num, y = resp, group = if (length(fac)) fac, data = d,
       lines = if (lmm && !length(fac)) .group_lines(fit, d, num, names(info$groups)[1L]),
       xlab = .lab_name(num, NULL), ylab = .lab_name(resp, NULL))
}

#' Each group's fitted line (fixed plus random effects) for the plot of a
#' mixed model, for at most 100 groups (a systematic sample above that).
#' @noRd
.group_lines <- function(fit, d, xv, g) {
  if (is.null(d[[g]]) || length(stats::fitted(fit)) != nrow(d)) return(NULL)
  out <- data.table::data.table(.x = d[[xv]], .fit = stats::fitted(fit), .g = d[[g]])
  ids <- unique(out$.g)
  if (length(ids) > 100L) ids <- ids[unique(round(seq(1, length(ids), length.out = 100L)))]
  out <- out[.g %in% ids]
  data.table::setorder(out, .g, .x)
  out[]
}

.g <- .x <- NULL

#' The data with the fitted curve and its band. With more than 5000 rows a
#' systematic sample of 5000 points is drawn, and the caption says so.
#' @noRd
.plot_curve <- function(x, cv) {
  col <- writr_colors()
  d <- as.data.frame(cv$data)
  n <- nrow(d)
  cap <- NULL
  if (n > 5000L) {
    d <- d[unique(round(seq(1, n, length.out = 5000L))), , drop = FALSE]
    cap <- sprintf("Points: a systematic sample of 5000 of the %s rows; the curve uses them all.",
                   format(n, big.mark = ","))
  }
  pct <- format(100 * x$conf.level[1L])
  if (!is.null(cv$lines))
    cap <- c("Thin lines: the fitted line of each group (fixed plus random effects).", cap)
  g <- cv$grid
  if (is.null(cv$group)) {
    p <- ggplot2::ggplot()
    if (!is.null(cv$lines))
      p <- p + ggplot2::geom_line(data = cv$lines, ggplot2::aes(.data$.x, .data$.fit,
                                                                group = .data$.g),
                                  colour = col[["neutral"]], alpha = 0.45, linewidth = 0.35)
    p <- p +
      ggplot2::geom_ribbon(data = g, ggplot2::aes(.data$.x, ymin = .data$lo, ymax = .data$hi),
                           fill = col[["light"]], alpha = 0.5) +
      ggplot2::geom_point(data = d, ggplot2::aes(.data[[cv$x]], .data[[cv$y]]),
                          colour = col[["points"]], alpha = if (n > 1000L) 0.35 else 0.8,
                          size = if (n > 1000L) 1.2 else 2) +
      ggplot2::geom_line(data = g, ggplot2::aes(.data$.x, .data$fit), colour = col[["main"]],
                         linewidth = 1)
  } else {
    d$.group <- d[[cv$group]]
    k <- length(unique(g$.group))
    p <- ggplot2::ggplot() +
      ggplot2::geom_point(data = d, ggplot2::aes(.data[[cv$x]], .data[[cv$y]],
                                                 colour = .data$.group),
                          alpha = if (n > 1000L) 0.35 else 0.8, size = if (n > 1000L) 1.2 else 2) +
      ggplot2::geom_ribbon(data = g, ggplot2::aes(.data$.x, ymin = .data$lo, ymax = .data$hi,
                                                  fill = .data$.group), alpha = 0.25) +
      ggplot2::geom_line(data = g, ggplot2::aes(.data$.x, .data$fit, colour = .data$.group),
                         linewidth = 1) +
      ggplot2::scale_colour_manual(values = .group_cols(k)) +
      ggplot2::scale_fill_manual(values = .group_cols(k), guide = "none")
  }
  p + ggplot2::labs(title = sprintf("Fitted %s%s with %s%% confidence band",
                                    if (attr(x, "info")$kind == "nls" ||
                                        attr(x, "info")$degree > 1L) "curve" else "line",
                                    if (attr(x, "info")$kind == "lmm") " of the fixed effects"
                                    else "", pct),
                    x = cv$xlab, y = cv$ylab, colour = if (!is.null(cv$group))
                      .lab_name(cv$group, NULL),
                    caption = if (length(cap)) paste(cap, collapse = "\n"))
}

#' Coefficients with their confidence intervals: standardized when every
#' term has a standardized coefficient, unstandardized otherwise.
#' @noRd
.plot_coefs <- function(x) {
  col <- writr_colors()
  d <- as.data.frame(x)
  if (!is.null(d$beta)) d <- d[d$x != "(Intercept)", , drop = FALSE]
  std <- !is.null(d$beta) && nrow(d) && !anyNA(d$beta)
  d$.est <- if (std) d$beta else d$estimate
  d$.lo <- if (std) d$beta.low else d$conf.low
  d$.hi <- if (std) d$beta.high else d$conf.high
  d$.term <- factor(d$x, levels = rev(d$x))
  pct <- format(100 * x$conf.level[1L])
  ggplot2::ggplot(d, ggplot2::aes(.data$.est, .data$.term)) +
    ggplot2::geom_vline(xintercept = 0, colour = col[["neutral"]], linetype = "dashed") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$.lo, xmax = .data$.hi), width = 0.15,
                            colour = col[["main"]]) +
    ggplot2::geom_point(size = 2.8, colour = col[["main"]]) +
    ggplot2::labs(title = sprintf("%s with %s%% confidence intervals",
                                  if (std) "Standardized coefficients"
                                  else if (attr(x, "info")$kind == "nls") "Parameters"
                                  else "Coefficients", pct),
                  x = if (std) .sym("\u03b2 (SD of the response per SD of the term)",
                                    "beta (SD of the response per SD of the term)")
                      else "Estimate", y = NULL)
}

#' @rdname results_text
#' @export
results_text.writR_reg <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                   markdown = FALSE,
                                   lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown, lang)
  info <- attr(x, "info")
  f <- info$fit
  y <- .lab_name(info$response, labels)
  ys <- .subject(info$response, labels)
  lab <- lablr(x, markdown = markdown)
  b <- vapply(seq_len(nrow(x)), function(i) .coef_label(x, i, markdown), "")
  inf <- vapply(seq_len(nrow(x)), function(i) paste(c(lab$stats[i], lab$p[i]), collapse = ", "), "")
  if (info$kind == "nls") {
    first <- sprintf(.tr("%s fitted %s on %s with a residual standard deviation of %s (pseudo-%s = %s).",
                         "%s se ajust\u00f3 a %s en funci\u00f3n de %s con una desviaci\u00f3n est\u00e1ndar residual de %s (pseudo-%s = %s)."),
                     .cap(.curve_name(info)), y, .and(.lab_name(info$predictors, labels)),
                     .fmt(f$sigma, 2), if (markdown) .math("*R*^2^", "*R*\u00b2") else .sym("R\u00b2", "R2"),
                     .drop_zero(.fmt(f$r2, 2)))
    what <- ifelse(is.na(x$description), sprintf(.tr("The parameter %s", "El par\u00e1metro %s"), x$x),
                   sprintf(.tr("%s, the %s,", "%s, %s,"), x$x, .param_desc(x$description)))
    val <- sprintf("%s, %s [%s, %s]", .fmt_coef(x$estimate), .ci_label(100 * x$conf.level),
                   .fmt_coef(x$conf.low, ref = x$estimate),
                   .fmt_coef(x$conf.high, ref = x$estimate))
    return(.as_text(c(first, sprintf(.tr("%s was %s, %s.", "%s fue %s, %s."), what, val, inf))))
  }
  if (info$kind == "lmm") {
    first <- .lmm_first(x, info, y, labels, digits, markdown)
  } else {
    first <- sprintf(.tr("The %s of %s on %s explained %s%% of its variance, %s.",
                         "La %s de %s en funci\u00f3n de %s explic\u00f3 el %s%% de su varianza, %s."),
                     .lc(.reg_title(x)), y, .and(.lab_name(info$predictors, labels)),
                     .fmt(100 * f$r2, digits), .fit_text(x, markdown))
    if (is.na(f$statistic))
      first <- sprintf(.tr("The %s of %s on %s was fitted.", "Se ajust\u00f3 la %s de %s en funci\u00f3n de %s."),
                       .lc(.reg_title(x)), y, .and(.lab_name(info$predictors, labels)))
  }
  tm <- info$terms
  multi <- length(info$predictors) > 1L
  adj <- if (multi) .tr(", holding the other predictors constant",
                        ", manteniendo constantes los dem\u00e1s predictores") else ""
  beta <- if (is.null(x$beta)) rep(NA_real_, nrow(x)) else x$beta
  bsym <- if (markdown) .math("$\\beta$", "*\u03b2*") else .sym("\u03b2", "beta")
  btxt <- ifelse(is.na(beta), "", sprintf(", %s = %s", bsym, .fmt(beta, 2)))
  sig <- x$p.value < alpha
  out <- character()
  for (i in which(!tm$intercept)) {
    simple <- .simple_term(tm, i)
    es <- .in_es()
    up <- x$estimate[i] > 0
    out <- c(out, if (simple == "numeric") {
      if (sig[i]) sprintf(.tr("%s %s by %s per unit of %s%s (%s, %s%s).",
                              "%s %s en %s por cada unidad de %s%s (%s, %s%s)."), ys,
                          if (es) { if (up) "aument\u00f3" else "disminuy\u00f3" }
                          else if (up) "increased" else "decreased",
                          .fmt_coef(abs(x$estimate[i])), .lab_name(tm$variable[i], labels), adj,
                          b[i], inf[i], btxt[i])
      else sprintf(.tr("%s was not significantly associated with %s%s (%s, %s%s).",
                       "%s no se asoci\u00f3 significativamente con %s%s (%s, %s%s)."),
                   .subject(tm$variable[i], labels), y, adj, b[i], inf[i], btxt[i])
    } else if (simple == "factor") {
      grp <- sprintf("%s %s", .lab_name(tm$variable[i], labels), tm$level[i])
      if (sig[i]) sprintf(.tr("%s was %s %s with %s than with %s%s (%s, %s%s).",
                              "%s fue %s unidades %s con %s que con %s%s (%s, %s%s)."), ys,
                          .fmt_coef(abs(x$estimate[i])),
                          if (es) { if (up) "mayor" else "menor" } else if (up) "higher" else "lower",
                          grp, tm$reference[i], adj, b[i], inf[i], btxt[i])
      else sprintf(.tr("%s did not differ significantly between %s and %s%s (%s, %s%s).",
                       "%s no difiri\u00f3 significativamente entre %s y %s%s (%s, %s%s)."), ys,
                   grp, tm$reference[i], adj, b[i], inf[i], btxt[i])
    } else sprintf(.tr("The coefficient of %s was %s, %s%s.", "El coeficiente de %s fue %s, %s%s."),
                   x$x[i], b[i], inf[i], btxt[i]))
  }
  if (info$kind == "lmm")
    out <- c(out, .lmm_term_text(info, y, labels, alpha, markdown), .lmm_random_text(info, labels))
  .as_text(c(first, out))
}

#' The opening sentences on a mixed model: what was fitted, then the variance
#' explained with the test of the fixed effects.
#' @noRd
.lmm_first <- function(x, info, y, labels, digits, markdown) {
  f <- info$fit
  r2 <- if (markdown) .math("*R*^2^", "*R*\u00b2") else .sym("R\u00b2", "R2")
  preds <- if (length(info$predictors))
    sprintf(.tr(" on %s", " en funci\u00f3n de %s"), .and(.lab_name(info$predictors, labels)))
           else ""
  s1 <- sprintf(.tr("A linear mixed model of %s%s, with %s, was fitted to %s observations in %s.",
                    "Se ajust\u00f3 un modelo lineal mixto de %s%s, con %s, a %s observaciones en %s."),
                y, preds, .random_desc(info, labels), format(f$n, big.mark = ","),
                .and(sprintf(.tr("%s groups of %s", "%s grupos de %s"), format(info$groups, big.mark = ","),
                             .lab_name(names(info$groups), labels))))
  test <- if (is.na(f$statistic)) "" else
    sprintf(", %s(%s, %s) = %s, %s", if (markdown) "*F*" else "F", .fmt_df(f$df),
            .fmt_df(f$df.error), .fmt(f$statistic, 2), .p_text(f$p.value, markdown))
  s2 <- if (.in_es())
    sprintf(paste("Los efectos fijos explicaron el %s%% de la varianza de %s (%s marginal = %s%s)",
                  "y los efectos fijos y aleatorios en conjunto el %s%% (%s condicional = %s); la",
                  "correlaci\u00f3n intraclase fue %s."),
            .fmt(100 * f$r2, digits), y, r2, .drop_zero(.fmt(f$r2, 2)), test,
            .fmt(100 * f$r2c, digits), r2, .drop_zero(.fmt(f$r2c, 2)),
            .drop_zero(.fmt(f$icc, 2)))
  else sprintf(paste("The fixed effects explained %s%% of the variance of %s (marginal %s = %s%s)",
                     "and fixed and random effects together %s%% (conditional %s = %s); the",
                     "intraclass correlation was %s."),
               .fmt(100 * f$r2, digits), y, r2, .drop_zero(.fmt(f$r2, 2)), test,
               .fmt(100 * f$r2c, digits), r2, .drop_zero(.fmt(f$r2c, 2)),
               .drop_zero(.fmt(f$icc, 2)))
  c(s1, s2)
}

#' "random intercepts for subject", "random intercepts and slopes of week for
#' subject".
#' @noRd
.random_desc <- function(info, labels) {
  rd <- info$random[info$random$group != "Residual"]
  grp <- unique(rd$group)
  parts <- vapply(grp, function(g) {
    tm <- rd$term[rd$group == g]
    if (.in_es()) {
      what <- c(if ("(Intercept)" %in% tm) "interceptos",
                if (any(tm != "(Intercept)"))
                  sprintf("pendientes de %s", .and(.lab_name(tm[tm != "(Intercept)"], labels))))
      return(sprintf("%s aleatorios para %s", .and(what),
                     .lab_name(sub("\\.[0-9]+$", "", g), labels)))
    }
    what <- c(if ("(Intercept)" %in% tm) "intercepts",
              if (any(tm != "(Intercept)"))
                sprintf("slopes of %s", .and(.lab_name(tm[tm != "(Intercept)"], labels))))
    sprintf("random %s for %s", paste(what, collapse = " and "),
            .lab_name(sub("\\.[0-9]+$", "", g), labels))
  }, "")
  .and(parts)
}

#' F tests of the terms with more than one coefficient.
#' @noRd
.lmm_term_text <- function(info, y, labels, alpha, markdown) {
  av <- info$anova
  if (is.null(av)) return(character())
  av <- av[av$df > 1]
  if (!nrow(av)) return(character())
  fsym <- if (markdown) "*F*" else "F"
  if (.in_es())
    return(sprintf("En conjunto, %s %s con %s, %s(%s, %s) = %s, %s.",
                   .lab_name(av$term, labels),
                   ifelse(av$p.value < alpha, "se asoci\u00f3 significativamente",
                          "no se asoci\u00f3 significativamente"), y, fsym,
                   .fmt_df(av$df), .fmt_df(av$df.error), .fmt(av$statistic, 2),
                   vapply(av$p.value, .p_text, "", markdown = markdown)))
  sprintf("Overall, %s %s associated with %s, %s(%s, %s) = %s, %s.",
          .lab_name(av$term, labels),
          ifelse(av$p.value < alpha, "was significantly", "was not significantly"), y, fsym,
          .fmt_df(av$df), .fmt_df(av$df.error), .fmt(av$statistic, 2),
          vapply(av$p.value, .p_text, "", markdown = markdown))
}

#' The standard deviations of the random effects, in a sentence.
#' @noRd
.lmm_random_text <- function(info, labels) {
  rd <- info$random
  cr <- info$correlations
  res <- rd$sd[rd$group == "Residual"]
  grp <- unique(rd$group[rd$group != "Residual"])
  parts <- vapply(grp, function(g) {
    r <- rd[rd$group == g]
    sds <- sprintf(.tr("%s for the %s", "%s para %s"), .fmt_coef(r$sd, 2), .re_name(r$term))
    c1 <- cr[cr$group == g]
    corr <- if (nrow(c1))
      sprintf(.tr(" (correlation %s)", " (correlaci\u00f3n %s)"), .and(.drop_zero(.fmt(c1$r, 2)))) else ""
    sprintf(.tr("%s between groups of %s%s", "%s entre grupos de %s%s"), .and(sds),
            .lab_name(sub("\\.[0-9]+$", "", g), labels), corr)
  }, "")
  sprintf(.tr("The standard deviation was %s, and that of the residuals %s.",
              "La desviaci\u00f3n est\u00e1ndar fue %s, y la de los residuos %s."), .and(parts),
          .fmt_coef(res, 2))
}

#' "numeric" for a numeric predictor in no other term, "factor" for a factor
#' in no other term, "other" for powers, interactions and transformations,
#' whose coefficients are read together with the rest.
#' @noRd
.simple_term <- function(tm, i) {
  v <- tm$variable[i]
  others <- tm$variable[!tm$intercept & tm$variable != v]
  shared <- any(vapply(others, function(o) v %in% all.vars(str2lang(o)), NA))
  plain <- tryCatch(identical(all.vars(str2lang(v)), v) && make.names(v) == v,
                    error = function(e) FALSE)
  if (shared || !plain) return("other")
  if (tm$kind[i] %in% c("numeric", "factor")) tm$kind[i] else "other"
}

#' "b = 1.09, 95% CI [0.99, 1.19]" for one row.
#' @noRd
.coef_label <- function(x, i, markdown) {
  sym <- if (attr(x, "info")$kind == "nls") {
    if (markdown) .math(sprintf("$%s$", x$x[i]), sprintf("*%s*", x$x[i])) else x$x[i]
  } else if (markdown) "*b*" else "b"
  e <- x$estimate[i]
  sprintf("%s = %s, %s [%s, %s]", sym, .fmt_coef(e), .ci_label(100 * x$conf.level[i]),
          .fmt_coef(x$conf.low[i], ref = e), .fmt_coef(x$conf.high[i], ref = e))
}

#' @rdname methods_text
#' @export
methods_text.writR_reg <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "methods_text")
  .use_lang(lang)
  .check_flag(software, "software")
  info <- attr(x, "info")
  if (info$kind == "lmm") return(.lmm_methods(x, info, software))
  pct <- format(100 * x$conf.level[1L])
  if (info$kind == "nls") {
    curve <- sprintf("%s (%s)", .curve_name(info), info$curve)
    s <- sprintf(.tr("The relation between %s and %s was modelled with %s, fitted by nonlinear least squares%s.",
                     "La relaci\u00f3n entre %s y %s se model\u00f3 con %s, ajustada por m\u00ednimos cuadrados no lineales%s."),
                 .lab_name(info$response, NULL), .and(.lab_name(info$predictors, NULL)), curve,
                 if (is.null(info$start)) .tr(" with self-starting values", " con valores iniciales autom\u00e1ticos") else "")
    s <- c(s, .tr("Normality of the residuals was checked with the Shapiro-Wilk test and constant variance with the studentized Breusch-Pagan test on the fitted values.",
                  "La normalidad de los residuos se evalu\u00f3 con la prueba de Shapiro-Wilk y la varianza constante con la prueba de Breusch-Pagan studentizada sobre los valores ajustados."))
    keys <- c("bates1988", "shapiro", "koenker1981")
  } else {
    model <- if (info$degree > 1L)
      sprintf(.tr("a polynomial of degree %d of %s", "un polinomio de grado %d de %s"), info$degree,
              .and(.lab_name(info$predictors, NULL)))
    else if (.is_plain_model(info))
      sprintf(.tr("a linear function of %s", "una funci\u00f3n lineal de %s"), .and(.lab_name(info$predictors, NULL)))
    else sprintf(.tr("the model %s", "el modelo %s"), deparse1(info$formula))
    s <- sprintf(.tr("The response %s was modelled by ordinary least squares as %s (%s).",
                     "La respuesta %s se model\u00f3 por m\u00ednimos cuadrados ordinarios como %s (%s)."),
                 .lab_name(info$response, NULL), model, .lc(.reg_title(x)))
    if (any(info$terms$kind %in% c("factor", "mixed")))
      s <- c(s, .factor_sentence())
    chk <- attr(x, "assumptions")$check
    s <- c(s, .model_checks_sentence(chk, lmm = FALSE))
    keys <- c("shapiro", if ("variance" %in% chk) c("breusch1979", "koenker1981"),
              if ("multicollinearity" %in% chk) "fox1992", "cook1977")
  }
  s <- c(s, .se_sentence(info))
  if (info$type == "r") keys <- c(keys, "long2000")
  s <- c(s, sprintf(.tr("Coefficients are reported with %s%% confidence intervals%s.",
                        "Los coeficientes se informan con intervalos de confianza del %s%%%s."), pct,
                    if (info$kind == "nls") .tr(" from the t distribution (Wald intervals)",
                                                " basados en la distribuci\u00f3n t (intervalos de Wald)") else ""))
  if (info$kind == "lm" && !is.null(x$beta) && any(!is.na(x$beta))) {
    s <- c(s, .beta_sentence())
    if (anyNA(x$beta[x$x != "(Intercept)"]))
      s <- c(s, .tr(paste("Terms read together with others (powers, interactions or",
                          "transformations) have no standardized coefficient."),
                    paste("Los t\u00e9rminos que se interpretan junto con otros (potencias, interacciones",
                          "o transformaciones) no tienen coeficiente estandarizado.")))
  }
  s <- c(s, .missing_sentence(info$removed))
  .finish_methods(s, keys, software)
}

#' What a parameter of a nonlinear curve means, in the language in use.
#' @noRd
.param_desc <- function(d) {
  if (!.in_es()) return(d)
  es <- c("upper asymptote" = "as\u00edntota superior",
          "x at half the asymptote" = "x en la mitad de la as\u00edntota",
          "x units to rise from half to 73% of the asymptote" =
            "unidades de x para subir de la mitad al 73% de la as\u00edntota",
          "displacement along x" = "desplazamiento a lo largo de x",
          "rate (between 0 and 1; smaller is faster)" = "tasa (entre 0 y 1; menor es m\u00e1s r\u00e1pida)",
          "asymptote" = "as\u00edntota", "value at x = 0" = "valor en x = 0",
          "natural logarithm of the rate constant" = "logaritmo natural de la constante de tasa",
          "rate (growth if positive, decay if negative)" =
            "tasa (crecimiento si es positiva, decaimiento si es negativa)",
          "value at x = 1" = "valor en x = 1", "exponent" = "exponente")
  hit <- !is.na(d) & d %in% names(es)
  d[hit] <- unname(es[d[hit]])
  d
}

#' "a Michaelis-Menten curve", "an exponential curve", "a nonlinear curve".
#' @noRd
.curve_name <- function(info) {
  if (.in_es()) {
    nm <- switch(info$model_name, custom = "no lineal", gompertz = "de Gompertz",
                 "michaelis-menten" = "de Michaelis-Menten", logistic = "log\u00edstica",
                 asymptotic = "asint\u00f3tica", exponential = "exponencial", power = "potencial",
                 info$model_name)
    return(sprintf("una curva %s", nm))
  }
  nm <- switch(info$model_name, custom = "nonlinear", gompertz = "Gompertz",
               "michaelis-menten" = "Michaelis-Menten", info$model_name)
  sprintf("%s %s curve", if (grepl("^[aeiou]", nm)) "an" else "a", nm)
}

#' The sentence on factors as indicator variables.
#' @noRd
.factor_sentence <- function() {
  .tr("Factors entered the model as indicator variables contrasting each level with the first.",
      "Los factores entraron al modelo como variables indicadoras que contrastan cada nivel con el primero.")
}

#' The sentence on standardized coefficients.
#' @noRd
.beta_sentence <- function() {
  .tr(paste("Standardized coefficients were obtained by multiplying each coefficient by",
            "the standard deviation of its term and dividing by that of the response;",
            "for factors only the response was standardized."),
      paste("Los coeficientes estandarizados se obtuvieron multiplicando cada coeficiente por",
            "la desviaci\u00f3n est\u00e1ndar de su t\u00e9rmino y dividiendo por la de la respuesta;",
            "en los factores solo se estandariz\u00f3 la respuesta."))
}

#' The sentence on the checks of a model.
#' @noRd
.model_checks_sentence <- function(chk, lmm) {
  if (.in_es()) {
    parts <- c(if (lmm) "la normalidad de los residuos y de los efectos aleatorios con la prueba de Shapiro-Wilk"
               else "la normalidad de los residuos con la prueba de Shapiro-Wilk",
               if ("variance" %in% chk)
                 paste("la varianza constante con la prueba de Breusch-Pagan studentizada",
                       if (lmm) "sobre los valores ajustados" else ""),
               if ("multicollinearity" %in% chk)
                 "la multicolinealidad con factores de inflaci\u00f3n de la varianza generalizados",
               if (lmm) "los ajustes en el l\u00edmite (singulares) y la convergencia"
               else "las observaciones influyentes con la distancia de Cook (valores mayores que 1)")
    return(sprintf("En el modelo se evaluaron %s.", .and(trimws(parts))))
  }
  parts <- c(if (lmm) "normality of the residuals and of the random effects with the Shapiro-Wilk test"
             else "normality of the residuals with the Shapiro-Wilk test",
             if ("variance" %in% chk)
               paste0("constant variance with the studentized Breusch-Pagan test",
                      if (lmm) " on the fitted values" else ""),
             if ("multicollinearity" %in% chk)
               "multicollinearity with generalized variance inflation factors",
             if (lmm) "boundary (singular) fits and convergence"
             else "influential observations with Cook's distance (values above 1)")
  sprintf("The model was checked for %s.", .and(parts))
}

#' Whether a linear model is a plain sum of its predictors.
#' @noRd
.is_plain_model <- function(info) {
  all(info$terms$kind %in% c("intercept", "numeric", "factor")) &&
    all(info$terms$variable[!info$terms$intercept] %in% info$predictors)
}

#' The sentence on the standard errors.
#' @noRd
.se_sentence <- function(info) {
  if (info$selection == "auto" && info$type == "r")
    return(.tr(paste("Because the variance of the residuals was not constant, standard errors,",
                     "confidence intervals and tests used the HC3 heteroscedasticity-consistent",
                     "estimator."),
               paste("Como la varianza de los residuos no fue constante, los errores est\u00e1ndar,",
                     "los intervalos de confianza y las pruebas usaron el estimador HC3 consistente",
                     "con heterocedasticidad.")))
  if (info$selection == "auto")
    return(.tr("The variance of the residuals was constant, so the usual standard errors were used.",
               "La varianza de los residuos fue constante, por lo que se usaron los errores est\u00e1ndar habituales."))
  if (info$type == "r")
    return(.tr("Standard errors, confidence intervals and tests used the HC3 heteroscedasticity-consistent estimator.",
               "Los errores est\u00e1ndar, los intervalos de confianza y las pruebas usaron el estimador HC3 consistente con heterocedasticidad."))
  character()
}

#' lablr() for a model: one row per coefficient, with b (or the parameter's
#' name) formatted so that small coefficients keep their digits.
#' @noRd
.reg_labels <- function(t, markdown) {
  lab <- .labels(as.list(t), markdown)
  es <- vapply(seq_len(nrow(t)), function(i) {
    sym <- if (attr(t, "info")$kind == "nls") {
      if (markdown) .math(sprintf("$%s$", t$x[i]), sprintf("*%s*", t$x[i])) else t$x[i]
    } else if (markdown) "*b*" else "b"
    sprintf("%s = %s", sym, .fmt_coef(t$estimate[i]))
  }, "")
  ci <- sprintf("%s [%s, %s]", .ci_label(100 * t$conf.level),
                .fmt_coef(t$conf.low, ref = t$estimate), .fmt_coef(t$conf.high, ref = t$estimate))
  out <- data.table::data.table(x = t$x, stats = lab$stats, p = lab$p, es = es, ci = ci)
  out[, full := paste(stats, p, es, ci, sep = ", ")]
  out[]
}

full <- es <- ci <- stats <- p <- NULL

#' methods_text() of a linear mixed model.
#' @noRd
.lmm_methods <- function(x, info, software) {
  pct <- format(100 * x$conf.level[1L])
  es <- .in_es()
  fixed <- if (!length(info$predictors)) .tr("an intercept only", "solo un intercepto")
           else if (info$degree > 1L)
             sprintf(.tr("a polynomial of degree %d of %s", "un polinomio de grado %d de %s"),
                     info$degree, .and(.lab_name(info$predictors, NULL)))
           else if (.is_plain_model(info)) .and(.lab_name(info$predictors, NULL))
           else sprintf(.tr("the terms of %s", "los t\u00e9rminos de %s"), deparse1(.nobars(info$formula)))
  est <- if (info$REML) .tr("restricted maximum likelihood (REML)", "m\u00e1xima verosimilitud restringida (REML)")
         else .tr("maximum likelihood", "m\u00e1xima verosimilitud")
  s <- sprintf(.tr(paste("The response %s was modelled with a linear mixed model with %s as fixed",
                         "effects and %s, fitted by %s with the lme4 package."),
                   paste("La respuesta %s se model\u00f3 con un modelo lineal mixto con %s como efectos",
                         "fijos y %s, ajustado por %s con el paquete lme4.")),
               .lab_name(info$response, NULL), fixed, .random_desc(info, NULL), est)
  if (any(info$terms$kind %in% c("factor", "mixed")))
    s <- c(s, .factor_sentence())
  kr <- info$df.method == "kenward-roger"
  s <- c(s, if (es)
    sprintf(paste("Los coeficientes se evaluaron con pruebas t, y los t\u00e9rminos y el conjunto de",
                  "efectos fijos con pruebas F (tipo III), con la aproximaci\u00f3n de %s a los grados",
                  "de libertad%s, implementada en lmerTest; los coeficientes se informan con",
                  "intervalos de confianza del %s%%."),
            if (kr) "Kenward-Roger" else "Satterthwaite",
            if (kr) " y su correcci\u00f3n de los errores est\u00e1ndar para muestras peque\u00f1as" else "",
            pct)
    else sprintf(paste("Coefficients were tested with t tests, and terms and the whole set of",
                       "fixed effects with F tests (type III), with the %s approximation to the",
                       "degrees of freedom%s, as implemented in lmerTest;",
                       "coefficients are reported with %s%% confidence intervals."),
                 if (kr) "Kenward-Roger" else "Satterthwaite",
                 if (kr) " and its small-sample correction of the standard errors" else "",
                 pct))
  s <- c(s, .tr(paste("The variance explained was summarized by the marginal (fixed effects) and",
                      "conditional (fixed and random effects) R-squared, and the clustering by the",
                      "adjusted intraclass correlation."),
                paste("La varianza explicada se resumi\u00f3 con el R cuadrado marginal (efectos fijos)",
                      "y condicional (efectos fijos y aleatorios), y el agrupamiento con la",
                      "correlaci\u00f3n intraclase ajustada.")))
  chk <- attr(x, "assumptions")$check
  s <- c(s, .model_checks_sentence(chk, lmm = TRUE))
  if (!is.null(x$beta) && any(!is.na(x$beta)))
    s <- c(s, .beta_sentence())
  s <- c(s, .missing_sentence(info$removed))
  keys <- c("bates2015", "kuznetsova2017",
            if (kr) c("kenward1997", "halekoh2014") else "satterthwaite1946",
            "nakagawa2013", if (any(info$random$term[info$random$group != "Residual"] !=
                                      "(Intercept)")) "johnson2014", "nakagawa2017", "shapiro",
            if ("variance" %in% chk) c("breusch1979", "koenker1981"),
            if ("multicollinearity" %in% chk) "fox1992")
  .finish_methods(s, keys, software)
}
