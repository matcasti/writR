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
  r2 <- if (markdown) "*R*^2^" else .sym("R\u00b2", "R2")
  if (attr(x, "info")$kind == "nls")
    return(sprintf("pseudo-%s = %s, residual SD = %s, AIC = %s", r2, .drop_zero(.fmt(f$r2, 2)),
                   .fmt(f$sigma, 2), .fmt(f$aic, 1)))
  fsym <- if (markdown) "*F*" else "F"
  test <- if (is.na(f$statistic)) "" else
    sprintf("%s(%s, %s) = %s, %s, ", fsym, .fmt_df(f$df), .fmt_df(f$df.error),
            .fmt(f$statistic, 2), .p_text(f$p.value, markdown))
  if (attr(x, "info")$kind == "lmm")
    return(sprintf("%smarginal %s = %s, conditional %s = %s, ICC = %s", test, r2,
                   .drop_zero(.fmt(f$r2, 2)), r2, .drop_zero(.fmt(f$r2c, 2)),
                   .drop_zero(.fmt(f$icc, 2))))
  sprintf("%s%s = %s, adjusted %s = %s", test, r2, .drop_zero(.fmt(f$r2, 2)), r2,
          .drop_zero(.fmt(f$adj.r2, 2)))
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
                                   markdown = FALSE, ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown)
  info <- attr(x, "info")
  f <- info$fit
  y <- .lab_name(info$response, labels)
  ys <- .subject(info$response, labels)
  lab <- lablr(x, markdown = markdown)
  b <- vapply(seq_len(nrow(x)), function(i) .coef_label(x, i, markdown), "")
  inf <- vapply(seq_len(nrow(x)), function(i) paste(c(lab$stats[i], lab$p[i]), collapse = ", "), "")
  if (info$kind == "nls") {
    first <- sprintf("%s fitted %s on %s with a residual standard deviation of %s (pseudo-%s = %s).",
                     .cap(.curve_name(info)), y, .and(.lab_name(info$predictors, labels)),
                     .fmt(f$sigma, 2), if (markdown) "*R*^2^" else .sym("R\u00b2", "R2"),
                     .drop_zero(.fmt(f$r2, 2)))
    what <- ifelse(is.na(x$description), sprintf("The parameter %s", x$x),
                   sprintf("%s, the %s,", x$x, x$description))
    val <- sprintf("%s, %s%% CI [%s, %s]", .fmt_coef(x$estimate), format(100 * x$conf.level),
                   .fmt_coef(x$conf.low, ref = x$estimate),
                   .fmt_coef(x$conf.high, ref = x$estimate))
    return(.as_text(c(first, sprintf("%s was %s, %s.", what, val, inf))))
  }
  if (info$kind == "lmm") {
    first <- .lmm_first(x, info, y, labels, digits, markdown)
  } else {
    first <- sprintf("The %s of %s on %s explained %s%% of its variance, %s.",
                     tolower(.reg_title(x)), y, .and(.lab_name(info$predictors, labels)),
                     .fmt(100 * f$r2, digits), .fit_text(x, markdown))
    if (is.na(f$statistic))
      first <- sprintf("The %s of %s on %s was fitted.", tolower(.reg_title(x)), y,
                       .and(.lab_name(info$predictors, labels)))
  }
  tm <- info$terms
  multi <- length(info$predictors) > 1L
  adj <- if (multi) ", holding the other predictors constant" else ""
  beta <- if (is.null(x$beta)) rep(NA_real_, nrow(x)) else x$beta
  bsym <- if (markdown) "$\\beta$" else .sym("\u03b2", "beta")
  btxt <- ifelse(is.na(beta), "", sprintf(", %s = %s", bsym, .fmt(beta, 2)))
  sig <- x$p.value < alpha
  out <- character()
  for (i in which(!tm$intercept)) {
    simple <- .simple_term(tm, i)
    out <- c(out, if (simple == "numeric") {
      if (sig[i]) sprintf("%s %s by %s per unit of %s%s (%s, %s%s).", ys,
                          if (x$estimate[i] > 0) "increased" else "decreased",
                          .fmt_coef(abs(x$estimate[i])), .lab_name(tm$variable[i], labels), adj,
                          b[i], inf[i], btxt[i])
      else sprintf("%s was not significantly associated with %s%s (%s, %s%s).",
                   .subject(tm$variable[i], labels), y, adj, b[i], inf[i], btxt[i])
    } else if (simple == "factor") {
      grp <- sprintf("%s %s", .lab_name(tm$variable[i], labels), tm$level[i])
      if (sig[i]) sprintf("%s was %s %s with %s than with %s%s (%s, %s%s).", ys,
                          .fmt_coef(abs(x$estimate[i])),
                          if (x$estimate[i] > 0) "higher" else "lower", grp, tm$reference[i],
                          adj, b[i], inf[i], btxt[i])
      else sprintf("%s did not differ significantly between %s and %s%s (%s, %s%s).", ys,
                   grp, tm$reference[i], adj, b[i], inf[i], btxt[i])
    } else sprintf("The coefficient of %s was %s, %s%s.", x$x[i], b[i], inf[i], btxt[i]))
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
  r2 <- if (markdown) "*R*^2^" else .sym("R\u00b2", "R2")
  preds <- if (length(info$predictors)) sprintf(" on %s", .and(.lab_name(info$predictors, labels)))
           else ""
  s1 <- sprintf("A linear mixed model of %s%s, with %s, was fitted to %s observations in %s.",
                y, preds, .random_desc(info, labels), format(f$n, big.mark = ","),
                .and(sprintf("%s groups of %s", format(info$groups, big.mark = ","),
                             .lab_name(names(info$groups), labels))))
  test <- if (is.na(f$statistic)) "" else
    sprintf(", %s(%s, %s) = %s, %s", if (markdown) "*F*" else "F", .fmt_df(f$df),
            .fmt_df(f$df.error), .fmt(f$statistic, 2), .p_text(f$p.value, markdown))
  s2 <- sprintf(paste("The fixed effects explained %s%% of the variance of %s (marginal %s = %s%s)",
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
    sds <- sprintf("%s for the %s", .fmt_coef(r$sd, 2), .re_name(r$term))
    c1 <- cr[cr$group == g]
    corr <- if (nrow(c1))
      sprintf(" (correlation %s)", .and(.drop_zero(.fmt(c1$r, 2)))) else ""
    sprintf("%s between groups of %s%s", .and(sds), .lab_name(sub("\\.[0-9]+$", "", g), labels),
            corr)
  }, "")
  sprintf("The standard deviation was %s, and that of the residuals %s.", .and(parts),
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
    if (markdown) sprintf("$%s$", x$x[i]) else x$x[i]
  } else if (markdown) "*b*" else "b"
  e <- x$estimate[i]
  sprintf("%s = %s, %s%% CI [%s, %s]", sym, .fmt_coef(e), format(100 * x$conf.level[i]),
          .fmt_coef(x$conf.low[i], ref = e), .fmt_coef(x$conf.high[i], ref = e))
}

#' @rdname methods_text
#' @export
methods_text.writR_reg <- function(x, software = TRUE, ...) {
  .check_dots(..., .fn = "methods_text")
  .check_flag(software, "software")
  info <- attr(x, "info")
  if (info$kind == "lmm") return(.lmm_methods(x, info, software))
  pct <- format(100 * x$conf.level[1L])
  if (info$kind == "nls") {
    curve <- sprintf("%s (%s)", .curve_name(info), info$curve)
    s <- sprintf("The relation between %s and %s was modelled with %s, fitted by nonlinear least squares%s.",
                 .lab_name(info$response, NULL), .and(.lab_name(info$predictors, NULL)), curve,
                 if (is.null(info$start)) " with self-starting values" else "")
    s <- c(s, "Normality of the residuals was checked with the Shapiro-Wilk test and constant variance with the studentized Breusch-Pagan test on the fitted values.")
    keys <- c("bates1988", "shapiro", "koenker1981")
  } else {
    model <- if (info$degree > 1L)
      sprintf("a polynomial of degree %d of %s", info$degree, .and(.lab_name(info$predictors, NULL)))
    else if (.is_plain_model(info))
      sprintf("a linear function of %s", .and(.lab_name(info$predictors, NULL)))
    else sprintf("the model %s", deparse1(info$formula))
    s <- sprintf("The response %s was modelled by ordinary least squares as %s (%s).",
                 .lab_name(info$response, NULL), model, tolower(.reg_title(x)))
    if (any(info$terms$kind %in% c("factor", "mixed")))
      s <- c(s, "Factors entered the model as indicator variables contrasting each level with the first.")
    chk <- attr(x, "assumptions")$check
    parts <- c("normality of the residuals with the Shapiro-Wilk test",
               if ("variance" %in% chk) "constant variance with the studentized Breusch-Pagan test",
               if ("multicollinearity" %in% chk)
                 "multicollinearity with generalized variance inflation factors",
               "influential observations with Cook's distance (values above 1)")
    s <- c(s, sprintf("The model was checked for %s.", .and(parts)))
    keys <- c("shapiro", if ("variance" %in% chk) c("breusch1979", "koenker1981"),
              if ("multicollinearity" %in% chk) "fox1992", "cook1977")
  }
  s <- c(s, .se_sentence(info))
  if (info$type == "r") keys <- c(keys, "long2000")
  s <- c(s, sprintf("Coefficients are reported with %s%% confidence intervals%s.", pct,
                    if (info$kind == "nls") " from the t distribution (Wald intervals)" else ""))
  if (info$kind == "lm" && !is.null(x$beta) && any(!is.na(x$beta))) {
    s <- c(s, paste("Standardized coefficients were obtained by multiplying each coefficient by",
                    "the standard deviation of its term and dividing by that of the response;",
                    "for factors only the response was standardized."))
    if (anyNA(x$beta[x$x != "(Intercept)"]))
      s <- c(s, paste("Terms read together with others (powers, interactions or",
                      "transformations) have no standardized coefficient."))
  }
  s <- c(s, .missing_sentence(info$removed))
  .finish_methods(s, keys, software)
}

#' "a Michaelis-Menten curve", "an exponential curve", "a nonlinear curve".
#' @noRd
.curve_name <- function(info) {
  nm <- switch(info$model_name, custom = "nonlinear", gompertz = "Gompertz",
               "michaelis-menten" = "Michaelis-Menten", info$model_name)
  sprintf("%s %s curve", if (grepl("^[aeiou]", nm)) "an" else "a", nm)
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
    return(paste("Because the variance of the residuals was not constant, standard errors,",
                 "confidence intervals and tests used the HC3 heteroscedasticity-consistent",
                 "estimator."))
  if (info$selection == "auto")
    return("The variance of the residuals was constant, so the usual standard errors were used.")
  if (info$type == "r")
    return("Standard errors, confidence intervals and tests used the HC3 heteroscedasticity-consistent estimator.")
  character()
}

#' lablr() for a model: one row per coefficient, with b (or the parameter's
#' name) formatted so that small coefficients keep their digits.
#' @noRd
.reg_labels <- function(t, markdown) {
  lab <- .labels(as.list(t), markdown)
  es <- vapply(seq_len(nrow(t)), function(i) {
    sym <- if (attr(t, "info")$kind == "nls") {
      if (markdown) sprintf("$%s$", t$x[i]) else t$x[i]
    } else if (markdown) "*b*" else "b"
    sprintf("%s = %s", sym, .fmt_coef(t$estimate[i]))
  }, "")
  ci <- sprintf("%s%% CI [%s, %s]", format(100 * t$conf.level),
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
  fixed <- if (!length(info$predictors)) "an intercept only"
           else if (info$degree > 1L)
             sprintf("a polynomial of degree %d of %s", info$degree, .and(.lab_name(info$predictors, NULL)))
           else if (.is_plain_model(info)) .and(.lab_name(info$predictors, NULL))
           else sprintf("the terms of %s", deparse1(.nobars(info$formula)))
  est <- if (info$REML) "restricted maximum likelihood (REML)" else "maximum likelihood"
  s <- sprintf(paste("The response %s was modelled with a linear mixed model with %s as fixed",
                     "effects and %s, fitted by %s with the lme4 package."),
               .lab_name(info$response, NULL), fixed, .random_desc(info, NULL), est)
  if (any(info$terms$kind %in% c("factor", "mixed")))
    s <- c(s, "Factors entered the model as indicator variables contrasting each level with the first.")
  kr <- info$df.method == "kenward-roger"
  s <- c(s, sprintf(paste("Coefficients were tested with t tests, and terms and the whole set of",
                          "fixed effects with F tests (type III), with the %s approximation to the",
                          "degrees of freedom%s, as implemented in lmerTest;",
                          "coefficients are reported with %s%% confidence intervals."),
                    if (kr) "Kenward-Roger" else "Satterthwaite",
                    if (kr) " and its small-sample correction of the standard errors" else "",
                    pct))
  s <- c(s, paste("The variance explained was summarized by the marginal (fixed effects) and",
                  "conditional (fixed and random effects) R-squared, and the clustering by the",
                  "adjusted intraclass correlation."))
  chk <- attr(x, "assumptions")$check
  parts <- c("normality of the residuals and of the random effects with the Shapiro-Wilk test",
             if ("variance" %in% chk)
               "constant variance with the studentized Breusch-Pagan test on the fitted values",
             if ("multicollinearity" %in% chk)
               "multicollinearity with generalized variance inflation factors",
             "boundary (singular) fits and convergence")
  s <- c(s, sprintf("The model was checked for %s.", .and(parts)))
  if (!is.null(x$beta) && any(!is.na(x$beta)))
    s <- c(s, paste("Standardized coefficients were obtained by multiplying each coefficient by",
                    "the standard deviation of its term and dividing by that of the response;",
                    "for factors only the response was standardized."))
  s <- c(s, .missing_sentence(info$removed))
  keys <- c("bates2015", "kuznetsova2017",
            if (kr) c("kenward1997", "halekoh2014") else "satterthwaite1946",
            "nakagawa2013", if (any(info$random$term[info$random$group != "Residual"] !=
                                      "(Intercept)")) "johnson2014", "nakagawa2017", "shapiro",
            if ("variance" %in% chk) c("breusch1979", "koenker1981"),
            if ("multicollinearity" %in% chk) "fox1992")
  .finish_methods(s, keys, software)
}
