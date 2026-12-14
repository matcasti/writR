#' Compare regression models
#'
#' Compares two or more models of the same response, fitted to the same rows
#' with [linear_reg()] or [nonlinear_reg()], by their information criteria
#' and, for nested linear models, by an F test of the terms that the larger
#' model adds.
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
#' @param ... Two or more results of [linear_reg()] or [nonlinear_reg()],
#'   named to label them (`line = fit1, curve = fit2`).
#'
#' @returns A `writR_models` table (a `data.table`) with one row per model
#'   and the columns of a [writR result][writR-result]: `x` names the model,
#'   `estimate` is its Akaike weight, and `statistic`, `df`, `df.error` and
#'   `p.value` hold the F test against the model before it, when the two are
#'   nested linear models. `model` describes the model, and `n_par`, `r2`,
#'   `adj.r2`, `aic`, `bic`, `delta_aic`, `delta_bic` and `weight` are added.
#'
#' @references
#' Akaike, H. (1974). A new look at the statistical model identification.
#' *IEEE Transactions on Automatic Control*, 19(6), 716-723.
#' \doi{10.1109/TAC.1974.1100705}
#'
#' Burnham, K. P., & Anderson, D. R. (2002). *Model selection and multimodel
#' inference* (2nd ed.). Springer. \doi{10.1007/b97636}
#'
#' Schwarz, G. (1978). Estimating the dimension of a model. *The Annals of
#' Statistics*, 6(2), 461-464. \doi{10.1214/aos/1176344136}
#'
#' @seealso [linear_reg()], [nonlinear_reg()].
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
    stop("Every model must be a result of linear_reg() or nonlinear_reg().", call. = FALSE)
  lab <- names(fits) %||% character(length(fits))
  lab[!nzchar(lab)] <- sprintf("Model %d", which(!nzchar(lab)))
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
  fit <- lapply(info, `[[`, "fit")
  aic <- vapply(fit, `[[`, 0, "aic")
  bic <- vapply(fit, `[[`, 0, "bic")
  d_aic <- aic - min(aic)
  w <- exp(-d_aic / 2) / sum(exp(-d_aic / 2))
  n <- length(yobs[[1L]])
  ftest <- lapply(seq_along(fits), function(i) {
    if (i == 1L) return(NULL)
    .nested_f(fits[[i - 1L]], fits[[i]])
  })
  get <- function(k) vapply(ftest, function(t) if (is.null(t)) NA_real_ else t[[k]], 0)
  res <- data.table::data.table(
    y = info[[1L]]$response, x = lab, statistic = get("statistic"), df = get("df"),
    df.error = get("df.error"), p.value = get("p.value"),
    method = ifelse(is.na(get("statistic")), "Information criteria",
                    "Extra sum-of-squares F test"),
    alternative = NA_character_, estimate = w, conf.level = NA_real_, conf.low = NA_real_,
    conf.high = NA_real_, effectsize = "Akaike weight", n_obs = n,
    model = vapply(fits, .model_label, ""), n_par = vapply(fit, `[[`, 0, "n_par"),
    r2 = vapply(fit, `[[`, 0, "r2"), adj.r2 = vapply(fit, `[[`, 0, "adj.r2"), aic = aic,
    bic = bic, delta_aic = d_aic, delta_bic = bic - min(bic), weight = w)
  data.table::setattr(res, "fits", stats::setNames(fits, lab))
  data.table::setattr(res, "info", list(kind = "models", response = info[[1L]]$response))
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
  paste(f$x[f$x != "(Intercept)"], collapse = " + ")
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
       p.value = stats::pf(stat, df1, big$df.residual, lower.tail = FALSE))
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
  r2 <- if (markdown) "*R*^2^" else .sym("R\u00b2", "R2")
  delta <- .sym("\u0394", "delta ")
  lab <- lablr(x, markdown = markdown)
  out <- data.frame(Model = x$x, Terms = x$model, Parameters = x$n_par,
                    R2 = .drop_zero(.fmt(x$r2, 2)), AIC = .fmt(x$aic, 1),
                    dAIC = .fmt(x$delta_aic, 2),
                    w = ifelse(x$weight < 0.005, "< .01", .drop_zero(.fmt(x$weight, 2))),
                    BIC = .fmt(x$bic, 1),
                    Test = ifelse(is.na(x$statistic), "",
                                  paste(lab$stats, lab$p, sep = ", ")),
                    check.names = FALSE, stringsAsFactors = FALSE)
  names(out)[c(4L, 6L, 7L)] <- c(r2, paste0(delta, "AIC"), "Akaike weight")
  if (all(out$Test == "")) out$Test <- NULL
  else names(out)[names(out) == "Test"] <- "F test (vs previous)"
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

#' @rdname results_text
#' @export
results_text.writR_models <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                      markdown = FALSE, ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown)
  o <- order(x$aic)
  best <- o[1L]
  delta <- if (markdown) "$\\Delta$AIC" else .sym("\u0394AIC", "delta AIC")
  first <- sprintf("Of the %d models of %s, %s (%s) had the lowest AIC (Akaike weight = %s)",
                   nrow(x), .lab_name(x$y[1L], labels), x$x[best], x$model[best],
                   .drop_zero(.fmt(x$weight[best], 2)))
  first <- if (nrow(x) > 1L)
    sprintf("%s, followed by %s (%s = %s).", first, x$x[o[2L]], delta, .fmt(x$delta_aic[o[2L]], 2))
  else paste0(first, ".")
  lab <- lablr(x, markdown = markdown)
  tests <- vapply(which(!is.na(x$statistic)), function(i) {
    sprintf("%s %s %s, %s, %s.", .cap(x$x[i]),
            if (x$p.value[i] < alpha) "fitted significantly better than"
            else "did not fit significantly better than", x$x[i - 1L], lab$stats[i], lab$p[i])
  }, "")
  .as_text(c(first, tests))
}

#' @rdname methods_text
#' @export
methods_text.writR_models <- function(x, software = TRUE, ...) {
  .check_dots(..., .fn = "methods_text")
  .check_flag(software, "software")
  s <- paste("Models were compared with the Akaike and Bayesian information criteria (AIC and",
             "BIC), and Akaike weights were computed as the relative support for each model.")
  if (any(!is.na(x$statistic)))
    s <- c(s, "Nested linear models were also compared with the extra sum-of-squares F test.")
  .finish_methods(s, c("akaike1974", "schwarz1978", "burnham2002"), software)
}
