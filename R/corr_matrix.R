#' Correlations between every pair of several variables
#'
#' Runs [corr_test()] on every pair of the variables in `vars`, with the same
#' type of correlation for all pairs, and returns one row per pair with the
#' coefficient, its confidence interval and the adjusted p value. Pairs use
#' all the rows complete for that pair (pairwise deletion), so missing values
#' (`NA`) in some rows only shorten the pairs they touch. A pair with fewer
#' than four complete rows, or with a variable that takes a single value in
#' them, has no correlation: it is left out of the table with a warning.
#'
#' With `type = "auto"` every variable is checked with the Shapiro-Wilk test
#' and Pearson's correlation is used only when none departs from normality, so
#' that all coefficients in the table are of the same kind.
#'
#' @inheritParams corr_test
#' @param vars Two or more numeric columns of `data`, with or without
#'   quotes: `c(mpg, wt)`, `c("mpg", "wt")` or a range such as `mpg:wt`.
#'   Defaults to all the numeric columns.
#' @param character.only `TRUE` to give `vars` as strings held in a variable;
#'   names with or without quotes are read either way.
#' @param p.adjust.method Method of [stats::p.adjust()] for the p values of all
#'   pairs. Default `"holm"`.
#'
#' @returns A `writR_corr` table (a `data.table`) with one row per pair:
#'   `x`, `y`, the fields of a [writR result][writR-result], `p.adjusted` and
#'   `p.adjust.method`. [lablr()] writes each row, [plot()] draws the matrix
#'   and [methods_text()] describes it.
#'
#' @seealso [corr_test()] for one pair.
#'
#' @examples
#' cm <- corr_matrix(mtcars, c("mpg", "wt", "hp", "qsec"))
#' cm
#' plot(cm)
#' @export
corr_matrix <- function(data, vars = NULL,
                        type = "auto",
                        rank.method = "spearman",
                        beta = 0.2,
                        nboot = 1000L,
                        conf.level = 0.95,
                        p.adjust.method = "holm",
                        character.only = FALSE, ...) {
  .check_dots(..., .fn = "corr_matrix")
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  .check_flag(character.only, "character.only")
  if (!character.only) vars <- .select_cols(substitute(vars), data, parent.frame(), "vars")
  vars <- vars %||% names(data)[vapply(data, is.numeric, NA)]
  if (!is.character(vars) || length(vars) < 2L)
    stop("`vars` must name two or more numeric columns.", call. = FALSE)
  .check_columns(data, vars, "vars")
  for (v in vars) .check_numeric(data[[v]], v)
  type <- if (missing(type)) "auto" else .resolve_type(type)
  .check_choice(p.adjust.method, "p.adjust.method", stats::p.adjust.methods)

  selection <- if (type == "auto") "auto" else "user"
  checks <- .no_checks()
  if (type == "auto") {
    checks <- data.table::rbindlist(lapply(vars, function(v) {
      r <- .normality(stats::na.omit(data[[v]]))
      data.table::data.table(check = "normality", group = v, test = "Shapiro-Wilk",
                             statistic = r$statistic, p.value = r$p.value,
                             met = r$decision, note = r$note)
    }))
    type <- if (all(checks$met)) "p" else "np"
  }
  pr <- .pairs(vars)
  # A pair with fewer than four complete rows, or with a variable that takes a
  # single value in those rows, has no correlation: it is left out of the
  # table with a warning instead of stopping the whole matrix.
  why <- vapply(seq_len(nrow(pr)), function(i) {
    a <- data[[pr[i, 1L]]]
    b <- data[[pr[i, 2L]]]
    ok <- !is.na(a) & !is.na(b)
    if (sum(ok) < 4L) return(sprintf("%s and %s (%d complete %s)", pr[i, 1L], pr[i, 2L],
                                     sum(ok), if (sum(ok) == 1L) "row" else "rows"))
    one <- c(pr[i, 1L], pr[i, 2L])[c(stats::sd(a[ok]) == 0, stats::sd(b[ok]) == 0)]
    if (length(one)) return(sprintf("%s and %s (%s has a single value)", pr[i, 1L], pr[i, 2L],
                                    one[1L]))
    NA_character_
  }, "")
  skipped <- why[!is.na(why)]
  if (length(skipped) == nrow(pr))
    stop(sprintf(paste0("No pair of variables has a correlation: %s. A correlation needs ",
                        "at least four rows with both values present."),
                 .short_list(skipped)), call. = FALSE)
  if (length(skipped))
    warning(sprintf(paste0("%d %s left out, with too few complete rows or a single value: %s. ",
                           "A correlation needs at least four rows with both values present."),
                    length(skipped), if (length(skipped) == 1L) "pair was" else "pairs were",
                    .short_list(skipped)), call. = FALSE)
  rows <- lapply(which(is.na(why)), function(i) {
    r <- corr_test(data, pr[i, 1L], pr[i, 2L], type = type, rank.method = rank.method,
                   beta = beta, nboot = nboot, conf.level = conf.level,
                   character.only = TRUE)
    data.table::as.data.table(as.data.frame(r))
  })
  res <- data.table::rbindlist(rows)
  res[, p.adjusted := stats::p.adjust(p.value, p.adjust.method)]
  res[, p.adjust.method := p.adjust.method]
  data.table::setattr(res, "assumptions", checks)
  data.table::setattr(res, "info", list(selection = selection, type = type, vars = vars,
                                        skipped = skipped, kind = "corr_matrix"))
  data.table::setattr(res, "class", c("writR_corr", class(res)))
  res[]
}

#' @rdname corr_matrix
#' @param x A `writR_corr` table.
#' @export
print.writR_corr <- function(x, ...) {
  .check_dots(..., .fn = "print")
  cat("<writR>", x$method[1L], "for", nrow(x), "pairs; p values adjusted by",
      .adj_name(x$p.adjust.method[1L]), "\n")
  out <- data.frame(x = x$x, y = x$y, r = .fmt(x$estimate, 2),
                    CI = sprintf("[%s, %s]", .fmt(x$conf.low, 2), .fmt(x$conf.high, 2)),
                    p = style_p(x$p.value, relation = FALSE),
                    p.adjusted = style_p(x$p.adjusted, relation = FALSE), n = x$n_obs)
  print(out, row.names = FALSE)
  invisible(x)
}

#' @rdname corr_matrix
#' @param title,subtitle Plot labels.
#' @export
plot.writR_corr <- function(x, title = NULL, subtitle = NULL, ...) {
  .plot_symbols()
  .check_dots(..., .fn = "plot")
  vars <- attr(x, "info")$vars %||% unique(c(x$x, x$y))
  d <- data.frame(a = factor(x$y, levels = vars), b = factor(x$x, levels = rev(vars)),
                  r = x$estimate,
                  lab = paste0(.drop_zero(.fmt(x$estimate, 2)),
                               ifelse(x$p.adjusted < 0.05, "*", "")))
  col <- writr_colors()
  ggplot2::ggplot(d, ggplot2::aes(.data$a, .data$b, fill = .data$r)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.8) +
    ggplot2::geom_text(ggplot2::aes(label = .data$lab), size = 3.6) +
    ggplot2::scale_fill_gradient2(low = col[["accent"]], mid = "white", high = col[["main"]],
                                  limits = c(-1, 1), name = .es_symbol(x$effectsize[1L],
                                                                       FALSE)$symbol) +
    ggplot2::scale_x_discrete(labels = function(v) .lab_name(v, NULL)) +
    ggplot2::scale_y_discrete(labels = function(v) .lab_name(v, NULL)) +
    ggplot2::labs(x = NULL, y = NULL,
                  title = title %||% x$method[1L],
                  subtitle = subtitle %||% sprintf("* p < .05 after %s adjustment",
                                                    .adj_name(x$p.adjust.method[1L]))) +
    .writr_theme() +
    ggplot2::theme(panel.grid = ggplot2::element_blank())
}
