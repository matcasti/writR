#' Theme and colours of the writR plots
#'
#' `theme_writr()` is the ggplot2 theme of every plot in the package and
#' `writr_colors()` its named colours. Change them for every plot with the
#' options `writR.theme` (a ggplot2 theme) and `writR.colors` (a named vector
#' or list that overrides some colours).
#'
#' @param base_size Base font size, in points. Default `11`.
#' @param base_family Base font family.
#'
#' @returns `theme_writr()` returns a ggplot2 theme; `writr_colors()` returns
#'   a named character vector: `main`, `light`, `accent`, `points`, `line`,
#'   `neutral` and `groups1` to `groups8` (the palette for groups).
#'
#' @seealso [plot.writR()].
#'
#' @examples
#' writr_colors()
#' p <- plot(two_sample(ToothGrowth, supp, len))
#' p + theme_writr(base_size = 14)
#'
#' # Change the main colour of every plot
#' old <- options(writR.colors = c(main = "darkred"))
#' plot(one_sample(ToothGrowth, len, test.value = 20))
#' options(old)
#' @export
theme_writr <- function(base_size = 11, base_family = "") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(colour = "grey25"),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0),
      legend.position = "bottom"
    )
}

#' @rdname theme_writr
#' @export
writr_colors <- function() {
  col <- c(main = "#2E5C85", light = "#9DBDDB", accent = "#D55E00", points = "#5E7183",
           line = "#1B3247", neutral = "grey60",
           groups1 = "#2E5C85", groups2 = "#D55E00", groups3 = "#009E73",
           groups4 = "#CC79A7", groups5 = "#E69F00", groups6 = "#56B4E9",
           groups7 = "#7A7A8C", groups8 = "#B8860B")
  user <- getOption("writR.colors")
  if (length(user)) col[names(user)] <- unlist(user)
  col
}

#' Theme used by the plots (option or theme_writr()).
#' @noRd
.writr_theme <- function() getOption("writR.theme") %||% theme_writr()

#' Palette for k groups.
#' @noRd
.group_cols <- function(k) {
  col <- writr_colors()
  pal <- unname(col[paste0("groups", 1:8)])
  if (k <= 8L) pal[seq_len(k)] else grDevices::colorRampPalette(pal)(k)
}

#' Plot a writR result
#'
#' Draws the data behind a test with the result as subtitle: a histogram
#' with the reference value for one sample, points and boxes per group (with
#' a line per subject for paired data), and bars of counts for categorical
#' tests. The mean of each group is a diamond (the trimmed mean for robust
#' tests, the median for rank tests).
#'
#' @param x A `writR` result, or a `writR_aov` table from [aov_r()].
#' @param title Plot title. Default: the name of the test.
#' @param subtitle Plot subtitle. Default: the result from [lablr()].
#' @param ... Not used; unknown arguments give a warning.
#'
#' @returns A ggplot object, drawn when printed, so it can be changed with `+`
#'   before.
#'
#' @seealso [theme_writr()] and [writr_colors()] for the look,
#'   [writR-result] for the other methods.
#'
#' @examples
#' plot(two_sample(ToothGrowth, supp, len))
#' plot(k_sample(stroop, time, score, rowid = subject, paired = TRUE))
#' plot(contingency(mtcars, am, vs))
#'
#' # Cell means with 95% confidence intervals of a factorial ANOVA
#' plot(aov_r(ToothGrowth, len, between = c("supp", "dose")))
#' @export
plot.writR <- function(x, title = NULL, subtitle = NULL, ...) {
  .plot_symbols()
  .check_dots(..., .fn = "plot")
  info <- attr(x, "info") %||% list()
  title <- title %||% x$method
  subtitle <- subtitle %||% lablr(x)$full
  p <- switch(info$kind %||% "two",
              one = .plot_one(x, info),
              contingency = .plot_counts(x, info),
              corr = .plot_corr(x, info),
              equivalence = .plot_equivalence(x, info),
              .plot_groups(x, info))
  p + ggplot2::labs(title = title, subtitle = subtitle) + .writr_theme()
}

#' Centre used in the plots for each type of test.
#' @noRd
.centre_fun <- function(type) {
  switch(type %||% "p",
         np = stats::median,
         r = function(v) mean(v, trim = 0.2),
         mean)
}

#' Histogram of one sample with the reference value.
#' @noRd
.plot_one <- function(x, info) {
  col <- writr_colors()
  v <- attr(x, "data")$y
  ctr <- .centre_fun(info$type)(v)
  dd <- data.frame(v = v)
  ggplot2::ggplot(dd, ggplot2::aes(x = .data$v)) +
    ggplot2::geom_histogram(bins = max(10L, min(30L, ceiling(sqrt(length(v))))),
                            fill = col[["light"]], colour = "white") +
    ggplot2::geom_vline(xintercept = info$test_value, linetype = "dashed",
                        colour = col[["accent"]], linewidth = 0.8) +
    ggplot2::geom_vline(xintercept = ctr, colour = col[["main"]], linewidth = 1) +
    ggplot2::annotate("text", x = info$test_value, y = Inf, vjust = 1.5, hjust = -0.05,
                      label = paste("test value", format(info$test_value)),
                      colour = col[["accent"]], size = 3.2) +
    ggplot2::labs(x = .lab_name(x$y, NULL), y = "Count")
}

#' Scatter plot with the fitted line (Pearson, percentage bend) or a
#' smoother (rank correlations, whose association need not be linear).
#' @noRd
.plot_corr <- function(x, info) {
  col <- writr_colors()
  d <- as.data.frame(attr(x, "data"))
  names(d) <- c("a", "b")
  smooth <- if (identical(info$type, "np"))
    ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE,
                         colour = col[["main"]], linewidth = 1)
  else ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
                            colour = col[["main"]], fill = col[["light"]], linewidth = 1)
  ggplot2::ggplot(d, ggplot2::aes(.data$a, .data$b)) +
    smooth +
    ggplot2::geom_point(colour = col[["points"]], alpha = 0.8, size = 2) +
    ggplot2::labs(x = .lab_name(x$x, NULL), y = .lab_name(x$y, NULL))
}

#' The equivalence plot: the confidence interval of the difference against
#' the bounds, with the equivalence region shaded.
#' @noRd
.plot_equivalence <- function(x, info) {
  col <- writr_colors()
  b <- info$bounds
  span <- range(c(b, x$conf.low, x$conf.high, 0))
  pad <- diff(span) * 0.15
  d <- data.frame(est = x$estimate, lo = x$conf.low, hi = x$conf.high, row = "")
  ggplot2::ggplot(d, ggplot2::aes(y = .data$row)) +
    ggplot2::annotate("rect", xmin = b[1L], xmax = b[2L], ymin = -Inf, ymax = Inf,
                      fill = col[["light"]], alpha = 0.35) +
    ggplot2::geom_vline(xintercept = b, linetype = "dashed", colour = col[["accent"]]) +
    ggplot2::geom_vline(xintercept = 0, colour = col[["neutral"]]) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$lo, xmax = .data$hi), orientation = "y",
                           width = 0.15, colour = col[["main"]], linewidth = 1) +
    ggplot2::geom_point(ggplot2::aes(x = .data$est), colour = col[["main"]], size = 3.5) +
    ggplot2::scale_x_continuous(limits = span + c(-pad, pad)) +
    ggplot2::labs(x = sprintf("Mean difference with %s%% CI (dashed: equivalence bounds)",
                              format(100 * x$conf.level)), y = NULL)
}

#' Points, boxes and centres for two or more groups.
#' @noRd
.plot_groups <- function(x, info) {
  col <- writr_colors()
  d <- as.data.frame(attr(x, "data"))
  dd <- data.frame(g = d[[x$x]], v = d[[x$y]], id = d$rowid)
  k <- nlevels(dd$g)
  pal <- .group_cols(k)
  ctr <- stats::aggregate(v ~ g, dd, .centre_fun(info$type))
  p <- ggplot2::ggplot(dd, ggplot2::aes(x = .data$g, y = .data$v))
  if (isTRUE(info$paired)) {
    p <- p + ggplot2::geom_line(ggplot2::aes(group = .data$id), colour = col[["neutral"]],
                                alpha = 0.35, linewidth = 0.3)
  }
  p +
    ggplot2::geom_boxplot(ggplot2::aes(fill = .data$g), width = 0.45, alpha = 0.25,
                          outlier.shape = NA, colour = col[["line"]]) +
    ggplot2::geom_point(ggplot2::aes(colour = .data$g), alpha = 0.6, size = 1.6,
                        position = if (isTRUE(info$paired)) "identity"
                                   else ggplot2::position_jitter(width = 0.12, height = 0,
                                                                 seed = 1)) +
    ggplot2::geom_point(data = ctr, shape = 23, size = 3.4, fill = "white",
                        colour = col[["line"]], stroke = 1) +
    ggplot2::scale_fill_manual(values = pal, guide = "none") +
    ggplot2::scale_colour_manual(values = pal, guide = "none") +
    ggplot2::labs(x = .lab_name(x$x, NULL), y = .lab_name(x$y, NULL))
}

#' Bars of counts for categorical tests.
#' @noRd
.plot_counts <- function(x, info) {
  col <- writr_colors()
  tab <- attr(x, "data")
  if (length(dim(tab)) == 1L) {
    dd <- data.frame(level = names(tab), n = as.vector(tab))
    dd$level <- factor(dd$level, levels = names(tab))
    return(ggplot2::ggplot(dd, ggplot2::aes(x = .data$level, y = .data$n)) +
             ggplot2::geom_col(fill = col[["main"]], width = 0.6) +
             ggplot2::geom_text(ggplot2::aes(label = .data$n), vjust = -0.4, size = 3.5) +
             ggplot2::labs(x = .lab_name(x$x, NULL), y = "Count"))
  }
  dd <- as.data.frame(tab, stringsAsFactors = TRUE)
  names(dd) <- c("a", "b", "n")
  lab_a <- if (isTRUE(info$paired)) paste(.lab_name(x$x, NULL), "(first)") else .lab_name(x$x, NULL)
  lab_b <- if (isTRUE(info$paired)) paste(.lab_name(x$y, NULL), "(second)") else .lab_name(x$y, NULL)
  ggplot2::ggplot(dd, ggplot2::aes(x = .data$a, y = .data$n, fill = .data$b)) +
    ggplot2::geom_col(position = "fill", width = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = .data$n), position = ggplot2::position_fill(vjust = 0.5),
                       colour = "white", size = 3.5) +
    ggplot2::scale_fill_manual(values = .group_cols(nlevels(dd$b)), name = lab_b) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(round(100 * v), "%")) +
    ggplot2::labs(x = lab_a, y = "Proportion")
}

#' @rdname plot.writR
#' @export
plot.writR_aov <- function(x, title = NULL, subtitle = NULL, ...) {
  .plot_symbols()
  .check_dots(..., .fn = "plot")
  info <- attr(x, "info")
  model <- attr(x, "model")
  long <- as.data.frame(model$data$long)
  fac <- c(info$within, info$between)
  y <- x$y[1L]
  long$.v <- long[[y]]
  grp <- long[fac]
  m <- stats::aggregate(long$.v, grp, mean)
  s <- stats::aggregate(long$.v, grp, function(v) stats::sd(v) / sqrt(length(v)) *
                          stats::qt(0.975, length(v) - 1L))
  n <- names(m)
  m$lo <- m$x - s$x
  m$hi <- m$x + s$x
  col <- writr_colors()
  pd <- ggplot2::position_dodge(width = if (length(fac) >= 2L) 0.25 else 0)
  if (length(fac) >= 2L) {
    p <- ggplot2::ggplot(m, ggplot2::aes(x = .data[[n[1L]]], y = .data$x,
                                         colour = .data[[n[2L]]], group = .data[[n[2L]]])) +
      ggplot2::geom_line(position = pd, linewidth = 0.8) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$lo, ymax = .data$hi),
                             width = 0.12, position = pd) +
      ggplot2::geom_point(size = 2.6, position = pd)
  } else {
    p <- ggplot2::ggplot(m, ggplot2::aes(x = .data[[n[1L]]], y = .data$x, group = 1)) +
      ggplot2::geom_line(colour = col[["main"]], linewidth = 0.8) +
      ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$lo, ymax = .data$hi), width = 0.12,
                             colour = col[["main"]]) +
      ggplot2::geom_point(size = 2.6, colour = col[["main"]])
  }
  if (length(fac) >= 2L)
    p <- p + ggplot2::scale_colour_manual(values = .group_cols(nlevels(factor(m[[n[2L]]]))))
  if (length(fac) >= 3L) p <- p + ggplot2::facet_wrap(n[3:length(fac)])
  p + ggplot2::labs(title = title %||% "Cell means with 95% confidence intervals",
                    subtitle = subtitle %||% paste(sprintf("%s: %s", x$x, lablr(x)$full),
                                                   collapse = "\n"),
                    x = .lab_name(n[1L], NULL), y = .lab_name(y, NULL),
                    colour = if (length(fac) >= 2L) .lab_name(n[2L], NULL)) +
    .writr_theme()
}

#' plot() of a table of several tests: each test is drawn on its own.
#' @noRd
.plot_one_at_a_time <- function(x, hint) {
  stop(sprintf("plot() draws one test at a time: %s", hint), call. = FALSE)
}

#' @export
plot.writR_many <- function(x, ...) {
  v <- if (.many_intact(x)) names(attr(x, "results"))[1L] else "age"
  .plot_one_at_a_time(x, sprintf("use plot(attr(x, \"results\")$%s) for one variable.", v))
}

#' @export
plot.writR_report <- function(x, ...) {
  m <- .many_of(x)
  v <- if (is.null(m)) "age" else names(attr(m, "results"))[1L]
  .plot_one_at_a_time(x, sprintf(paste0("for one variable of this table, use ",
                                        "plot(attr(attr(x, \"tests\"), \"results\")$%s)."), v))
}

#' @export
plot.writR_pairs <- function(x, ...) {
  .plot_one_at_a_time(x, "draw the test of all groups (for example plot(k_sample(...))), which shows every group.")
}

#' @export
plot.writR_pairwise <- plot.writR_pairs
