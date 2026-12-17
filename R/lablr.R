#' Inline results in APA style
#'
#' Writes the result of a test as the text that goes in a paper: the
#' statistic with its degrees of freedom, the p value, the effect size and its
#' confidence interval, for example
#' `t(98) = 2.51, p = .014, g = 0.50, 95% CI [0.10, 0.89]`. With
#' `markdown = TRUE` the symbols are written for R Markdown or Quarto, with
#' italics and LaTeX math.
#'
#' Following APA style, p values have no leading zero and are shown as
#' `p < .001` when smaller than that, effect sizes that cannot exceed one (r,
#' eta and omega squared, W, V) also have no leading zero, and degrees of
#' freedom are shown with decimals only when a correction (Welch,
#' Greenhouse-Geisser, Huynh-Feldt) makes them fractional.
#'
#' @param t A result of [one_sample()], [two_sample()], [k_sample()],
#'   [rm_anova()], [contingency()], [autest()], [aov_r()] or
#'   [pairs_two_sample()], or a data frame or list with the same fields.
#' @param markdown Logical. `TRUE` writes the labels with Markdown and LaTeX
#'   (for inline code in R Markdown or Quarto); the default `FALSE` writes
#'   plain text. With `options(writR.math = "unicode")`, `TRUE` writes
#'   Markdown italics with Unicode symbols instead of LaTeX (`*r*`, `*chi*`
#'   with a superscript two, `ln(*W*)`), which need no MathJax and read well
#'   when copied into a word processor. The option applies to every function
#'   with a `markdown` argument.
#'
#' @returns A list of class `writR_label` with the character elements
#'   `stats` (statistic and degrees of freedom), `p`, `es` (effect size), `ci`
#'   (its confidence interval) and `full` (all of them, separated by commas),
#'   each with one value per row of `t`. For [aov_r()] results it is a
#'   `data.table` with one row per term and a column `x` naming the term.
#'
#' @seealso [style_p()] for the p values, [methods_text()] for the methods
#'   section, and the article *Reporting in R Markdown and Quarto* on the
#'   package website.
#'
#' @references American Psychological Association (2020). *Publication manual
#'   of the American Psychological Association* (7th ed.).
#'   \doi{10.1037/0000165-000}
#'
#' @examples
#' res <- two_sample(ToothGrowth, supp, len)
#' lablr(res)
#' lablr(res)$full
#' lablr(res, markdown = TRUE)$full
#'
#' # Every term of a factorial ANOVA
#' lablr(aov_r(stroop, score, between = gender, within = time, rowid = subject))
#' @export
lablr <- function(t, markdown = FALSE) {
  .check_flag(markdown, "markdown")
  if (inherits(t, "writR_label")) return(t)
  if (inherits(t, "writR_reg")) return(.reg_labels(t, markdown))
  if (inherits(t, "writR_aov")) {
    lab <- .labels(as.list(t), markdown)
    out <- data.table::data.table(x = t$x)
    out[, names(lab) := unclass(lab)[names(lab)]]
    return(out[])
  }
  if (!is.list(t) || is.null(t$method))
    stop("`t` must be a writR result, or a data frame or list with its fields ",
         "(method, statistic, df, p.value, estimate, ...).", call. = FALSE)
  .labels(t, markdown)
}

#' @export
print.writR_label <- function(x, ...) {
  print(data.table::as.data.table(unclass(x)))
  invisible(x)
}

#' @export
as.data.frame.writR_label <- function(x, row.names = NULL, optional = FALSE, ...) {
  as.data.frame(unclass(x), row.names = row.names, optional = optional,
                stringsAsFactors = FALSE)
}

#' Vectorised label builder.
#' @noRd
.labels <- function(t, markdown) {
  n <- length(t$method)
  get <- function(f, fill = NA) if (is.null(t[[f]])) rep(fill, n) else t[[f]]
  stat <- get("statistic", NA_real_)
  df <- get("df", NA_real_)
  df2 <- get("df.error", NA_real_)
  p <- get("p.value", NA_real_)
  est <- get("estimate", NA_real_)
  lvl <- get("conf.level", NA_real_)
  lo <- get("conf.low", NA_real_)
  hi <- get("conf.high", NA_real_)
  es_name <- get("effectsize", NA_character_)

  sym <- lapply(seq_len(n), function(i) .stat_symbol(t$method[i], markdown))
  es_sym <- lapply(seq_len(n), function(i) .es_symbol(es_name[i], markdown))

  df_txt <- ifelse(is.na(df), "",
                   ifelse(is.na(df2), sprintf("(%s)", .fmt_df(df)),
                          sprintf("(%s, %s)", .fmt_df(df), .fmt_df(df2))))
  stats <- vapply(seq_len(n), function(i) {
    if (is.na(stat[i]) || is.null(sym[[i]])) return(NA_character_)
    if (!grepl("ln", sym[[i]], fixed = TRUE))
      return(paste0(sym[[i]], df_txt[i], " = ", .fmt(stat[i], 2)))
    # W and V are given on the log scale; when the log is not finite (V = 0,
    # every non-zero difference going the same way) the statistic itself is.
    if (stat[i] > 0) return(paste0(sym[[i]], df_txt[i], " = ", .fmt(log(stat[i]), 2)))
    paste0(sub("\\\\?ln\\((.*)\\)", "\\1", sym[[i]]), df_txt[i], " = ",
           if (stat[i] == round(stat[i])) format(stat[i]) else .fmt(stat[i], 2))
  }, character(1))

  p_lab <- ifelse(is.na(p), NA_character_,
                  paste0(if (markdown) "*p* " else "p ", style_p(pmin(pmax(p, 0), 1))))

  es <- vapply(seq_len(n), function(i) {
    if (is.na(est[i]) || is.null(es_sym[[i]]$symbol)) return(NA_character_)
    v <- .fmt(est[i], 2)
    if (es_sym[[i]]$bounded) v <- .drop_zero(v)
    paste0(es_sym[[i]]$symbol, " = ", v)
  }, character(1))

  ci <- vapply(seq_len(n), function(i) {
    b <- isTRUE(es_sym[[i]]$bounded)
    lv <- lvl[i]
    if (!is.na(lv) && lv <= 1) lv <- lv * 100
    # An effect size at its bound (r = -1 or 1) has no interval to report.
    if ((is.na(lo[i]) || is.na(hi[i])) && b && !is.na(est[i]) && !is.na(lv) &&
        abs(est[i]) >= 1 - 1e-12)
      return(paste(.ci_label(lv), .tr("not estimable", "no estimable")))
    if (is.na(lo[i]) || is.na(hi[i])) return(NA_character_)
    f <- function(v) if (b) .drop_zero(.fmt(v, 2)) else .fmt(v, 2)
    sprintf("%s [%s, %s]", .ci_label(lv), f(lo[i]), f(hi[i]))
  }, character(1))

  full <- vapply(seq_len(n), function(i) {
    parts <- c(stats[i], p_lab[i], es[i], ci[i])
    paste(parts[!is.na(parts)], collapse = ", ")
  }, character(1))

  structure(list(stats = stats, p = p_lab, es = es, ci = ci, full = full),
            class = c("writR_label", "list"))
}

#' Symbol of the test statistic, from the name of the method.
#' @noRd
.stat_symbol <- function(method, markdown) {
  m <- tolower(method)
  pick <- function(plain, md) if (!markdown) plain else .math(md, .md_unicode(plain))
  if (is.na(m)) return(NULL)
  if (grepl("regression|linear mixed model", m)) return(pick("t", "$t$"))
  if (grepl("likelihood-ratio", m)) return(pick(.chi2(), "$\\chi^2$"))
  if (grepl("sum-of-squares f test", m)) return(pick("F", "$F$"))
  if (grepl("fisher's exact", m)) return(NULL)
  if (grepl("tost", m)) return(pick("t", "$t_{~TOST}$"))
  if (grepl("games-howell|durbin|rmmcp", m)) return(pick("t", "$t$"))
  if (grepl("dunn", m)) return(pick("z", "$z$"))
  if (grepl("pearson's product|percentage bend", m)) return(pick("t", "$t_{~Student}$"))
  if (grepl("spearman", m)) return(pick("S", "$S$"))
  if (grepl("kendall's rank", m) && grepl("normal approximation", m)) return(pick("z", "$z$"))
  if (grepl("kendall's rank", m)) return(pick("T", "$T$"))
  if (grepl("yuen", m)) return(pick("t", "$t_{~Yuen}$"))
  if (grepl("trimmed mean", m) && grepl("one-sample|one sample", m))
    return(pick("t", "$t_{~trimmed}$"))
  if (grepl("trimmed", m)) return(pick("F", "$F_{~trimmed}$"))
  if (grepl("welch two sample", m)) return(pick("t", "$t_{~Welch}$"))
  if (grepl("t-test", m)) return(pick("t", "$t_{~Student}$"))
  if (grepl("wilcoxon rank sum", m)) return(pick("ln(W)", "$\\ln(W)$"))
  if (grepl("wilcoxon signed rank", m)) return(pick("ln(V)", "$\\ln(V)$"))
  if (grepl("greenhouse", m)) return(pick("F", "$F_{~GG}$"))
  if (grepl("huynh", m)) return(pick("F", "$F_{~HF}$"))
  if (grepl("welch", m) && grepl("anova", m)) return(pick("F", "$F_{~Welch}$"))
  if (grepl("anova", m)) return(pick("F", "$F_{~Fisher}$"))
  if (grepl("kruskal", m)) return(pick(.chi2(), "$\\chi^2_{~Kruskal-Wallis}$"))
  if (grepl("friedman", m)) return(pick(.chi2(), "$\\chi^2_{~Friedman}$"))
  if (grepl("mcnemar", m)) return(pick(.chi2(), "$\\chi^2_{~McNemar}$"))
  if (grepl("given probabilities", m)) return(pick(.chi2(), "$\\chi^2_{~gof}$"))
  if (grepl("chi-squared", m)) return(pick(.chi2(), "$\\chi^2_{~Pearson}$"))
  pick("stat", "$stat$")
}

#' Symbol of the effect size and whether it is bounded by one.
#' @noRd
.es_symbol <- function(name, markdown) {
  e <- tolower(name)
  out <- function(plain, md, bounded)
    list(symbol = if (!markdown) plain else .math(md, .md_unicode(plain)), bounded = bounded)
  if (is.na(e)) return(list(symbol = NULL, bounded = FALSE))
  if (grepl("unstandardized coefficient", e)) return(out("b", "*b*", FALSE))
  if (grepl("parameter estimate", e)) return(out("estimate", "*estimate*", FALSE))
  if (grepl("akaike weight", e)) return(out("w", "*w*", TRUE))
  if (grepl("mean difference", e)) return(out("MD", "$MD$", FALSE))
  if (grepl("pearson's r", e)) return(out("r", "$r_{~Pearson}$", TRUE))
  if (grepl("spearman", e)) return(out(.sym("\u03c1", "rho"), "$\\rho_{~Spearman}$", TRUE))
  if (grepl("tau", e)) return(out(.sym("\u03c4", "tau"), "$\\tau_{~Kendall}$", TRUE))
  if (grepl("percentage bend", e)) return(out("rpb", "$r_{~pb}$", TRUE))
  if (grepl("hedges", e)) return(out("g", "$g_{~Hedges}$", FALSE))
  if (grepl("cohen's d|cohens_d", e)) return(out("d", "$d_{~Cohen}$", FALSE))
  if (grepl("akp|algina", e)) return(out("dR", "$d_{~R}^{AKP}$", FALSE))
  if (grepl("biserial", e)) return(out("r", "$\\widehat{r}_{biserial}$", TRUE))
  if (grepl("omega", e)) return(out(.sym("\u03c9\u00b2", "omega2"), "$\\widehat{\\omega}_p^2$", TRUE))
  if (grepl("eta", e)) return(out(.sym("\u03b7\u00b2", "eta2"), "$\\widehat{\\eta}_p^2$", TRUE))
  if (grepl("epsilon", e)) return(out(.sym("\u03b5\u00b2", "epsilon2"), "$\\widehat{\\epsilon}^2$", TRUE))
  if (grepl("kendall", e)) return(out("W", "$W_{~Kendall}$", TRUE))
  if (grepl("explanatory|xi", e)) return(out(.sym("\u03be", "xi"), "$\\widehat{\\xi}$", TRUE))
  if (grepl("cramer", e)) return(out("V", "$V_{~Cramer}$", TRUE))
  if (grepl("pearson's c|pearsons_c", e)) return(out("C", "$C_{~Pearson}$", TRUE))
  if (grepl("cohen's g|cohens_g", e)) return(out("g", "$g_{~Cohen}$", TRUE))
  if (grepl("odds", e)) return(out("OR", "$OR$", FALSE))
  out("ES", "$ES$", FALSE)
}

#' "95% CI" (or "IC 95%" in Spanish) for a level given in percent.
#' @noRd
.ci_label <- function(level) sprintf(.tr("%s%% CI", "IC %s%%"), format(level))

#' A confidence interval without its "95% CI " (or "IC 95% ") label.
#' @noRd
.ci_bare <- function(ci) sub("^(\\d+(\\.\\d+)?% CI|IC \\d+(\\.\\d+)?%) ", "", ci)

#' A symbol for Markdown: LaTeX math (the default) or, with
#' `options(writR.math = "unicode")`, Markdown italics with Unicode letters,
#' which need no MathJax and survive copying into a word processor.
#' @noRd
.math <- function(latex, unicode) {
  if (identical(getOption("writR.math", "latex"), "unicode")) unicode else latex
}

#' A plain symbol in Markdown italics: "t" -> "*t*", "chi2" -> "*chi*2",
#' "ln(W)" -> "ln(*W*)", "dR" -> "*d*~R~".
#' @noRd
.md_unicode <- function(plain) {
  special <- c("ln(W)" = "ln(*W*)", "ln(V)" = "ln(*V*)", dR = "*d*~R~", rpb = "*r*~pb~",
               MD = "*MD*", OR = "*OR*", ES = "*ES*")
  if (plain %in% names(special)) return(special[[plain]])
  sq <- if (endsWith(plain, "\u00b2")) "\u00b2" else if (grepl("^[a-z]+2$", plain)) "2" else ""
  paste0("*", substr(plain, 1L, nchar(plain) - nchar(sq)), "*", sq)
}

#' Plain-text chi-squared symbol (ASCII escapes keep the source portable).
#' @noRd
.chi2 <- function() .sym("\u03c7\u00b2", "chi2")

#' Greek symbol, or its ASCII spelling with `options(writR.ascii = TRUE)`
#' (for graphics devices without Unicode fonts, such as pdf()).
#' @noRd
.sym <- function(unicode, ascii) if (isTRUE(getOption("writR.ascii"))) ascii else unicode

#' Whether the graphics device that will draw a plot lacks Unicode text: the
#' pdf() and postscript() devices (the default outside interactive sessions)
#' cannot measure Greek letters, and recent R versions stop with an error.
#' @noRd
.ascii_device <- function() {
  dev <- names(grDevices::dev.cur())
  if (identical(dev, "null device")) {
    d <- getOption("device")
    dev <- if (is.character(d)) d
           else if (identical(d, grDevices::pdf)) "pdf"
           else if (identical(d, grDevices::postscript)) "postscript"
           else ""
  }
  dev %in% c("pdf", "postscript", "xfig", "pictex")
}

#' Within a plot method, use ASCII symbols when the device needs them.
#' @noRd
.plot_symbols <- function(envir = parent.frame()) {
  if (!isTRUE(getOption("writR.ascii")) && .ascii_device()) {
    op <- options(writR.ascii = TRUE)
    do.call(on.exit, list(substitute(options(op), list(op = op)), add = TRUE), envir = envir)
  }
  invisible()
}
