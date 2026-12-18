#' A results paragraph for a result
#'
#' Writes the result as the sentence a paper needs in its results section:
#' what was compared, the direction of the difference or association, the
#' descriptive statistics of each group and the test in APA style. Whether a
#' difference is called significant depends on `alpha`.
#'
#' The descriptive statistics follow the test: the mean and standard deviation
#' for parametric tests, the median and interquartile range for rank-based
#' tests, and the 20% trimmed mean and winsorized standard deviation for
#' robust tests. Variable names can be replaced by the words of the paper
#' with `labels`.
#'
#' For one variable of a [test_many()] table, take its row:
#' `results_text(tm[variable == "y1"])` gives that variable's sentence with
#' its adjusted p value, while `results_text(attr(tm, "results")$y1)` gives
#' the single test, without the adjustment.
#'
#' @param x A result of a writR test, [aov_r()], [pairwise_test()],
#'   [pairs_two_sample()], [corr_matrix()], [test_many()] or [table_one()],
#'   or a list of these.
#' @param alpha Significance level. Default `0.05`.
#' @param labels A named character vector that replaces variable names in the
#'   text, such as `c(sbp_post = "systolic pressure at 12 weeks")`. Defaults
#'   to the option `writR.labels`, so labels set once with
#'   `options(writR.labels = c(...))` apply to every sentence. Names without
#'   a label are written exactly as in the data.
#' @param digits Decimals of the descriptive statistics. Default `1`.
#' @param markdown `TRUE` writes the symbols in italics for R Markdown or
#'   Quarto.
#' @param lang Language of the text: `"en"` (English, the default) or `"es"`
#'   (Spanish). Defaults to the option `writR.lang`, so
#'   `options(writR.lang = "es")` sets it once for every call; see
#'   [writR-lang].
#' @param ... Not used; misspelled arguments are reported.
#'
#' @returns A character vector of class `writR_text`, one sentence per
#'   element, that prints as a paragraph. Use `paste(x, collapse = " ")` for
#'   a single string, or write it inline in R Markdown with
#'   `` `r knitr::inline_expr("results_text(res)")` ``.
#'
#' @seealso [methods_text()] for the methods section, [lablr()] for the test
#'   alone, [write_report()] to put everything in a document.
#'
#' @examples
#' res <- two_sample(clinic, arm, sbp_post)
#' results_text(res)
#' results_text(res, labels = c(sbp_post = "Systolic pressure after 12 weeks",
#'                              arm = "group"))
#'
#' results_text(k_sample(clinic, activity, steps))
#' results_text(corr_test(clinic, sbp_pre, sbp_post))
#' results_text(aov_r(stroop, score, between = gender, within = time, rowid = subject))
#'
#' # One variable of a test_many() table: its row keeps the adjusted p value,
#' # the result in attr(, "results") is the single test without it
#' tm <- test_many(clinic, arm, c(age, bmi, sbp_post))
#' results_text(tm[variable == "bmi"])
#' results_text(attr(tm, "results")$bmi)
#' @export
results_text <- function(x, alpha = 0.05, labels = NULL, digits = 1, markdown = FALSE,
                         lang = getOption("writR.lang", "en"), ...) {
  UseMethod("results_text")
}

#' @rdname results_text
#' @export
results_text.default <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                 markdown = FALSE,
                                 lang = getOption("writR.lang", "en"), ...) {
  if (inherits(x, "writR_desc")) stop("A descriptive table has no tests to write about: use table_one() for groups with their tests.", call. = FALSE)
  stop("`x` must be a writR result or a list of writR results.", call. = FALSE)
}

#' @rdname results_text
#' @export
results_text.writR <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                               markdown = FALSE,
                               lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown, lang)
  .as_text(.result_sentence(x, alpha, labels, digits, markdown))
}

#' @rdname results_text
#' @export
results_text.list <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                              markdown = FALSE,
                              lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown, lang)
  if (!length(x)) stop("The list is empty.", call. = FALSE)
  .as_text(unlist(lapply(x, function(r)
    unclass(results_text(r, alpha = alpha, labels = labels, digits = digits,
                         markdown = markdown, lang = lang)))))
}

#' @rdname results_text
#' @export
results_text.writR_aov <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                   markdown = FALSE,
                                   lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown, lang)
  lab <- .aov_labels(x, markdown)
  terms <- vapply(strsplit(x$x, ":", fixed = TRUE), function(p) {
    p <- .lab_name(p, labels)
    if (length(p) == 1L) sprintf(.tr("The effect of %s", "El efecto de %s"), p)
    else if (.in_es()) sprintf("La interacci\u00f3n entre %s", .and(p))
    else sprintf("The %s interaction", paste(p, collapse = " by "))
  }, "")
  sig <- x$p.value < alpha
  if (.in_es()) {
    # "El efecto ... fue significativo", "La interacci\u00f3n ... fue significativa".
    fem <- grepl(":", x$x, fixed = TRUE)
    word <- ifelse(sig, ifelse(fem, "significativa", "significativo"),
                   ifelse(fem, "no significativa", "no significativo"))
    return(.as_text(sprintf("%s sobre %s fue %s, %s.", terms, .lab_name(x$y, labels), word, lab)))
  }
  .as_text(sprintf("%s on %s was %s, %s.", terms, .lab_name(x$y, labels),
                   ifelse(sig, "significant", "not significant"), lab))
}

#' @rdname results_text
#' @export
results_text.writR_pairwise <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                        markdown = FALSE,
                                        lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown, lang)
  info <- attr(x, "info")
  intro <- if (identical(info$kind, "aov_pairs"))
    sprintf(.tr("Post-hoc comparisons of %s%s", "Las comparaciones post hoc de %s%s"),
            .and(.lab_name(info$term, labels)),
            if (length(info$by_vars)) sprintf(.tr(" within each level of %s", " dentro de cada nivel de %s"),
                                              .and(.lab_name(info$by_vars, labels))) else "")
  else sprintf(.tr("Pairwise comparisons with %s", "Las comparaciones por pares con %s"),
               .method_phrase(x$method[1L]))
  .pairs_sentence(x, intro, alpha, markdown)
}

#' @rdname results_text
#' @export
results_text.writR_pairs <- results_text.writR_pairwise

#' @rdname results_text
#' @export
results_text.writR_corr <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                    markdown = FALSE,
                                    lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown, lang)
  p <- x$p.adjusted
  sig <- !is.na(p) & p < alpha
  sym <- .es_symbol(x$effectsize[1L], markdown)$symbol
  pv <- function(i) sprintf("%s = %s, %s", sym, .drop_zero(.fmt(x$estimate[i], 2)),
                            .p_text(p[i], markdown))
  pairs <- sprintf(.tr("%s and %s", "%s y %s"), .lab_name(x$x, labels), .lab_name(x$y, labels))
  adj <- .adj_name(x$p.adjust.method[1L])
  first <- if (.in_es())
    sprintf("De los %d pares de variables, %d %s una correlaci\u00f3n significativa %s%s",
            nrow(x), sum(sig), if (sum(sig) == 1L) "mostr\u00f3" else "mostraron",
            if (x$p.adjust.method[1L] == "none") "sin ajuste" else sprintf("tras el ajuste de %s", adj),
            if (any(sig)) ":" else ".")
  else sprintf("Of the %d pairs of variables, %d %s significantly correlated after %s adjustment%s",
               nrow(x), sum(sig), if (sum(sig) == 1L) "was" else "were", adj,
               if (any(sig)) ":" else ".")
  if (!any(sig)) return(.as_text(first))
  .as_text(sprintf("%s %s.", first,
                   .and(sprintf("%s (%s)", pairs[sig], vapply(which(sig), pv, "")))))
}

#' @rdname results_text
#' @export
results_text.writR_many <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                    markdown = FALSE,
                                    lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "results_text")
  .text_args(alpha, labels, digits, markdown, lang)
  .check_many(x)
  results <- attr(x, "results")[x$variable]
  adj <- x$p.adjust.method[1L]
  out <- vapply(seq_along(results), function(i) {
    if (adj == "none") return(.result_sentence(results[[i]], alpha, labels, digits, markdown))
    s <- .result_sentence(results[[i]], alpha, labels, digits, markdown,
                          sig = x$p.adjusted[i] < alpha)
    sub("\\.$", sprintf(.tr(" (%s-adjusted %s).", " (ajustado por %s: %s)."), .adj_name(adj),
                         .p_text(x$p.adjusted[i], markdown)), s)
  }, "")
  .as_text(out)
}

#' @rdname results_text
#' @export
results_text.writR_report <- function(x, alpha = 0.05, labels = NULL, digits = 1,
                                      markdown = FALSE,
                                      lang = getOption("writR.lang", "en"), ...) {
  .use_lang(lang)
  tests <- attr(x, "tests")
  if (is.null(tests))
    stop("This table has no tests attached; call results_text() on the result itself.",
         call. = FALSE)
  results_text(tests, alpha = alpha, labels = labels, digits = digits,
               markdown = markdown, lang = lang, ...)
}

#' @export
print.writR_text <- function(x, ...) {
  cat(strwrap(paste(x, collapse = " ")), sep = "\n")
  invisible(x)
}

#' @export
format.writR_text <- function(x, ...) paste(unclass(x), collapse = " ")

#' @export
as.character.writR_text <- function(x, ...) paste(unclass(x), collapse = " ")

#' Check the shared arguments of results_text().
#' @noRd
.text_args <- function(alpha, labels, digits, markdown, lang) {
  .use_lang(lang, envir = parent.frame())
  .check_scalar(alpha, "alpha", 0, 1, lower_open = TRUE, upper_open = TRUE)
  .check_scalar(digits, "digits", 0, 10)
  .check_flag(markdown, "markdown")
  if (!is.null(labels) && (!is.character(labels) || is.null(names(labels)) ||
                           any(!nzchar(names(labels)))))
    stop("`labels` must be a named character vector, such as c(sbp = \"systolic pressure\").",
         call. = FALSE)
  invisible()
}

#' @noRd
.as_text <- function(s) structure(s, class = "writR_text")

#' A variable name, or its label.
#' @noRd
.lab_name <- function(v, labels) {
  # NULL uses the labels set in options(writR.labels); character() uses none.
  labels <- labels %||% getOption("writR.labels")
  out <- v
  hit <- !is.na(v) & v %in% names(labels)
  out[hit] <- unname(labels[v[hit]])
  out
}

#' Lower-case the first letter ("Linear regression" -> "linear regression").
#' @noRd
.lc <- function(s) paste0(tolower(substr(s, 1L, 1L)), substring(s, 2L))

#' Capitalise the first letter of a sentence.
#' @noRd
.cap <- function(s) paste0(toupper(substr(s, 1L, 1L)), substring(s, 2L))

#' The subject of a sentence: a label is capitalised, a variable name is left
#' as it is written in the data ("sbp_post", not "Sbp_post").
#' @noRd
.subject <- function(v, labels) {
  labels <- labels %||% getOption("writR.labels")
  # Names without a label stay exactly as in the data ("bmi", not "Bmi").
  if (!is.na(v) && v %in% names(labels)) .cap(unname(labels[v])) else v
}

#' A p value as text, with its symbol.
#' @noRd
.p_text <- function(p, markdown) {
  paste(if (markdown) "*p*" else "p", style_p(p))
}

#' Labels of the terms of an ANOVA, as in print().
#' @noRd
.aov_labels <- function(x, markdown) {
  vapply(seq_len(nrow(x)), function(i) {
    r <- .new_result("aov", y = x$y[i], x = x$x[i], statistic = x$statistic[i],
                     df = x$df[i], df.error = x$df.error[i], p.value = x$p.value[i],
                     method = "ANOVA",
                     es = list(estimate = x$estimate[i], conf.level = x$conf.level[i],
                               conf.low = x$conf.low[i], conf.high = x$conf.high[i]),
                     effectsize = x$effectsize[i], n_obs = x$n_obs[i])
    lablr(r, markdown = markdown)$full
  }, "")
}

#' Descriptive statistics of a vector in the style of the test.
#' @noRd
.desc_text <- function(v, type, digits, markdown) {
  v <- v[!is.na(v)]
  if (length(v) < 2L) return(NA_character_)
  cent_disp(v, type = if (type %in% c("p", "np", "r")) type else "p", k = digits,
            markdown = markdown)
}

#' The centre a test compares: mean, median or trimmed mean.
#' @noRd
.centre <- function(v, type) {
  v <- v[!is.na(v)]
  switch(type, np = stats::median(v), r = mean(v, trim = 0.2), mean(v))
}

#' Whether the first centre is above the second. When they tie (two equal
#' medians, say), the sign of the effect size, which compares the first with
#' the second, gives the direction.
#' @noRd
.above <- function(a, b, estimate) {
  if (isTRUE(all.equal(unname(a), unname(b))) && !is.na(estimate) && estimate != 0)
    return(estimate > 0)
  a > b
}

#' The sentence of a paired two-sample result.
#' @noRd
.paired_sentence <- function(Y, lv, desc, down, sig, lab, es) {
  if (es)
    return(if (sig) sprintf("%s %s significativamente de %s (%s) a %s (%s), %s.",
                            Y, if (down) "disminuy\u00f3" else "aument\u00f3",
                            lv[1L], desc[1L], lv[2L], desc[2L], lab)
           else sprintf("%s no cambi\u00f3 significativamente de %s (%s) a %s (%s), %s.",
                        Y, lv[1L], desc[1L], lv[2L], desc[2L], lab))
  if (sig) sprintf("%s %s significantly from %s (%s) to %s (%s), %s.",
                   Y, if (down) "decreased" else "increased",
                   lv[1L], desc[1L], lv[2L], desc[2L], lab)
  else sprintf("%s did not change significantly from %s (%s) to %s (%s), %s.",
               Y, lv[1L], desc[1L], lv[2L], desc[2L], lab)
}

#' " All 17 subjects whose value changed increased; the other 3 did not
#' change." when every non-zero difference of a rank-based paired test goes
#' the same way (the rank-biserial correlation at -1 or 1), or "".
#' @noRd
.same_way <- function(vals, type, estimate, down) {
  if (!identical(type, "np") || is.na(estimate) || abs(estimate) < 1 - 1e-12) return("")
  n <- length(vals[[1L]])
  same <- sum(vals[[1L]] == vals[[2L]], na.rm = TRUE)
  moved <- n - same
  if (.in_es()) {
    verb <- if (down) "disminuyeron" else "aumentaron"
    if (!same) return(sprintf(" Los %d sujetos %s.", n, verb))
    return(sprintf(" Los %d sujetos cuyo valor cambi\u00f3 %s; %s.", moved, verb,
                   if (same == 1L) "el sujeto restante no cambi\u00f3"
                   else sprintf("los otros %d no cambiaron", same)))
  }
  verb <- if (down) "decreased" else "increased"
  if (!same) return(sprintf(" All %d subjects %s.", n, verb))
  sprintf(" All %d subjects whose value changed %s; %s.", moved, verb,
          if (same == 1L) "the remaining subject did not change"
          else sprintf("the other %d did not change", same))
}

#' The sentence of one result.
#' @noRd
.result_sentence <- function(x, alpha, labels, digits, markdown, sig = NULL) {
  info <- attr(x, "info") %||% list()
  lab <- lablr(x, markdown = markdown)$full
  sig <- sig %||% isTRUE(x$p.value < alpha)
  y <- .lab_name(x$y, labels)
  g <- .lab_name(x$x, labels)
  Y <- .subject(x$y, labels)
  G <- .subject(x$x, labels)
  type <- info$type %||% "p"
  d <- attr(x, "data")
  es <- .in_es()
  switch(info$kind %||% "",
    one = {
      mu <- format(info$test_value)
      desc <- .desc_text(d$y, type, digits, markdown)
      up <- .above(.centre(d$y, type), info$test_value, x$estimate)
      if (es) {
        if (sig) sprintf("%s (%s) fue significativamente %s que %s, %s.", Y, desc,
                         if (up) "mayor" else "menor", mu, lab)
        else sprintf("%s (%s) no difiri\u00f3 significativamente de %s, %s.", Y, desc, mu, lab)
      } else {
        if (sig) sprintf("%s (%s) was significantly %s than %s, %s.", Y, desc,
                         if (up) "higher" else "lower", mu, lab)
        else sprintf("%s (%s) did not differ significantly from %s, %s.", Y, desc, mu, lab)
      }
    },
    two = {
      lv <- info$levels
      vals <- split(d[[x$y]], d[[x$x]])[lv]
      desc <- vapply(vals, .desc_text, "", type = type, digits = digits, markdown = markdown)
      cen <- vapply(vals, .centre, 0, type = type)
      down <- .above(cen[1L], cen[2L], x$estimate)
      if (isTRUE(info$paired)) {
        # Repeated measures read as a change from the first level to the second.
        return(paste0(.paired_sentence(Y, lv, desc, down, sig, lab, es),
                      .same_way(vals, type, x$estimate, down)))
      }
      if (sig) {
        hi <- if (down) 1L else 2L
        lo <- 3L - hi
        sprintf(.tr("%s was significantly higher in %s (%s) than in %s (%s), %s.",
                    "%s fue significativamente mayor en %s (%s) que en %s (%s), %s."),
                Y, lv[hi], desc[hi], lv[lo], desc[lo], lab)
      } else {
        sprintf(.tr("%s did not differ significantly between %s (%s) and %s (%s), %s.",
                    "%s no difiri\u00f3 significativamente entre %s (%s) y %s (%s), %s."),
                Y, lv[1L], desc[1L], lv[2L], desc[2L], lab)
      }
    },
    k = {
      lv <- info$levels
      vals <- split(d[[x$y]], d[[x$x]])[lv]
      desc <- vapply(vals, .desc_text, "", type = type, digits = digits, markdown = markdown)
      groups <- paste(sprintf("%s: %s", lv, desc), collapse = "; ")
      verb <- if (es) {
        if (isTRUE(info$paired)) c("cambi\u00f3 significativamente", "no cambi\u00f3 significativamente")
        else c("difiri\u00f3 significativamente", "no difiri\u00f3 significativamente")
      } else if (isTRUE(info$paired)) c("changed significantly", "did not change significantly")
      else c("differed significantly", "did not differ significantly")
      sprintf(.tr("%s %s across the levels of %s (%s), %s.", "%s %s entre los niveles de %s (%s), %s."),
              Y, if (sig) verb[1L] else verb[2L], g, groups, lab)
    },
    corr = {
      if (es) {
        if (sig) sprintf("%s y %s se correlacionaron de forma significativa y %s, %s.", G, y,
                         if (x$estimate > 0) "positiva" else "negativa", lab)
        else sprintf("%s y %s no se correlacionaron significativamente, %s.", G, y, lab)
      } else {
        if (sig) sprintf("%s and %s were significantly %s correlated, %s.", G, y,
                         if (x$estimate > 0) "positively" else "negatively", lab)
        else sprintf("%s and %s were not significantly correlated, %s.", G, y, lab)
      }
    },
    contingency = {
      if (is.na(x$y)) {
        if (es) sprintf("Las proporciones de %s %s las proporciones esperadas, %s.", g,
                        if (sig) "difirieron significativamente de" else "no difirieron significativamente de",
                        lab)
        else sprintf("The proportions of %s %s the expected proportions, %s.", g,
                     if (sig) "differed significantly from" else "did not differ significantly from",
                     lab)
      } else if (isTRUE(info$paired)) {
        tb <- d
        if (is.table(tb) && length(dim(tb)) == 2L && nrow(tb) == 2L && ncol(tb) == 2L &&
            identical(rownames(tb), colnames(tb))) {
          pc <- function(v) sprintf("%s%%", formatC(100 * v, digits = digits, format = "f"))
          verb <- if (es) { if (sig) "cambi\u00f3 significativamente" else "no cambi\u00f3 significativamente" }
                  else if (sig) "changed significantly" else "did not change significantly"
          return(sprintf(.tr("The proportion of %s %s from %s in %s to %s in %s, %s.",
                             "La proporci\u00f3n de %s %s de %s en %s a %s en %s, %s."),
                         rownames(tb)[1L], verb, pc(sum(tb[1L, ]) / sum(tb)), g,
                         pc(sum(tb[, 1L]) / sum(tb)), y, lab))
        }
        verb <- if (es) { if (sig) "cambiaron significativamente" else "no cambiaron significativamente" }
                else if (sig) "changed significantly" else "did not change significantly"
        sprintf(.tr("The proportions %s from %s to %s, %s.", "Las proporciones %s de %s a %s, %s."),
                verb, g, y, lab)
      }
      else if (es) sprintf("%s %s con %s, %s.", G,
                           if (sig) "se asoci\u00f3 significativamente" else "no se asoci\u00f3 significativamente",
                           y, lab)
      else sprintf("%s %s associated with %s, %s.", G,
                   if (sig) "was significantly" else "was not significantly", y, lab)
    },
    equivalence = {
      b <- info$bounds
      what <- switch(info$design,
                     one = sprintf(.tr("the mean of %s and %s", "la media de %s y %s"), y,
                                   format(info$test_value)),
                     sprintf(.tr("%s between %s and %s", "%s entre %s y %s"), y,
                             info$levels[1L] %||% .tr("the two levels", "los dos niveles"),
                             info$levels[2L] %||% ""))
      bounds <- sprintf("[%s, %s]", .fmt(b[1L], 2), .fmt(b[2L], 2))
      if (isTRUE(info$equivalent))
        sprintf(.tr("The difference in %s lay within the equivalence bounds %s, so equivalence was shown, %s.",
                    "La diferencia en %s qued\u00f3 dentro de los l\u00edmites de equivalencia %s, por lo que se demostr\u00f3 la equivalencia, %s."),
                what, bounds, lab)
      else
        sprintf(.tr("Equivalence was not shown for the difference in %s: the %s%% confidence interval was not inside the bounds %s, %s.",
                    "No se demostr\u00f3 la equivalencia de la diferencia en %s: el intervalo de confianza del %s%% no qued\u00f3 dentro de los l\u00edmites %s, %s."),
                what, format(100 * x$conf.level), bounds, lab)
    },
    sprintf("%s: %s.", Y, lab)
  )
}

#' Post-hoc comparisons as a sentence.
#' @noRd
.pairs_sentence <- function(x, intro, alpha, markdown) {
  p <- x$p.adjusted
  sig <- !is.na(p) & p < alpha
  adj <- x$p.adjust.method[1L]
  adj_txt <- if (grepl("^none", adj)) ""
             else sprintf(.tr(" (%s adjustment)", " (ajuste de %s)"), .adj_name(adj))
  pairs <- sprintf(.tr("%s and %s", "%s y %s"), x$group1, x$group2)
  ptxt <- vapply(p, .p_text, "", markdown = markdown)
  if ("by" %in% names(x)) ptxt <- sprintf("%s, %s", x$by, ptxt)
  if (!any(sig))
    return(.as_text(sprintf(.tr("%s%s found no pair of levels that differed significantly (smallest adjusted %s).",
                                "%s%s no encontraron ning\u00fan par de niveles con diferencias significativas (menor valor ajustado: %s)."),
                            intro, adj_txt, .p_text(min(p, na.rm = TRUE), markdown))))
  s <- sprintf(.tr("%s%s showed significant differences between %s.",
                   "%s%s mostraron diferencias significativas entre %s."), intro, adj_txt,
               .and(sprintf("%s (%s)", pairs[sig], ptxt[sig])))
  if (any(!sig))
    s <- c(s, if (.in_es()) {
      if (sum(!sig) == 1L) "El otro par no difiri\u00f3 significativamente."
      else sprintf("Los otros %d pares no difirieron significativamente.", sum(!sig))
    } else sprintf("The other %s did not differ significantly.",
                   if (sum(!sig) == 1L) "pair" else sprintf("%d pairs", sum(!sig))))
  .as_text(s)
}
