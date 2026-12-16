#' Write the analyses to a Word, HTML or Markdown document
#'
#' Puts every analysis given into one document, ready to paste into a paper:
#' a Methods paragraph with the tests, checks and software (as from
#' [methods_text()]), a Results paragraph with one sentence per finding (as
#' from [results_text()]), a numbered table for each analysis, a numbered
#' figure for each analysis that has a plot, and the references.
#'
#' The format follows the extension of `file`: `.docx` (Word), `.html` or
#' `.md` (GitHub Markdown, with the figures in a folder beside it). Writing
#' the document needs the packages rmarkdown and knitr and the program
#' pandoc, which comes with RStudio.
#'
#' @param ... The analyses: results of the writR tests, [aov_r()],
#'   [pairwise_test()], [pairs_two_sample()], [corr_matrix()],
#'   [test_many()], [table_one()], [report_table()] or [desc_table()].
#'   Names, when given, become the captions of their tables and figures.
#' @param file Path of the document to write, ending in `.docx`, `.html` or
#'   `.md`.
#' @param title Title of the document. Defaults to "Statistical report" (or
#'   "Informe estadistico" in Spanish).
#' @param figures `TRUE` (default) adds a figure for each analysis that has a
#'   [plot()] method.
#' @param software `TRUE` (default) names R and writR, with their versions,
#'   in the Methods.
#' @param overwrite `TRUE` replaces `file` if it exists.
#' @param quiet `FALSE` shows the progress of the rendering.
#' @param lang Language of the headings and text: `"en"` (English, the default) or `"es"`
#'   (Spanish). Defaults to the option `writR.lang`, so
#'   `options(writR.lang = "es")` sets it once for every call; see
#'   [writR-lang].
#' @inheritParams results_text
#'
#' @returns The path of the document, invisibly.
#'
#' @seealso [results_text()], [methods_text()], [report_table()],
#'   [table_one()].
#'
#' @examples
#' \donttest{
#' if (rmarkdown::pandoc_available()) {
#'   f <- file.path(tempdir(), "report.docx")
#'   write_report(
#'     "Baseline characteristics" = table_one(clinic, arm, c(age, sex, bmi)),
#'     "Blood pressure after training" = two_sample(clinic, arm, sbp_post),
#'     file = f, overwrite = TRUE
#'   )
#' }
#' }
#' @export
write_report <- function(..., file, title = NULL, alpha = 0.05,
                         labels = NULL, digits = 1, figures = TRUE, software = TRUE,
                         overwrite = FALSE, quiet = TRUE, lang = getOption("writR.lang", "en")) {
  .use_lang(lang)
  title <- title %||% .tr("Statistical report", "Informe estad\u00edstico")
  objs <- list(...)
  if (!length(objs)) stop("Give at least one analysis to report.", call. = FALSE)
  ok <- vapply(objs, inherits, NA, c("writR", "writR_aov", "writR_pairwise", "writR_pairs",
                                     "writR_reg", "writR_models", "writR_corr", "writR_many", "writR_report", "writR_desc"))
  if (!all(ok)) {
    bad <- names(objs)[!ok] %||% character()
    stop(sprintf("Every analysis must be a writR result or table%s.",
                 if (any(nzchar(bad))) sprintf(" (not: %s)", paste(bad[nzchar(bad)], collapse = ", "))
                 else ""), call. = FALSE)
  }
  if (missing(file) || !is.character(file) || length(file) != 1L || !nzchar(file))
    stop("`file` must be the path of the document to write.", call. = FALSE)
  ext <- tolower(tools::file_ext(file))
  if (!ext %in% c("docx", "html", "md"))
    stop("`file` must end in .docx, .html or .md.", call. = FALSE)
  if (!is.character(title) || length(title) != 1L) stop("`title` must be a string.", call. = FALSE)
  .check_flag(figures, "figures")
  .check_flag(software, "software")
  .check_flag(overwrite, "overwrite")
  .check_flag(quiet, "quiet")
  .text_args(alpha, labels, digits, FALSE, lang)
  if (file.exists(file) && !overwrite)
    stop(sprintf("\"%s\" already exists; use `overwrite = TRUE` to replace it.", file), call. = FALSE)
  for (pkg in c("rmarkdown", "knitr"))
    if (!requireNamespace(pkg, quietly = TRUE))
      stop(sprintf("Writing a document needs the package %s: install.packages(\"%s\").", pkg, pkg),
           call. = FALSE)
  if (!rmarkdown::pandoc_available())
    stop("Writing a document needs pandoc, which comes with RStudio ",
         "(or see https://pandoc.org/installing.html).", call. = FALSE)

  rmd <- .report_rmd(objs, title, alpha, labels, digits, figures, software)
  env <- new.env(parent = asNamespace("writR"))
  env$.objs <- objs
  env$.tables <- rmd$tables
  dir <- tempfile("writR_report")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  src <- file.path(dir, "report.Rmd")
  writeLines(enc2utf8(rmd$text), src, useBytes = TRUE)
  fmt <- switch(ext,
                docx = rmarkdown::word_document(),
                html = rmarkdown::html_document(self_contained = TRUE),
                md = rmarkdown::md_document(variant = "gfm"))
  out_dir <- normalizePath(dirname(file), mustWork = TRUE)
  out <- rmarkdown::render(src, output_format = fmt, output_file = basename(file),
                           output_dir = out_dir, intermediates_dir = dir,
                           envir = env, quiet = quiet)
  invisible(out)
}

#' The R Markdown source of a report, with the tables it shows.
#' @noRd
.report_rmd <- function(objs, title, alpha, labels, digits, figures, software) {
  n <- length(objs)
  nm <- names(objs) %||% rep("", n)
  caption <- ifelse(nzchar(nm), nm, vapply(objs, .report_caption, ""))
  has_tests <- vapply(objs, function(o)
    !inherits(o, c("writR_desc", "writR_report")) || !is.null(attr(o, "tests")), NA)

  # The methods use the labels too: those given here, on top of the option.
  if (length(labels)) {
    old <- options(writR.labels = c(getOption("writR.labels"), labels))
    on.exit(options(old), add = TRUE)
  }
  methods <- if (any(has_tests))
    methods_text(unname(objs[has_tests]), software = software) else NULL
  results <- vapply(objs[has_tests], function(o)
    paste(results_text(o, alpha = alpha, labels = labels, digits = digits),
          collapse = " "), "")

  tables <- lapply(objs, .report_table_of)
  plots <- figures & vapply(objs, function(o)
    inherits(o, c("writR", "writR_aov", "writR_reg", "writR_models", "writR_corr",
                    "writR_desc")), NA)

  esc <- function(s) gsub("\"", "\\\\\"", s)
  lines <- c("---", sprintf("title: \"%s\"", esc(title)), "---", "",
             "```{r setup, include = FALSE}",
             "knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE,",
             "                      fig.width = 7, fig.height = 4.5, dpi = 300)",
             "```", "")
  if (!is.null(methods)) lines <- c(lines, .tr("## Methods", "## M\u00e9todo"), "", methods$text, "")
  if (length(results)) lines <- c(lines, .tr("## Results", "## Resultados"), "", results, "")
  k <- 0L
  for (i in seq_len(n)) {
    k <- k + 1L
    lines <- c(lines, sprintf(.tr("**Table %d.** %s", "**Tabla %d.** %s"), k, caption[i]), "",
               sprintf("```{r table-%d, results = \"asis\"}", i),
               sprintf("knitr::kable(.tables[[%d]], row.names = FALSE)", i), "```", "")
  }
  f <- 0L
  for (i in which(plots)) {
    f <- f + 1L
    lines <- c(lines,
               sprintf(.tr("```{r figure-%d, fig.cap = \"Figure %d. %s\"}",
                           "```{r figure-%d, fig.cap = \"Figura %d. %s\"}"), i, f, esc(caption[i])),
               sprintf("plot(.objs[[%d]])", i), "```", "")
  }
  if (!is.null(methods) && length(methods$references))
    lines <- c(lines, .tr("## References", "## Referencias"), "", paste0(methods$references, "\n"))
  list(text = lines, tables = tables)
}

#' What an analysis is about, for its caption.
#' @noRd
.report_caption <- function(o) {
  if (inherits(o, "writR")) return(.cap(.effect_label(o)))
  if (inherits(o, "writR_aov")) return(sprintf(.tr("ANOVA for %s", "ANOVA de %s"), .lab_name(o$y[1L], NULL)))
  if (inherits(o, "writR_reg"))
    return(sprintf(.tr("%s of %s", "%s de %s"), .reg_title(o), .lab_name(o$y[1L], NULL)))
  if (inherits(o, "writR_models"))
    return(sprintf(.tr("Comparison of models of %s", "Comparaci\u00f3n de modelos de %s"), .lab_name(o$y[1L], NULL)))
  if (inherits(o, c("writR_pairwise", "writR_pairs"))) return(.tr("Pairwise comparisons", "Comparaciones por pares"))
  if (inherits(o, "writR_corr")) return(.tr("Correlations", "Correlaciones"))
  if (inherits(o, "writR_many")) return(.tr("Tests by variable", "Pruebas por variable"))
  if (inherits(o, "writR_desc")) return(.tr("Descriptive statistics", "Estad\u00edsticos descriptivos"))
  .tr("Summary of the sample", "Resumen de la muestra")
}

#' The table shown for an analysis.
#' @noRd
.report_table_of <- function(o) {
  if (inherits(o, "writR_report")) return(as.data.frame(unclass(o), check.names = FALSE,
                                                         stringsAsFactors = FALSE))
  if (inherits(o, "writR_desc")) {
    d <- data.frame(Variable = .lab_name(o$variable, NULL), Level = ifelse(is.na(o$level), "", o$level),
                    Group = o$group, n = o$n, Summary = o$text,
                    check.names = FALSE, stringsAsFactors = FALSE)
    if (is.null(attr(o, "info")$by)) d$Group <- NULL
    if (all(d$Level == "")) d$Level <- NULL
    if (.in_es()) names(d) <- sub("^Group$", "Grupo", sub("^Summary$", "Resumen", .header(names(d))))
    return(d)
  }
  as.data.frame(unclass(report_table(o)), check.names = FALSE,
                stringsAsFactors = FALSE)
}
