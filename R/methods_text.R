#' A methods paragraph for a result
#'
#' Writes what was done, and why, as a paragraph for the methods section of a
#' paper: the assumption checks and their outcome, the test that was chosen,
#' the effect size and the software, with the references to cite (each with
#' its DOI when it has one). Variables are named by their labels when
#' labels are set with `options(writR.labels = ...)` (see [var_labels()]).
#'
#' @param x Any result of writR: a test ([one_sample()], [two_sample()],
#'   [k_sample()], [rm_anova()], [aov_r()], [equivalence_test()],
#'   [contingency()], [autest()]), a correlation ([corr_test()],
#'   [corr_matrix()]), post hoc comparisons ([pairwise_test()],
#'   [pairs_two_sample()], [aov_pairs()]), a model ([linear_reg()],
#'   [mixed_reg()], [nonlinear_reg()], [compare_models()]), [test_many()] or
#'   [table_one()], or a list of them for one paragraph with every reference.
#' @param software `TRUE` (default) adds a sentence on the R and writR
#'   versions.
#' @param lang Language of the text: `"en"` (English, the default) or `"es"`
#'   (Spanish). Defaults to the option `writR.lang`, so
#'   `options(writR.lang = "es")` sets it once for every call; see
#'   [writR-lang].
#' @param ... Not used; unknown arguments give a warning.
#'
#' @returns A list of class `writR_methods` with `text` (the paragraph) and
#'   `references` (a character vector, one reference per element). It prints
#'   both.
#'
#' @seealso [results_text()] for the results section, [write_report()] for
#'   the whole report, [summary()][writR-result].
#'
#' @examples
#' res <- two_sample(ToothGrowth, supp, len)
#' methods_text(res)
#'
#' methods_text(k_sample(stroop, time, score, rowid = subject, paired = TRUE))
#' @export
methods_text <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  UseMethod("methods_text")
}

#' @rdname methods_text
#' @export
methods_text.default <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  if (inherits(x, "writR_desc")) stop("A descriptive table has no tests to write about: use table_one() for groups with their tests.", call. = FALSE)
  stop("`x` must be a writR result.", call. = FALSE)
}

#' @rdname methods_text
#' @export
methods_text.writR <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "methods_text")
  .use_lang(lang)
  .check_flag(software, "software")
  m <- .methods_writR(x)
  .finish_methods(m$s, m$keys, software)
}

#' The sentences and reference keys of one result. With `merged = TRUE` the
#' assumption checks are left to a shared sentence (see methods_text.list),
#' and the test sentence ends with the reason for the choice.
#' @noRd
.methods_writR <- function(x, merged = FALSE) {
  info <- attr(x, "info") %||% list()
  checks <- attr(x, "assumptions")
  s <- character()
  keys <- character()
  auto <- identical(info$selection, "auto") && length(checks) && nrow(checks)

  if (auto && !merged) {
    s <- c(s, .checks_sentence(checks, info))
    keys <- c(keys, .check_keys(checks))
  }
  if (identical(info$kind, "equivalence")) {
    s <- c(s, .equivalence_sentence(x, info), .missing_sentence(info$removed))
    return(list(s = s, keys = c(keys, "schuirmann", "lakens")))
  }
  if (auto && merged) {
    ts <- .test_sentence(x, utils::modifyList(info, list(selection = "user")))
    why <- .check_reason(checks, info)
    if (nzchar(why)) ts <- sub("\\.( |$)", paste0(", ", why, ".\\1"), ts)
    s <- c(s, ts, .missing_sentence(info$removed))
  } else s <- c(s, .test_sentence(x, info), .missing_sentence(info$removed))
  if (identical(info$selection, "consistent"))
    s <- c(s, .tr(paste("A rank-based test was used, although its own checks did not call for it,",
                        "so that every numeric variable was compared with the same family of tests."),
                  paste("Se us\u00f3 una prueba basada en rangos, aunque sus propias comprobaciones no",
                        "lo requer\u00edan, para comparar todas las variables num\u00e9ricas con la misma",
                        "familia de pruebas.")))
  keys <- c(keys, .method_keys(x$method, info))
  if (!is.null(info$correction) && !is.na(info$mauchly["p.value"])) {
    s <- c(s, .correction_sentence(info$correction, info$sphericity %||% "auto"))
    keys <- c(keys, "mauchly", switch(info$correction, GG = "gg", HF = "hf", NULL))
  }
  if (!is.na(x$effectsize)) {
    s <- c(s, sprintf(.tr("The effect size was %s%s.", "El tama\u00f1o del efecto fue %s%s."),
                      .es_phrase(x$effectsize),
                      if (!is.na(x$conf.low))
                        sprintf(.tr(", with its %s%% confidence interval",
                                    ", con su intervalo de confianza del %s%%"),
                                format(100 * x$conf.level)) else ""))
    keys <- c(keys, .es_keys(x$effectsize))
  }
  list(s = s, keys = keys)
}

#' Why the assumption checks led away from the parametric test, as a clause
#' ("because normality was rejected in at least one group"), or "".
#' @noRd
.check_reason <- function(checks, info) {
  nm <- checks[check == "normality"]
  if (nrow(nm) && !all(nm$met)) {
    if (.in_es())
      return(sprintf("porque se rechaz\u00f3 la normalidad %s",
                     if (identical(info$kind, "corr")) "de al menos una variable"
                     else if (grepl("^difference", nm$group[1L])) "de las diferencias pareadas"
                     else if (nrow(nm) == 1L) "de los datos" else "en al menos un grupo"))
    return(sprintf("because normality was rejected %s",
                   if (identical(info$kind, "corr")) "for at least one variable"
                   else if (grepl("^difference", nm$group[1L])) "for the paired differences"
                   else if (nrow(nm) == 1L) "for the data" else "in at least one group"))
  }
  vr <- checks[check == "variance"]
  if (nrow(vr) && !all(vr$met))
    return(.tr("because the variances differed", "porque las varianzas difer\u00edan"))
  ex <- checks[check == "expected counts"]
  if (nrow(ex) && !all(ex$met))
    return(.tr("because some expected counts were below 5",
               "porque algunas frecuencias esperadas eran menores que 5"))
  ""
}

#' The shared sentence on the checks behind every automatic choice of a list.
#' @noRd
.merged_checks_sentence <- function(checks) {
  if (.in_es()) {
    parts <- .check_parts_es(checks)
    return(sprintf(paste("Antes de cada prueba se %s %s (alfa = .05), y la prueba se eligi\u00f3",
                         "a partir de estas comprobaciones."),
                   if (attr(parts, "plural")) "evaluaron" else "evalu\u00f3", .and(parts)))
  }
  parts <- c(if (any(checks$check == "normality")) "normality with the Shapiro-Wilk test",
             if (any(grepl("Levene", checks$test)))
               "homogeneity of variances with Levene's test centred on the median",
             if (any(checks$check == "sphericity")) "sphericity with Mauchly's test",
             if (any(checks$check == "expected counts")) "expected cell counts")
  plural <- length(parts) > 1L || identical(parts, "expected cell counts")
  sprintf(paste("Before each test, %s %s checked (alpha = .05), and the test was chosen",
                "from these checks."), .and(parts), if (plural) "were" else "was")
}

#' The checks that were run, in Spanish, with whether the verb goes in the
#' plural ("se evaluaron").
#' @noRd
.check_parts_es <- function(checks) {
  parts <- c(if (any(checks$check == "normality")) "la normalidad con la prueba de Shapiro-Wilk",
             if (any(grepl("Levene", checks$test)))
               "la homogeneidad de varianzas con la prueba de Levene centrada en la mediana",
             if (any(checks$check == "sphericity")) "la esfericidad con la prueba de Mauchly",
             if (any(checks$check == "expected counts")) "las frecuencias esperadas de cada celda")
  structure(parts, plural = length(parts) > 1L ||
              identical(parts, "las frecuencias esperadas de cada celda"))
}

#' @rdname methods_text
#' @export
methods_text.writR_aov <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "methods_text")
  .use_lang(lang)
  .check_flag(software, "software")
  info <- attr(x, "info")
  es <- .in_es()
  fac <- function(v, en, es_word) {
    k <- length(v) > 1L
    if (es) sprintf("%s %s %s", if (k) "los factores" else "el factor", es_word, .and(.lab_name(v, NULL)))
    else sprintf("%s factor%s %s", en, if (k) "s" else "", .and(.lab_name(v, NULL)))
  }
  design <- c(if (length(info$between))
                fac(info$between, "between-subject", if (length(info$between) > 1L) "entre sujetos" else "entre sujetos"),
              if (length(info$within))
                fac(info$within, "within-subject", "intrasujeto"))
  s <- sprintf(.tr("The response %s was analysed with an analysis of variance (ANOVA) with type %s sums of squares and %s.",
                   "La respuesta %s se analiz\u00f3 con un an\u00e1lisis de varianza (ANOVA) con sumas de cuadrados de tipo %s y %s."),
               .lab_name(x$y[1L], NULL), info$ss_type, .and(design))
  s <- c(s, .missing_sentence(info$removed))
  keys <- "afex"
  if (length(info$within) && !isFALSE(info$sphericity_tested)) {
    s <- c(s, .correction_sentence(info$correction, info$sphericity %||% "auto"))
    keys <- c(keys, "mauchly", switch(info$correction, GG = "gg", HF = "hf", NULL))
  }
  s <- c(s, sprintf(.tr("Effect sizes were %s, with %s%% confidence intervals.",
                        "Los tama\u00f1os del efecto fueron %s, con intervalos de confianza del %s%%."),
                    .es_phrase(x$effectsize[1L]), format(100 * x$conf.level[1L])))
  .finish_methods(s, c(keys, .es_keys(x$effectsize[1L])), software)
}

#' @rdname methods_text
#' @export
methods_text.writR_pairwise <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "methods_text")
  .use_lang(lang)
  m <- x$method[1L]
  adj <- x$p.adjust.method[1L]
  info <- attr(x, "info")
  if (identical(info$kind, "aov_pairs")) {
    s <- sprintf(.tr(paste("Every pair of levels of %s%s was compared on the estimated marginal",
                           "means of the ANOVA model, with t tests on the model's error term and",
                           "p values adjusted by the %s method%s."),
                     paste("Cada par de niveles de %s%s se compar\u00f3 sobre las medias marginales",
                           "estimadas del modelo de ANOVA, con pruebas t sobre el t\u00e9rmino de error del",
                           "modelo y valores p ajustados por el m\u00e9todo de %s%s.")),
                 .and(.lab_name(info$term, NULL)),
                 if (length(info$by_vars)) sprintf(.tr(" within each level of %s", " dentro de cada nivel de %s"),
                                                   .and(.lab_name(info$by_vars, NULL))) else "",
                 .adj_name(adj),
                 if (length(info$by_vars)) .tr(" in each set of comparisons", " en cada conjunto de comparaciones") else "")
    return(.finish_methods(s, c("searle1980", "emmeans", if (adj == "holm") "holm"), software))
  }
  s <- sprintf(.tr("Pairwise comparisons used %s%s.", "Las comparaciones por pares usaron %s%s."),
               .method_phrase(m),
               if (grepl("^none", adj))
                 .tr(", whose p values already account for the number of comparisons",
                     ", cuyos valores p ya consideran el n\u00famero de comparaciones")
               else sprintf(.tr(", with p values adjusted by the %s method",
                                ", con valores p ajustados por el m\u00e9todo de %s"), .adj_name(adj)))
  s <- c(s, .missing_sentence(info$removed))
  keys <- c(.method_keys(m, list()), if (adj == "holm") "holm")
  .finish_methods(s, keys, software)
}

#' @rdname methods_text
#' @export
methods_text.writR_pairs <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "methods_text")
  .use_lang(lang)
  adj <- x$p.adjust.method[1L]
  s <- c(sprintf(.tr("Every pair of levels was compared with %s, with p values adjusted by the %s method.",
                     "Cada par de niveles se compar\u00f3 con %s, con valores p ajustados por el m\u00e9todo de %s."),
                 .method_phrase(x$method[1L]), .adj_name(adj)),
         sprintf(.tr("The effect size was %s.", "El tama\u00f1o del efecto fue %s."),
                 .es_phrase(x$effectsize[1L])),
         .missing_sentence(attr(x, "info")$removed))
  keys <- c(.method_keys(x$method[1L], list()), .es_keys(x$effectsize[1L]),
            if (adj == "holm") "holm")
  .finish_methods(s, keys, software)
}

#' @rdname methods_text
#' @export
methods_text.writR_corr <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "methods_text")
  .use_lang(lang)
  .check_flag(software, "software")
  info <- attr(x, "info")
  checks <- attr(x, "assumptions")
  s <- character()
  keys <- character()
  if (identical(info$selection, "auto") && nrow(checks)) {
    s <- c(s, if (.in_es())
      sprintf("La normalidad de cada variable se evalu\u00f3 con la prueba de Shapiro-Wilk (%s).",
              if (all(checks$met)) "no se rechaz\u00f3" else "se rechaz\u00f3 en al menos una")
      else sprintf("Normality of each variable was checked with the Shapiro-Wilk test (%s).",
                   if (all(checks$met)) "not rejected" else "rejected for at least one"))
    keys <- c(keys, "shapiro")
  }
  adj <- x$p.adjust.method[1L]
  s <- c(s, if (.in_es())
    sprintf(paste("%sas asociaciones entre cada par de %s se estimaron con %s, usando todos los",
                  "pares completos, con valores p ajustados por el m\u00e9todo de %s."),
            if (identical(info$selection, "auto")) "Por lo tanto, l" else "L",
            .and(.lab_name(info$vars, NULL)), .es_phrase(x$effectsize[1L]), .adj_name(adj))
    else sprintf(paste("%sssociations between every pair of %s were estimated with %s,",
                       "using all complete pairs, with p values adjusted by the %s method."),
                 if (identical(info$selection, "auto")) "Therefore, a" else "A",
                 .and(.lab_name(info$vars, NULL)), .es_phrase(x$effectsize[1L]), .adj_name(adj)))
  keys <- c(keys, .method_keys(x$method[1L], info), if (adj == "holm") "holm")
  .finish_methods(s, keys, software)
}

#' @rdname methods_text
#' @export
methods_text.writR_many <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "methods_text")
  .use_lang(lang)
  .check_flag(software, "software")
  .check_many(x)
  results <- attr(x, "results")[x$variable]
  info <- attr(x, "info")
  rinfo <- lapply(results, attr, "info")
  sel <- vapply(rinfo, function(i) i$selection %||% "user", "")
  categorical <- vapply(rinfo, function(i) identical(i$kind, "contingency"), NA)
  # Tests chosen from the checks, including those that follow one family
  # (consistent = TRUE).
  chosen <- sel %in% c("auto", "consistent")
  checks <- data.table::rbindlist(lapply(results[chosen], attr, "assumptions"))
  s <- character()
  keys <- character()
  cons <- info$consistent
  es <- .in_es()
  if (any(chosen) && nrow(checks)) {
    tests <- if (es) .check_parts_es(checks) else c(if (any(checks$check == "normality")) "normality with the Shapiro-Wilk test",
               if (any(grepl("Levene", checks$test))) "homogeneity of variances with Levene's test (median-centred)",
               if (any(checks$check == "sphericity")) "sphericity with Mauchly's test",
               if (any(checks$check == "expected counts")) "expected cell counts")
    who <- if (all(chosen)) .tr("each variable", "cada variable")
           else if (all(categorical[chosen])) .tr("each categorical variable", "cada variable categ\u00f3rica")
           else if (!any(categorical[chosen])) .tr("each numeric variable", "cada variable num\u00e9rica")
           else .and(.lab_name(names(results)[chosen], NULL))
    plural <- if (es) attr(tests, "plural")
              else length(tests) > 1L || identical(tests, "expected cell counts")
    checked <- if (es) sprintf("Para %s se %s %s (alfa = .05)", who,
                               if (plural) "evaluaron" else "evalu\u00f3", .and(tests))
               else sprintf("For %s, %s %s checked (alpha = .05)", who, .and(tests),
                            if (plural) "were" else "was")
    if (is.null(cons)) {
      s <- c(s, paste0(checked, .tr(", and the test was chosen from these checks.",
                                    ", y la prueba se eligi\u00f3 a partir de estas comprobaciones.")))
    } else {
      s <- c(s, paste0(checked, "."),
             if (cons$type == "np")
               sprintf(.tr(paste("Because the checks led away from the parametric test for %s,",
                                 "rank-based tests were used for all numeric variables, so that",
                                 "every one was described and compared in the same way."),
                           paste("Como las comprobaciones descartaron la prueba param\u00e9trica para %s,",
                                 "se usaron pruebas basadas en rangos para todas las variables",
                                 "num\u00e9ricas, de modo que todas se describieran y compararan de la",
                                 "misma forma.")),
                       .and(.lab_name(cons$failed, NULL)))
             else .tr("As normality was not rejected for any numeric variable, parametric tests were used for all of them.",
                      "Como no se rechaz\u00f3 la normalidad de ninguna variable num\u00e9rica, se usaron pruebas param\u00e9tricas para todas ellas."),
             if (any(categorical[chosen]))
               .tr("For the categorical variables, the test was chosen from the expected counts.",
                   "Para las variables categ\u00f3ricas, la prueba se eligi\u00f3 a partir de las frecuencias esperadas."))
    }
    keys <- c(keys, if (any(checks$check == "normality")) "shapiro",
              if (any(grepl("Levene", checks$test))) "brown_forsythe",
              if (any(checks$check == "sphericity")) "mauchly",
              if (any(checks$check == "expected counts")) "cochran")
  }
  set <- sel == "user" & !categorical
  if (any(set)) {
    fam <- unique(vapply(rinfo[set], function(i) i$type %||% "p", ""))
    fams <- .and(vapply(fam, .family_phrase, ""))
    whom <- if (all(set | categorical)) .tr("all numeric variables", "todas las variables num\u00e9ricas")
            else .and(.lab_name(names(results)[set], NULL))
    s <- c(s, if (es)
      sprintf("Se usaron %s para %s, seg\u00fan se fij\u00f3 antes del an\u00e1lisis y no a partir de comprobaciones de supuestos.",
              fams, whom)
      else sprintf("%s were used for %s, as set before the analysis rather than chosen from assumption checks.",
                   .cap(fams), whom))
  }
  s <- c(s, .many_sentence(x), .many_missing_sentence(rinfo), .dropped_sentences(info))
  adj <- x$p.adjust.method[1L]
  if (adj != "none")
    s <- c(s, sprintf(.tr("P values were adjusted across variables by the %s method.",
                          "Los valores p se ajustaron entre variables por el m\u00e9todo de %s."),
                      .adj_name(adj)))
  esn <- unique(stats::na.omit(x$effectsize))
  if (length(esn))
    s <- c(s, sprintf(.tr("Effect sizes were %s, with %s%% confidence intervals.",
                          "Los tama\u00f1os del efecto fueron %s, con intervalos de confianza del %s%%."),
                      .and(vapply(esn, .es_phrase, "")), format(100 * x$conf.level[1L])))
  keys <- c(keys, unlist(lapply(x$method, .method_keys, info = list())),
            unlist(lapply(esn, .es_keys)), if (adj == "holm") "holm")
  .finish_methods(s, keys, software)
}

#' A family of tests, in the plural, for a methods sentence.
#' @noRd
.family_phrase <- function(type) {
  if (.in_es())
    return(switch(type, p = "pruebas param\u00e9tricas", np = "pruebas basadas en rangos",
                  r = "pruebas robustas sobre medias recortadas", "las pruebas"))
  switch(type, p = "parametric tests", np = "rank-based tests",
         r = "robust tests on trimmed means", "the tests")
}

#' @rdname methods_text
#' @export
methods_text.list <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  .check_dots(..., .fn = "methods_text")
  .use_lang(lang)
  .check_flag(software, "software")
  if (!length(x)) stop("The list is empty.", call. = FALSE)
  # Results whose test was chosen from the checks share one sentence on the
  # checks; each says why its test was chosen.
  auto <- vapply(x, function(r) inherits(r, "writR") &&
                   identical(attr(r, "info")$selection, "auto") &&
                   NROW(attr(r, "assumptions")) > 0L, NA)
  merged <- if (sum(auto) > 1L) which(auto) else integer()
  head <- character()
  keys <- character()
  if (length(merged)) {
    checks <- data.table::rbindlist(lapply(x[merged], attr, "assumptions"))
    head <- .merged_checks_sentence(checks)
    keys <- c(if (any(checks$check == "normality")) "shapiro",
              if (any(grepl("Levene", checks$test))) "brown_forsythe",
              if (any(checks$check == "sphericity")) "mauchly",
              if (any(checks$check == "expected counts")) "cochran")
  }
  split_sentences <- function(txt)
    trimws(regmatches(txt, gregexpr("[^.!?]+(?:\\.(?=\\d)[^.!?]*)*[.!?]", txt, perl = TRUE))[[1L]])
  body <- character()
  refs <- character()
  for (i in seq_along(x)) {
    if (i %in% merged) {
      m <- .methods_writR(x[[i]], merged = TRUE)
      body <- c(body, m$s)
      keys <- c(keys, m$keys)
    } else {
      m <- methods_text(x[[i]], software = FALSE)
      body <- c(body, split_sentences(m$text))
      refs <- c(refs, m$references)
    }
  }
  # Sentences that several analyses share (the same effect size) are written
  # once.
  out <- .finish_methods(unique(c(head, body)), keys, software)
  out$references <- sort(unique(c(refs, out$references)))
  out
}

#' @rdname methods_text
#' @export
methods_text.writR_report <- function(x, software = TRUE, lang = getOption("writR.lang", "en"), ...) {
  .use_lang(lang)
  tests <- attr(x, "tests")
  if (is.null(tests))
    stop("This table has no tests attached; call methods_text() on the result itself.",
         call. = FALSE)
  methods_text(tests, software = software, lang = lang, ...)
}

#' @export
print.writR_methods <- function(x, ...) {
  cat(strwrap(x$text), sep = "\n")
  if (length(x$references)) {
    cat("\nReferences\n")
    cat(paste0("- ", x$references), sep = "\n")
  }
  invisible(x)
}

#' A method name as it reads inside a sentence: "the" before it and common
#' words in lower case ("the paired t-test", "the Welch Two Sample t-test").
#' @noRd
.method_phrase <- function(m) {
  if (.in_es()) return(.method_es(m) %||% m)
  m <- gsub("\\b(One|Two) Sample\\b", "\\L\\1-sample", m, perl = TRUE)
  m <- sub("(.) Chi-squared", "\\1 chi-squared", m)
  first <- sub(" .*", "", m)
  if (first %in% c("One", "Paired", "Repeated", "Heteroscedastic", "Pooled-SD", "Trimmed",
                   "Chi-squared"))
    m <- paste0(tolower(substr(m, 1L, 1L)), substring(m, 2L))
  if (m %in% c("Games-Howell")) m <- paste(m, "test")
  if (grepl("correlation", m)) {
    m <- sub(" \\((exact|normal approximation)\\)$", "", m)
    return(if (grepl("^Percentage", m)) paste("the", tolower(m), "test")
           else paste(m, "test"))
  }
  # A name in the possessive needs no article: "Dunn's test", not "the Dunn's test".
  if (grepl("^[A-Z][A-Za-z-]*'s ", m)) return(m)
  paste("the", m)
}

#' Join words with commas and "and".
#' @noRd
.and <- function(v) {
  if (.in_es()) return(.y(v))
  if (length(v) <= 1L) return(paste(v, collapse = ""))
  paste(paste(v[-length(v)], collapse = ", "), "and", v[length(v)])
}

#' A unit of the rows left out, in Spanish: singular (with its article) and
#' plural.
#' @noRd
.unit_es <- function(unit) {
  switch(sub("s$", "", unit),
         row = c("una fila", "las filas"),
         subject = c("un sujeto", "los sujetos"),
         observation = c("una observaci\u00f3n", "las observaciones"),
         pair = c("un par", "los pares"),
         c(paste("un", sub("s$", "", unit)), unit))
}

#' Plain name of a p-value adjustment.
#' @noRd
.adj_name <- function(adj) {
  switch(adj, holm = "Holm", hochberg = "Hochberg", hommel = "Hommel",
         bonferroni = "Bonferroni", BH = "Benjamini-Hochberg", fdr = "Benjamini-Hochberg",
         BY = "Benjamini-Yekutieli", none = "no", adj)
}

#' Sentence on the assumption checks.
#' @noRd
.checks_sentence <- function(checks, info) {
  if (.in_es()) return(.checks_sentence_es(checks, info))
  out <- character()
  nm <- checks[check == "normality"]
  if (nrow(nm)) {
    ok <- all(nm$met)
    what <- if (identical(info$kind, "corr")) "each variable"
            else if (grepl("^difference", nm$group[1L])) "the paired differences"
            else if (nrow(nm) == 1L) "the data" else "each group"
    out <- c(out, sprintf("Normality of %s was checked with the Shapiro-Wilk test (%s).",
                          what, if (ok) "not rejected"
                          else if (nrow(nm) == 1L) "rejected"
                          else if (identical(info$kind, "corr")) "rejected for at least one variable"
                          else "rejected in at least one group"))
  }
  vr <- checks[check == "variance"]
  if (nrow(vr) && all(nm$met))
    out <- c(out, sprintf("Homogeneity of variances was checked with %s (%s).",
                          sub(" \\((.*)\\)$", " \\1", vr$test[1L]),
                          if (vr$met[1L]) "not rejected" else "rejected"))
  sp <- checks[check == "sphericity"]
  if (nrow(sp) && all(nm$met) && is.null(info$correction))
    out <- c(out, sprintf("Sphericity was checked with Mauchly's test (%s).",
                          if (sp$met[1L]) "not rejected" else "rejected"))
  ex <- checks[check == "expected counts"]
  if (nrow(ex))
    out <- c(out, sprintf("Expected counts were %s 5 in every cell.",
                          if (ex$met[1L]) "at least" else "not all at least"))
  out <- c(out, "Assumptions were judged at alpha = .05.")
  out
}

#' .checks_sentence() in Spanish.
#' @noRd
.checks_sentence_es <- function(checks, info) {
  out <- character()
  nm <- checks[check == "normality"]
  if (nrow(nm)) {
    ok <- all(nm$met)
    what <- if (identical(info$kind, "corr")) "cada variable"
            else if (grepl("^difference", nm$group[1L])) "las diferencias pareadas"
            else if (nrow(nm) == 1L) "los datos" else "cada grupo"
    out <- c(out, sprintf("La normalidad de %s se evalu\u00f3 con la prueba de Shapiro-Wilk (%s).",
                          what, if (ok) "no se rechaz\u00f3"
                          else if (nrow(nm) == 1L) "se rechaz\u00f3"
                          else if (identical(info$kind, "corr")) "se rechaz\u00f3 en al menos una variable"
                          else "se rechaz\u00f3 en al menos un grupo"))
  }
  vr <- checks[check == "variance"]
  if (nrow(vr) && all(nm$met))
    out <- c(out, sprintf("La homogeneidad de varianzas se evalu\u00f3 con la prueba de Levene centrada en la mediana (%s).",
                          if (vr$met[1L]) "no se rechaz\u00f3" else "se rechaz\u00f3"))
  sp <- checks[check == "sphericity"]
  if (nrow(sp) && all(nm$met) && is.null(info$correction))
    out <- c(out, sprintf("La esfericidad se evalu\u00f3 con la prueba de Mauchly (%s).",
                          if (sp$met[1L]) "no se rechaz\u00f3" else "se rechaz\u00f3"))
  ex <- checks[check == "expected counts"]
  if (nrow(ex))
    out <- c(out, sprintf("Las frecuencias esperadas %s al menos 5 en todas las celdas.",
                          if (ex$met[1L]) "fueron" else "no fueron"))
  c(out, "Los supuestos se evaluaron con alfa = .05.")
}

#' Sentence on the sphericity correction of a repeated-measures ANOVA.
#' @noRd
.correction_sentence <- function(correction, requested = "auto") {
  if (.in_es()) {
    gg <- "los grados de libertad se corrigieron con el \u00e9psilon de Greenhouse-Geisser."
    hf <- "los grados de libertad se corrigieron con el \u00e9psilon de Huynh-Feldt."
    if (!identical(requested, "auto"))
      return(switch(correction, none = "No se aplic\u00f3 correcci\u00f3n de esfericidad.",
                    GG = paste0("L", substring(gg, 2L)), HF = paste0("L", substring(hf, 2L))))
    return(switch(correction,
      none = "La esfericidad se evalu\u00f3 con la prueba de Mauchly y no fue necesaria una correcci\u00f3n.",
      GG = paste("Como la prueba de Mauchly mostr\u00f3 una violaci\u00f3n de la esfericidad,", gg),
      HF = paste("Como la prueba de Mauchly mostr\u00f3 una violaci\u00f3n de la esfericidad,", hf)))
  }
  if (!identical(requested, "auto"))
    return(switch(correction,
      none = "No sphericity correction was applied.",
      GG = "Degrees of freedom were corrected with the Greenhouse-Geisser epsilon.",
      HF = "Degrees of freedom were corrected with the Huynh-Feldt epsilon."))
  switch(correction,
    none = "Sphericity was checked with Mauchly's test and no correction was needed.",
    GG = paste("Because Mauchly's test showed a violation of sphericity, degrees of freedom",
               "were corrected with the Greenhouse-Geisser epsilon."),
    HF = paste("Because Mauchly's test showed a violation of sphericity, degrees of freedom",
               "were corrected with the Huynh-Feldt epsilon."))
}

#' Sentences describing an equivalence test.
#' @noRd
.equivalence_sentence <- function(x, info) {
  if (.in_es()) return(.equivalence_sentence_es(x, info))
  what <- switch(info$design,
                 one = sprintf("the mean of %s and %s", .lab_name(x$y, NULL), format(info$test_value)),
                 paired = sprintf("the paired measurements of %s at %s and %s", .lab_name(x$y, NULL),
                                  info$levels[1L], info$levels[2L]),
                 two = sprintf("%s in the %s groups %s and %s", .lab_name(x$y, NULL), .lab_name(x$x, NULL),
                               info$levels[1L], info$levels[2L]))
  b <- if (info$bounds.type == "d")
    sprintf("standardized bounds of %s and %s standard deviations (%s and %s in raw units)",
            format(info$bounds.input[1L]), format(info$bounds.input[2L]),
            .fmt(info$bounds[1L], 2), .fmt(info$bounds[2L], 2))
  else sprintf("bounds of %s and %s", format(info$bounds[1L]), format(info$bounds[2L]))
  student <- if (grepl("Welch", x$method)) " with Welch's correction"
             else if (grepl("Student", x$method)) " assuming equal variances" else ""
  c(sprintf("Equivalence of %s was tested with two one-sided t-tests (TOST)%s against %s, set before the analysis.",
            what, student, b),
    sprintf("Each one-sided test used alpha = %s, so equivalence was concluded when the %s%% confidence interval of the mean difference lay inside the bounds.",
            .drop_zero(format(info$alpha)), format(100 * x$conf.level)))
}

#' .equivalence_sentence() in Spanish.
#' @noRd
.equivalence_sentence_es <- function(x, info) {
  what <- switch(info$design,
                 one = sprintf("la media de %s y %s", .lab_name(x$y, NULL), format(info$test_value)),
                 paired = sprintf("las mediciones pareadas de %s en %s y %s", .lab_name(x$y, NULL),
                                  info$levels[1L], info$levels[2L]),
                 two = sprintf("%s en los grupos %s y %s de %s", .lab_name(x$y, NULL),
                               info$levels[1L], info$levels[2L], .lab_name(x$x, NULL)))
  b <- if (info$bounds.type == "d")
    sprintf("l\u00edmites estandarizados de %s y %s desviaciones est\u00e1ndar (%s y %s en unidades originales)",
            format(info$bounds.input[1L]), format(info$bounds.input[2L]),
            .fmt(info$bounds[1L], 2), .fmt(info$bounds[2L], 2))
  else sprintf("l\u00edmites de %s y %s", format(info$bounds[1L]), format(info$bounds[2L]))
  student <- if (grepl("Welch", x$method)) " con la correcci\u00f3n de Welch"
             else if (grepl("Student", x$method)) " asumiendo varianzas iguales" else ""
  c(sprintf("La equivalencia de %s se evalu\u00f3 con dos pruebas t unilaterales (TOST)%s frente a %s, fijados antes del an\u00e1lisis.",
            what, student, b),
    sprintf("Cada prueba unilateral us\u00f3 alfa = %s, por lo que se concluy\u00f3 equivalencia cuando el intervalo de confianza del %s%% de la diferencia de medias qued\u00f3 dentro de los l\u00edmites.",
            .drop_zero(format(info$alpha)), format(100 * x$conf.level)))
}

#' Sentence on the test that was run.
#' @noRd
.test_sentence <- function(x, info) {
  if (.in_es()) return(.test_sentence_es(x, info))
  m <- x$method
  why <- if (identical(info$selection, "auto")) "Therefore, " else ""
  xl <- .lab_name(x$x, NULL)
  yl <- .lab_name(x$y, NULL)
  what <- if (!is.na(x$x) && x$x != "") sprintf("The response %s was compared across the levels of %s", yl, xl)
          else sprintf("The mean of %s was compared with %s", yl, format(info$test_value %||% 0))
  if (identical(info$kind, "corr"))
    what <- sprintf("The association between %s and %s was tested", xl, yl)
  if (identical(info$kind, "contingency"))
    what <- if (is.na(x$y)) sprintf("The distribution of %s was tested", xl)
            else sprintf("The association between %s and %s was tested", xl, yl)
  if (!is.null(info$beta)) info$trim <- NULL
  tr <- if (!is.null(info$trim)) sprintf(" (%s%% trimming)", format(100 * info$trim)) else ""
  alt <- if (!is.na(x$alternative) && x$alternative != "two.sided")
    sprintf(", with a one-sided alternative (%s)", x$alternative) else ""
  s <- sprintf("%s%s with %s%s%s.", why,
               if (nzchar(why)) paste0(tolower(substr(what, 1, 1)), substring(what, 2)) else what,
               .method_phrase(m), tr, alt)
  if (isTRUE(info$paired) && !identical(info$kind, "contingency") && is.null(info$test_value))
    s <- paste(s, "Measurements were paired within subjects.")
  s
}

#' .test_sentence() in Spanish.
#' @noRd
.test_sentence_es <- function(x, info) {
  xl <- .lab_name(x$x, NULL)
  yl <- .lab_name(x$y, NULL)
  what <- if (!is.na(x$x) && x$x != "")
    sprintf("la respuesta %s se compar\u00f3 entre los niveles de %s", yl, xl)
  else sprintf("la media de %s se compar\u00f3 con %s", yl, format(info$test_value %||% 0))
  if (identical(info$kind, "corr"))
    what <- sprintf("la asociaci\u00f3n entre %s y %s se evalu\u00f3", xl, yl)
  if (identical(info$kind, "contingency"))
    what <- if (is.na(x$y)) sprintf("la distribuci\u00f3n de %s se evalu\u00f3", xl)
            else sprintf("la asociaci\u00f3n entre %s y %s se evalu\u00f3", xl, yl)
  if (!is.null(info$beta)) info$trim <- NULL
  tr <- if (!is.null(info$trim)) sprintf(" (recorte del %s%%)", format(100 * info$trim)) else ""
  alt <- if (!is.na(x$alternative) && x$alternative != "two.sided")
    sprintf(", con una hip\u00f3tesis alternativa unilateral (%s)", x$alternative) else ""
  s <- sprintf("%s con %s%s%s.",
               if (identical(info$selection, "auto")) paste("Por lo tanto,", what) else .cap(what),
               .method_phrase(x$method), tr, alt)
  if (isTRUE(info$paired) && !identical(info$kind, "contingency") && is.null(info$test_value))
    s <- paste(s, "Las mediciones fueron pareadas dentro de cada sujeto.")
  s
}

#' Plain description of an effect size.
#' @noRd
.es_phrase <- function(name) {
  if (.in_es()) return(.es_phrase_es(name) %||% name)
  n <- tolower(name)
  if (grepl("pearson's r", n)) return("Pearson's r")
  if (grepl("spearman", n)) return("Spearman's rho")
  if (grepl("tau", n)) return("Kendall's tau")
  if (grepl("percentage bend", n)) return("the percentage bend correlation")
  if (grepl("hedges", n)) return("Hedges' g (bias-corrected standardized mean difference)")
  if (grepl("cohen's d", n)) return("Cohen's d")
  if (grepl("akp", n)) return("the robust standardized difference of Algina, Keselman and Penfield (AKP)")
  if (grepl("biserial", n)) return("the rank-biserial correlation")
  if (grepl("omega", n)) return("partial omega squared")
  if (grepl("eta", n)) return("partial eta squared")
  if (grepl("epsilon", n)) return("rank epsilon squared")
  if (grepl("kendall's w", n)) return("Kendall's W")
  if (grepl("explanatory", n)) return("the explanatory measure of effect size (xi)")
  if (grepl("cramer", n)) return("Cramer's V (bias-adjusted)")
  if (grepl("pearson's c", n)) return("Pearson's contingency coefficient C")
  if (grepl("cohen's g", n)) return("Cohen's g")
  if (grepl("odds", n)) return("the conditional maximum-likelihood odds ratio")
  name
}

#' Reference keys of the checks that were run.
#' @noRd
.check_keys <- function(checks) {
  # Only the checks that .checks_sentence() describes: variances and
  # sphericity are mentioned only when normality held.
  normal <- all(checks$met[checks$check == "normality"])
  c(if (any(checks$check == "normality")) "shapiro",
    if (normal && any(grepl("Levene", checks$test))) "brown_forsythe",
    if (normal && any(checks$check == "sphericity")) "mauchly",
    if (any(checks$check == "expected counts")) "cochran")
}

#' Reference keys of a method.
#' @noRd
.method_keys <- function(method, info) {
  m <- tolower(method)
  c(if (grepl("yuen", m)) c("yuen", "wrs2"),
    if (grepl("trimmed mean t-test", m)) "tukey_mclaughlin",
    if (grepl("trimmed", m) && !grepl("yuen", m)) "wrs2",
    if (grepl("welch two sample", m)) "welch1947",
    if (grepl("welch's anova", m)) "welch1951",
    if (grepl("t-test", m) && !grepl("trimmed", m)) "student",
    if (grepl("wilcoxon", m)) "wilcoxon",
    if (grepl("rank sum test with continuity|wilcoxon rank sum", m)) "mann_whitney",
    if (grepl("kruskal", m)) "kruskal",
    if (grepl("friedman", m)) "friedman",
    if (grepl("greenhouse", m)) "gg",
    if (grepl("huynh", m)) "hf",
    if (grepl("games-howell", m)) "games_howell",
    if (grepl("dunn", m)) "dunn",
    if (grepl("durbin", m)) "durbin",
    if (grepl("chi-squared", m)) "pearson",
    if (grepl("mcnemar", m)) "mcnemar",
    if (grepl("fisher's exact", m)) "fisher",
    if (grepl("pearson's product", m)) "pearson1895",
    if (grepl("spearman", m)) c("spearman", "bonett_wright"),
    if (grepl("kendall's rank", m)) c("kendall1938", "bonett_wright"),
    if (grepl("percentage bend", m)) c("wilcox1994", "wrs2"))
}

#' Reference keys of an effect size.
#' @noRd
.es_keys <- function(name) {
  n <- tolower(name)
  c("effectsize",
    if (grepl("hedges", n)) "hedges",
    if (grepl("akp", n)) "akp",
    if (grepl("biserial", n)) "kerby",
    if (grepl("omega|eta", n)) "olejnik",
    if (grepl("kendall's w", n)) "kendall",
    if (grepl("explanatory", n)) "wilcox_tian")
}

#' Assemble text and references.
#' @noRd
.finish_methods <- function(s, keys, software) {
  if (software) {
    s <- c(s, sprintf(.tr("Analyses were run in R (version %s) with the writR package (version %s).",
                          "Los an\u00e1lisis se realizaron en R (versi\u00f3n %s) con el paquete writR (versi\u00f3n %s)."),
                      paste(R.version$major, R.version$minor, sep = "."),
                      utils::packageVersion("writR")))
    keys <- c(keys, "r", "writr")
  }
  keys <- unique(keys[!is.na(keys)])
  refs <- vapply(keys[keys %in% names(.references)], .reference, "", USE.NAMES = FALSE)
  structure(list(text = paste(s, collapse = " "), references = sort(refs)),
            class = "writR_methods")
}

#' One reference; R and writR are cited with the versions that ran the
#' analysis.
#' @noRd
.reference <- function(key) {
  switch(key,
    r = sprintf("R Core Team. (%s). R: A language and environment for statistical computing (Version %s). R Foundation for Statistical Computing. https://www.R-project.org/",
                R.version$year, paste(R.version$major, R.version$minor, sep = ".")),
    writr = {
      year <- format(suppressWarnings(utils::packageDate("writR")), "%Y")
      if (!length(year) || is.na(year)) year <- format(Sys.Date(), "%Y")
      sprintf("Castillo-Aguilar, M. (%s). writR: Inferential statistics and reporting in APA style (R package version %s). https://doi.org/10.5281/zenodo.4603838",
              year, utils::packageVersion("writR"))
    },
    unname(.references[[key]]))
}

#' Reference list used by methods_text().
#' @noRd
.references <- c(
  shapiro = "Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). Biometrika, 52(3-4), 591-611. https://doi.org/10.1093/biomet/52.3-4.591",
  brown_forsythe = "Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. Journal of the American Statistical Association, 69(346), 364-367. https://doi.org/10.1080/01621459.1974.10482955",
  mauchly = "Mauchly, J. W. (1940). Significance test for sphericity of a normal n-variate distribution. The Annals of Mathematical Statistics, 11(2), 204-209. https://doi.org/10.1214/aoms/1177731915",
  cochran = "Cochran, W. G. (1954). Some methods for strengthening the common chi-squared tests. Biometrics, 10(4), 417-451. https://doi.org/10.2307/3001616",
  student = "Student. (1908). The probable error of a mean. Biometrika, 6(1), 1-25. https://doi.org/10.1093/biomet/6.1.1",
  welch1947 = "Welch, B. L. (1947). The generalization of 'Student's' problem when several different population variances are involved. Biometrika, 34(1-2), 28-35. https://doi.org/10.1093/biomet/34.1-2.28",
  welch1951 = "Welch, B. L. (1951). On the comparison of several mean values: An alternative approach. Biometrika, 38(3-4), 330-336. https://doi.org/10.1093/biomet/38.3-4.330",
  wilcoxon = "Wilcoxon, F. (1945). Individual comparisons by ranking methods. Biometrics Bulletin, 1(6), 80-83. https://doi.org/10.2307/3001968",
  mann_whitney = "Mann, H. B., & Whitney, D. R. (1947). On a test of whether one of two random variables is stochastically larger than the other. The Annals of Mathematical Statistics, 18(1), 50-60. https://doi.org/10.1214/aoms/1177730491",
  kruskal = "Kruskal, W. H., & Wallis, W. A. (1952). Use of ranks in one-criterion variance analysis. Journal of the American Statistical Association, 47(260), 583-621. https://doi.org/10.1080/01621459.1952.10483441",
  friedman = "Friedman, M. (1937). The use of ranks to avoid the assumption of normality implicit in the analysis of variance. Journal of the American Statistical Association, 32(200), 675-701. https://doi.org/10.1080/01621459.1937.10503522",
  gg = "Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of profile data. Psychometrika, 24(2), 95-112. https://doi.org/10.1007/BF02289823",
  hf = "Huynh, H., & Feldt, L. S. (1976). Estimation of the Box correction for degrees of freedom from sample data in randomized block and split-plot designs. Journal of Educational Statistics, 1(1), 69-82. https://doi.org/10.3102/10769986001001069",
  yuen = "Yuen, K. K. (1974). The two-sample trimmed t for unequal population variances. Biometrika, 61(1), 165-170. https://doi.org/10.1093/biomet/61.1.165",
  tukey_mclaughlin = "Tukey, J. W., & McLaughlin, D. H. (1963). Less vulnerable confidence and significance procedures for location based on a single sample: Trimming/Winsorization 1. Sankhya A, 25(3), 331-352.",
  wrs2 = "Mair, P., & Wilcox, R. (2020). Robust statistical methods in R using the WRS2 package. Behavior Research Methods, 52, 464-488. https://doi.org/10.3758/s13428-019-01246-w",
  games_howell = "Games, P. A., & Howell, J. F. (1976). Pairwise multiple comparison procedures with unequal n's and/or variances: A Monte Carlo study. Journal of Educational Statistics, 1(2), 113-125. https://doi.org/10.3102/10769986001002113",
  dunn = "Dunn, O. J. (1964). Multiple comparisons using rank sums. Technometrics, 6(3), 241-252. https://doi.org/10.1080/00401706.1964.10490181",
  durbin = "Durbin, J. (1951). Incomplete blocks in ranking experiments. British Journal of Statistical Psychology, 4(2), 85-90. https://doi.org/10.1111/j.2044-8317.1951.tb00299.x",
  bates2015 = "Bates, D., M\u00e4chler, M., Bolker, B., & Walker, S. (2015). Fitting linear mixed-effects models using lme4. Journal of Statistical Software, 67(1), 1-48. https://doi.org/10.18637/jss.v067.i01",
  kuznetsova2017 = "Kuznetsova, A., Brockhoff, P. B., & Christensen, R. H. B. (2017). lmerTest package: Tests in linear mixed effects models. Journal of Statistical Software, 82(13), 1-26. https://doi.org/10.18637/jss.v082.i13",
  satterthwaite1946 = "Satterthwaite, F. E. (1946). An approximate distribution of estimates of variance components. Biometrics Bulletin, 2(6), 110-114. https://doi.org/10.2307/3002019",
  kenward1997 = "Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed effects from restricted maximum likelihood. Biometrics, 53(3), 983-997. https://doi.org/10.2307/2533558",
  halekoh2014 = "Halekoh, U., & H\u00f8jsgaard, S. (2014). A Kenward-Roger approximation and parametric bootstrap methods for tests in linear mixed models: The R package pbkrtest. Journal of Statistical Software, 59(9), 1-32. https://doi.org/10.18637/jss.v059.i09",
  nakagawa2013 = "Nakagawa, S., & Schielzeth, H. (2013). A general and simple method for obtaining R2 from generalized linear mixed-effects models. Methods in Ecology and Evolution, 4(2), 133-142. https://doi.org/10.1111/j.2041-210x.2012.00261.x",
  johnson2014 = "Johnson, P. C. D. (2014). Extension of Nakagawa & Schielzeth's R2GLMM to random slopes models. Methods in Ecology and Evolution, 5(9), 944-946. https://doi.org/10.1111/2041-210X.12225",
  nakagawa2017 = "Nakagawa, S., Johnson, P. C. D., & Schielzeth, H. (2017). The coefficient of determination R2 and intra-class correlation coefficient from generalized linear mixed-effects models revisited and expanded. Journal of the Royal Society Interface, 14(134), 20170213. https://doi.org/10.1098/rsif.2017.0213",
  wilks1938 = "Wilks, S. S. (1938). The large-sample distribution of the likelihood ratio for testing composite hypotheses. The Annals of Mathematical Statistics, 9(1), 60-62. https://doi.org/10.1214/aoms/1177732360",
  pinheiro2000 = "Pinheiro, J. C., & Bates, D. M. (2000). Mixed-effects models in S and S-PLUS. Springer. https://doi.org/10.1007/b98882",
  bates1988 = "Bates, D. M., & Watts, D. G. (1988). Nonlinear regression analysis and its applications. Wiley. https://doi.org/10.1002/9780470316757",
  breusch1979 = "Breusch, T. S., & Pagan, A. R. (1979). A simple test for heteroscedasticity and random coefficient variation. Econometrica, 47(5), 1287-1294. https://doi.org/10.2307/1911963",
  koenker1981 = "Koenker, R. (1981). A note on studentizing a test for heteroscedasticity. Journal of Econometrics, 17(1), 107-112. https://doi.org/10.1016/0304-4076(81)90062-2",
  fox1992 = "Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics. Journal of the American Statistical Association, 87(417), 178-183. https://doi.org/10.1080/01621459.1992.10475190",
  cook1977 = "Cook, R. D. (1977). Detection of influential observation in linear regression. Technometrics, 19(1), 15-18. https://doi.org/10.1080/00401706.1977.10489493",
  long2000 = "Long, J. S., & Ervin, L. H. (2000). Using heteroscedasticity consistent standard errors in the linear regression model. The American Statistician, 54(3), 217-224. https://doi.org/10.1080/00031305.2000.10474549",
  akaike1974 = "Akaike, H. (1974). A new look at the statistical model identification. IEEE Transactions on Automatic Control, 19(6), 716-723. https://doi.org/10.1109/TAC.1974.1100705",
  schwarz1978 = "Schwarz, G. (1978). Estimating the dimension of a model. The Annals of Statistics, 6(2), 461-464. https://doi.org/10.1214/aos/1176344136",
  burnham2002 = "Burnham, K. P., & Anderson, D. R. (2002). Model selection and multimodel inference: A practical information-theoretic approach (2nd ed.). Springer. https://doi.org/10.1007/b97636",
  searle1980 = "Searle, S. R., Speed, F. M., & Milliken, G. A. (1980). Population marginal means in the linear model: An alternative to least squares means. The American Statistician, 34(4), 216-221. https://doi.org/10.1080/00031305.1980.10483031",
  emmeans = "Lenth, R. V. (2024). emmeans: Estimated marginal means, aka least-squares means. R package. https://CRAN.R-project.org/package=emmeans",
  holm = "Holm, S. (1979). A simple sequentially rejective multiple test procedure. Scandinavian Journal of Statistics, 6(2), 65-70.",
  pearson = "Pearson, K. (1900). On the criterion that a given system of deviations from the probable in the case of a correlated system of variables is such that it can be reasonably supposed to have arisen from random sampling. Philosophical Magazine, 50(302), 157-175. https://doi.org/10.1080/14786440009463897",
  mcnemar = "McNemar, Q. (1947). Note on the sampling error of the difference between correlated proportions or percentages. Psychometrika, 12(2), 153-157. https://doi.org/10.1007/BF02295996",
  fisher = "Fisher, R. A. (1922). On the interpretation of chi-squared from contingency tables, and the calculation of P. Journal of the Royal Statistical Society, 85(1), 87-94. https://doi.org/10.2307/2340521",
  effectsize = "Ben-Shachar, M. S., Ludecke, D., & Makowski, D. (2020). effectsize: Estimation of effect size indices and standardized parameters. Journal of Open Source Software, 5(56), 2815. https://doi.org/10.21105/joss.02815",
  hedges = "Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size and related estimators. Journal of Educational Statistics, 6(2), 107-128. https://doi.org/10.3102/10769986006002107",
  akp = "Algina, J., Keselman, H. J., & Penfield, R. D. (2005). An alternative to Cohen's standardized mean difference effect size: A robust parameter and confidence interval in the two independent groups case. Psychological Methods, 10(3), 317-328. https://doi.org/10.1037/1082-989X.10.3.317",
  kerby = "Kerby, D. S. (2014). The simple difference formula: An approach to teaching nonparametric correlation. Comprehensive Psychology, 3, 11.IT.3.1. https://doi.org/10.2466/11.IT.3.1",
  olejnik = "Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared statistics: Measures of effect size for some common research designs. Psychological Methods, 8(4), 434-447. https://doi.org/10.1037/1082-989X.8.4.434",
  kendall = "Kendall, M. G., & Babington Smith, B. (1939). The problem of m rankings. The Annals of Mathematical Statistics, 10(3), 275-287. https://doi.org/10.1214/aoms/1177732186",
  wilcox_tian = "Wilcox, R. R., & Tian, T. S. (2011). Measuring effect size: A robust heteroscedastic approach for two or more groups. Journal of Applied Statistics, 38(7), 1359-1368. https://doi.org/10.1080/02664763.2010.498507",
  pearson1895 = "Pearson, K. (1895). Notes on regression and inheritance in the case of two parents. Proceedings of the Royal Society of London, 58, 240-242. https://doi.org/10.1098/rspl.1895.0041",
  spearman = "Spearman, C. (1904). The proof and measurement of association between two things. The American Journal of Psychology, 15(1), 72-101. https://doi.org/10.2307/1412159",
  kendall1938 = "Kendall, M. G. (1938). A new measure of rank correlation. Biometrika, 30(1-2), 81-93. https://doi.org/10.1093/biomet/30.1-2.81",
  bonett_wright = "Bonett, D. G., & Wright, T. A. (2000). Sample size requirements for estimating Pearson, Kendall and Spearman correlations. Psychometrika, 65(1), 23-28. https://doi.org/10.1007/BF02294183",
  wilcox1994 = "Wilcox, R. R. (1994). The percentage bend correlation coefficient. Psychometrika, 59(4), 601-616. https://doi.org/10.1007/BF02294395",
  schuirmann = "Schuirmann, D. J. (1987). A comparison of the two one-sided tests procedure and the power approach for assessing the equivalence of average bioavailability. Journal of Pharmacokinetics and Biopharmaceutics, 15(6), 657-680. https://doi.org/10.1007/BF01068419",
  lakens = "Lakens, D. (2017). Equivalence tests: A practical primer for t tests, correlations, and meta-analyses. Social Psychological and Personality Science, 8(4), 355-362. https://doi.org/10.1177/1948550617697177",
  afex = "Singmann, H., Bolker, B., Westfall, J., Aust, F., & Ben-Shachar, M. S. (2024). afex: Analysis of factorial experiments. R package. https://CRAN.R-project.org/package=afex",
  r = "R Core Team. (2024). R: A language and environment for statistical computing. R Foundation for Statistical Computing. https://www.R-project.org/",
  writr = "Castillo-Aguilar, M. (2026). writR: Inferential statistics and reporting in APA style. R package version 2.0.0. https://doi.org/10.5281/zenodo.4603838"
)

#' The rows left out of the test of each variable of a test_many() table:
#' "Rows with missing values were left out variable by variable (bmi: 3)."
#' @noRd
.many_missing_sentence <- function(rinfo) {
  n <- vapply(rinfo, function(i) as.integer(i$removed$n %||% 0L), 0L)
  if (!any(n > 0L)) return(character())
  unit <- rinfo[[which(n > 0L)[1L]]]$removed$unit
  counts <- paste(sprintf("%s: %d", .lab_name(names(n)[n > 0L], NULL), n[n > 0L]), collapse = "; ")
  if (.in_es())
    return(sprintf("Se excluyeron %s con valores perdidos en cada variable (%s).",
                   .unit_es(unit)[2L], counts))
  sprintf("%s with missing values were left out variable by variable (%s).", .cap(unit), counts)
}

#' "Rows with missing values were left out of the analysis (n = 3)."
#' @noRd
.missing_sentence <- function(removed) {
  if (is.null(removed) || !isTRUE(removed$n > 0L)) return(character())
  if (.in_es()) {
    unit <- .unit_es(removed$unit)
    if (removed$n == 1L)
      return(sprintf("Se excluy\u00f3 del an\u00e1lisis %s con valores perdidos.", unit[1L]))
    return(sprintf("Se excluyeron del an\u00e1lisis %s con valores perdidos (n = %d).", unit[2L], removed$n))
  }
  if (removed$n == 1L)
    return(sprintf("One %s with missing values was left out of the analysis.",
                   sub("s$", "", removed$unit)))
  sprintf("%s with missing values were left out of the analysis (n = %d).",
          .cap(removed$unit), removed$n)
}
