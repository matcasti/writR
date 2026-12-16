#' Language of the text
#'
#' [results_text()], [methods_text()], [table_one()], [report_table()] and
#' [write_report()] write English (`"en"`, the default) or Spanish (`"es"`).
#' Each takes a `lang` argument, which defaults to the option `writR.lang`,
#' so `options(writR.lang = "es")` once at the top of a script or document
#' sets the language of every sentence and table that follows. The
#' descriptive statistics follow the language too (`M`, `DE`, `Mdn`, `RIC` in
#' Spanish), and so do the confidence intervals (`IC 95%`).
#'
#' Symbols of the statistics (`t`, `F`, `r`, `p`) and the references of
#' [methods_text()] are the same in both languages, as in the Spanish
#' editions of the APA style; numbers keep the decimal point.
#'
#' @name writR-lang
#' @seealso [var_labels()] to name the variables in the words of the paper.
#' @examples
#' res <- two_sample(clinic, arm, sbp_post)
#' results_text(res, lang = "es")
#' methods_text(res, lang = "es")
#'
#' old <- options(writR.lang = "es")
#' table_one(clinic, arm, c(age, sex))
#' options(old)
NULL

#' The language in use: "en" or "es".
#' @noRd
.lang <- function() if (identical(getOption("writR.lang"), "es")) "es" else "en"

#' Whether the text is in Spanish.
#' @noRd
.in_es <- function() .lang() == "es"

#' English or Spanish, by the language in use.
#' @noRd
.tr <- function(en, es) if (.in_es()) es else en

#' Check `lang` and use it until the calling function returns, so that every
#' helper (and every nested call) writes in that language.
#' @noRd
.use_lang <- function(lang, envir = parent.frame()) {
  if (is.null(lang)) lang <- "en"
  if (!is.character(lang) || length(lang) != 1L || is.na(lang))
    stop("`lang` must be \"en\" or \"es\".", call. = FALSE)
  lang <- tolower(lang)
  .check_choice(lang, "lang", c("en", "es"))
  if (!identical(getOption("writR.lang"), lang)) {
    op <- options(writR.lang = lang)
    do.call(on.exit, list(substitute(options(op), list(op = op)), add = TRUE), envir = envir)
  }
  invisible(lang)
}

#' The default of `lang`.
#' @noRd
.default_lang <- function() getOption("writR.lang", "en")

#' Spanish name of a test, with its article ("la prueba t de Welch para dos
#' muestras"), or NULL when there is none.
#' @noRd
.method_es <- function(m) {
  l <- tolower(m)
  corr <- if (grepl("with continuity correction|with yates", l)) " con correcci\u00f3n por continuidad"
          else if (grepl("exact test$", l) && grepl("wilcoxon", l)) " (exacta)" else ""
  if (grepl("tost", l)) {
    design <- if (grepl("one-sample", l)) "para una muestra"
              else if (grepl("paired", l)) "para muestras pareadas"
              else "para dos muestras"
    var <- if (grepl("welch", l)) " (Welch)" else if (grepl("student", l)) " (Student)" else ""
    return(sprintf("la prueba de equivalencia TOST %s%s", design, var))
  }
  if (grepl("^welch two sample t-test", l)) return("la prueba t de Welch para dos muestras")
  if (grepl("^two sample t-test", l)) return("la prueba t de Student para dos muestras")
  if (grepl("^paired t-test", l)) return("la prueba t para muestras pareadas")
  if (grepl("^one sample t-test", l)) return("la prueba t para una muestra")
  if (grepl("one sample trimmed mean", l)) return("la prueba t de medias recortadas para una muestra")
  if (grepl("wilcoxon rank sum", l)) return(paste0("la prueba de suma de rangos de Wilcoxon", corr))
  if (grepl("wilcoxon signed rank", l)) return(paste0("la prueba de rangos con signo de Wilcoxon", corr))
  if (grepl("yuen", l))
    return(sprintf("la prueba de Yuen de medias recortadas para muestras %s",
                   if (grepl("dependent samples", l) && !grepl("independent", l)) "dependientes"
                   else "independientes"))
  if (grepl("^welch's anova", l)) return("el ANOVA de Welch")
  if (grepl("^fisher's anova", l)) return("el ANOVA de Fisher")
  if (grepl("heteroscedastic one-way anova for trimmed", l))
    return("el ANOVA heteroced\u00e1stico de un factor para medias recortadas")
  if (grepl("repeated measures anova for trimmed", l))
    return("el ANOVA de medidas repetidas para medias recortadas")
  if (grepl("repeated measures anova", l))
    return(paste0("el ANOVA de medidas repetidas",
                  if (grepl("greenhouse", l)) " con correcci\u00f3n de Greenhouse-Geisser"
                  else if (grepl("huynh", l)) " con correcci\u00f3n de Huynh-Feldt" else ""))
  if (l == "anova") return("el ANOVA")
  if (grepl("kruskal", l)) return("la prueba de Kruskal-Wallis")
  if (grepl("friedman", l)) return("la prueba de Friedman")
  if (grepl("given probabilities", l)) return("la prueba chi cuadrado de bondad de ajuste")
  if (grepl("mcnemar", l)) return(paste0("la prueba de McNemar", corr))
  if (grepl("chi-squared", l))
    return(paste0("la prueba chi cuadrado de Pearson",
                  if (grepl("yates", l)) " con correcci\u00f3n de Yates" else ""))
  if (grepl("fisher's exact", l)) return("la prueba exacta de Fisher")
  if (grepl("pearson's product", l)) return("la correlaci\u00f3n producto-momento de Pearson")
  if (grepl("spearman", l)) return("la correlaci\u00f3n de rangos de Spearman")
  if (grepl("kendall's rank", l)) return("la correlaci\u00f3n de rangos de Kendall")
  if (grepl("percentage bend", l)) return("la correlaci\u00f3n de porcentaje de flexi\u00f3n (percentage bend)")
  if (grepl("games-howell", l)) return("la prueba de Games-Howell")
  if (grepl("dunn", l)) return("la prueba de Dunn")
  if (grepl("durbin", l)) return("la prueba de Durbin-Conover")
  if (grepl("pooled-sd", l)) return("pruebas t con desviaci\u00f3n est\u00e1ndar combinada")
  if (grepl("lincon", l)) return("comparaciones de medias recortadas (lincon)")
  if (grepl("rmmcp", l)) return("comparaciones de medias recortadas de las diferencias (rmmcp)")
  if (grepl("estimated marginal means", l)) return("pruebas t sobre las medias marginales estimadas")
  if (grepl("likelihood-ratio", l)) return("la prueba de raz\u00f3n de verosimilitudes")
  if (grepl("sum-of-squares f test", l)) return("la prueba F de suma de cuadrados extra")
  if (grepl("information criteria", l)) return("criterios de informaci\u00f3n")
  if (grepl("linear mixed model", l)) return("el modelo lineal mixto")
  NULL
}

#' Spanish name of a test for a table: "Prueba t de Welch para dos muestras".
#' @noRd
.test_name_es <- function(m) {
  vapply(m, function(v) {
    if (is.na(v)) return(NA_character_)
    s <- .method_es(v)
    if (is.null(s)) return(v)
    s <- sub("^(el|la|los|las) ", "", s)
    s <- sub(" con correcci\u00f3n por continuidad$", "", s)
    paste0(toupper(substr(s, 1L, 1L)), substring(s, 2L))
  }, "", USE.NAMES = FALSE)
}

#' Spanish phrase of an effect size, with its article, or NULL.
#' @noRd
.es_phrase_es <- function(name) {
  n <- tolower(name)
  if (is.na(n)) return(NULL)
  if (grepl("pearson's r", n)) return("la r de Pearson")
  if (grepl("spearman", n)) return("la rho de Spearman")
  if (grepl("tau", n)) return("la tau de Kendall")
  if (grepl("percentage bend", n)) return("la correlaci\u00f3n de porcentaje de flexi\u00f3n")
  if (grepl("hedges", n)) return("la g de Hedges (diferencia de medias estandarizada con correcci\u00f3n de sesgo)")
  if (grepl("cohen's d", n)) return("la d de Cohen")
  if (grepl("akp", n)) return("la diferencia estandarizada robusta de Algina, Keselman y Penfield (AKP)")
  if (grepl("biserial", n)) return("la correlaci\u00f3n biserial de rangos")
  if (grepl("omega", n)) return("omega cuadrado parcial")
  if (grepl("eta", n)) return("eta cuadrado parcial")
  if (grepl("epsilon", n)) return("\u00e9psilon cuadrado de rangos")
  if (grepl("kendall's w", n)) return("la W de Kendall")
  if (grepl("explanatory", n)) return("la medida explicativa del tama\u00f1o del efecto (xi)")
  if (grepl("cramer", n)) return("la V de Cram\u00e9r (con ajuste de sesgo)")
  if (grepl("pearson's c", n)) return("el coeficiente de contingencia C de Pearson")
  if (grepl("cohen's g", n)) return("la g de Cohen")
  if (grepl("odds", n)) return("la raz\u00f3n de odds de m\u00e1xima verosimilitud condicional")
  NULL
}

#' Join Spanish words with commas and "y" ("e" before a word that starts
#' with the sound i: "edad e IMC").
#' @noRd
.y <- function(v) {
  if (length(v) <= 1L) return(paste(v, collapse = ""))
  last <- v[length(v)]
  w <- tolower(last)
  conj <- if (grepl("^h?[i\u00ed]", w) && !grepl("^h?i[aeou\u00e1\u00e9\u00f3\u00fa]", w)) "e" else "y"
  paste(paste(v[-length(v)], collapse = ", "), conj, last)
}
