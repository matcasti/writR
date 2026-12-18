#' ANOVA for factorial and mixed designs
#'
#' Fits a between-subjects, within-subjects or mixed ANOVA with
#' [afex::aov_ez()] and returns one row per term, with its F test, effect size
#' and confidence interval, ready for [lablr()].
#'
#' For within-subject terms, `sphericity = "auto"` applies no correction when
#' Mauchly's test is not significant, the Greenhouse-Geisser correction when it
#' is and the epsilon is 0.75 or less, and the Huynh-Feldt correction otherwise
#' (see [sphericity_check()]). Effect sizes are partial omega or eta squared,
#' with two-sided confidence intervals.
#'
#' The result also keeps, as attributes, the fitted model (`"model"`) and the
#' assumption checks (`"assumptions"`): Shapiro-Wilk on the residuals, Levene's
#' test across the between-subject cells and Mauchly's test for each
#' within-subject term with more than two levels.
#'
#' @param data A data frame in long format.
#' @param response Name of the numeric response.
#' @param between Names of the between-subject factors (`NULL` for none).
#' @param within Names of the within-subject factors (`NULL` for none).
#' @param rowid Name of the subject identifier. Required when `within` is
#'   given; for between-subject designs each row is a subject.
#' @param ss_type Type of sums of squares: `3` (default) or `2`.
#' @param effsize.type `"unbiased"` for omega squared (default) or `"biased"`
#'   for eta squared.
#' @param sphericity `"auto"` (default), `"none"`, `"GG"` or `"HF"`.
#' @param conf.level Confidence level of the effect-size intervals. Default `0.95`.
#' @param character.only If `TRUE`, the names are taken as character strings.
#' @param ... Not used; unknown arguments give a warning.
#'
#' @returns A `writR_aov` table (a `data.table`) with one row per term and the
#'   columns of a [writR result][writR-result]; `x` holds the term. Use
#'   [lablr()] for the text of every term and `plot()` for the cell means.
#'
#' @references
#' Singmann, H., Bolker, B., Westfall, J., Aust, F., & Ben-Shachar, M. S.
#' (2024). *afex: Analysis of factorial experiments*. R package.
#' \url{https://CRAN.R-project.org/package=afex}
#'
#' Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared
#' statistics: Measures of effect size for some common research designs.
#' *Psychological Methods*, 8(4), 434-447. \doi{10.1037/1082-989X.8.4.434}
#'
#' @seealso [k_sample()] and [rm_anova()] for one factor, [mixed_reg()] for
#'   unbalanced repeated measures, numeric predictors or missing visits,
#'   [pairwise_test()] for post-hoc comparisons within a factor.
#'
#' @examples
#' # Two between-subject factors
#' aov_r(ToothGrowth, len, between = c("supp", "dose"))
#'
#' # Mixed design: time within subjects, gender between
#' res <- aov_r(stroop, score, between = "gender", within = "time", rowid = "subject")
#' res
#' lablr(res)
#' @export
aov_r <- function(data,
                  response,
                  between = NULL,
                  within = NULL,
                  rowid = NULL,
                  ss_type = 3,
                  effsize.type = "unbiased",
                  sphericity = "auto",
                  conf.level = 0.95,
                  character.only = FALSE,
                  ...) {
  .check_dots(..., .fn = "aov_r")
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(response)) stop("`response` must be given.", call. = FALSE)
  response <- deparser(response, character.only)
  response <- .held_cols(response, match.call()$response, data, parent.frame())
  between <- deparser(between, character.only)
  between <- .held_cols(between, match.call()$between, data, parent.frame())
  within <- deparser(within, character.only)
  within <- .held_cols(within, match.call()$within, data, parent.frame())
  rowid <- deparser(rowid, character.only)
  rowid <- .held_cols(rowid, match.call()$rowid, data, parent.frame())
  .check_columns(data, response, "response")
  if (!length(between) && !length(within))
    stop("Give at least one factor in `between` or `within`.", call. = FALSE)
  if (length(between)) .check_columns(data, between, "between")
  if (length(within)) {
    .check_columns(data, within, "within")
    if (!length(rowid)) stop("`rowid` is needed when `within` is given.", call. = FALSE)
  }
  if (length(rowid)) .check_columns(data, rowid, "rowid")
  if (!ss_type %in% c(2, 3, "2", "3", "II", "III"))
    stop("`ss_type` must be 2 or 3.", call. = FALSE)
  .check_choice(sphericity, "sphericity", c("auto", "none", "GG", "HF"))
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  es_code <- .es_k(effsize.type)
  .check_response(data[[response]], response)

  d <- data.table::as.data.table(data)[, c(rowid, response, between, within), with = FALSE]
  if (!length(rowid)) {
    rowid <- ".rowid"
    d[, .rowid := seq_len(.N)]
  }
  if (is.character(d[[rowid]]) || is.factor(d[[rowid]]))
    data.table::set(d, j = rowid, value = .blank_as_na(d[[rowid]]))
  n_before <- data.table::uniqueN(d[[rowid]][!is.na(d[[rowid]])])
  for (f in c(between, within)) data.table::set(d, j = f, value = .blank_as_na(d[[f]]))
  d <- stats::na.omit(d)
  for (f in c(between, within)) {
    data.table::set(d, j = f, value = droplevels(d[[f]]))
    if (nlevels(d[[f]]) < 2L)
      stop(sprintf(paste0("The factor `%s` has %s in the rows with complete data, so it ",
                          "cannot be compared: each factor needs at least two levels."),
                   f, if (nlevels(d[[f]]) == 1L) sprintf("a single level (\"%s\")", levels(d[[f]]))
                      else "no levels"), call. = FALSE)
  }

  model <- tryCatch(.quiet(afex::aov_ez(id = rowid, dv = response, data = as.data.frame(d),
                                        between = between, within = within, type = ss_type)),
                    error = function(e) stop(.afex_error(conditionMessage(e), rowid, between),
                                             call. = FALSE))
  corr <- if (!length(within)) "none"
          else if (sphericity == "auto") sphericity_check(model) else sphericity
  tab <- as.data.frame(.quiet(stats::anova(model, correction = corr, es = "none")))
  terms <- trimws(rownames(tab))

  efun <- if (es_code == "omega") effectsize::omega_squared else effectsize::eta_squared
  es <- as.data.frame(.quiet(efun(model, partial = TRUE, ci = conf.level,
                                  alternative = "two.sided", verbose = FALSE)))
  m <- match(terms, trimws(es$Parameter))

  is_within <- vapply(strsplit(terms, ":", fixed = TRUE),
                      function(p) any(p %in% within), NA)
  within_method <- switch(corr,
                          none = "Repeated measures ANOVA",
                          GG = "Repeated measures ANOVA with Greenhouse-Geisser correction",
                          HF = "Repeated measures ANOVA with Huynh-Feldt correction")
  res <- data.table::data.table(
    y = response, x = terms,
    statistic = tab$F, df = tab[["num Df"]], df.error = tab[["den Df"]],
    p.value = tab[["Pr(>F)"]],
    method = ifelse(is_within, within_method, "Fisher's ANOVA"),
    alternative = NA_character_,
    estimate = es[[2L]][m], conf.level = conf.level,
    conf.low = es$CI_low[m], conf.high = es$CI_high[m],
    effectsize = .es_k_name(es_code),
    n_obs = nrow(model$data$wide)
  )
  data.table::setattr(res, "model", model)
  data.table::setattr(res, "assumptions", .aov_checks(model, between, within, response, rowid))
  data.table::setattr(res, "info", list(between = between, within = within,
                                        rowid = rowid, correction = corr,
                                        sphericity = sphericity,
                                        sphericity_tested = length(within) > 0L &&
                                          length(mauchly(model)) > 0L,
                                        ss_type = ss_type, kind = "aov",
                                        removed = .removed(n_before - nrow(model$data$wide),
                                                           if (length(within)) "subjects" else "rows")))
  data.table::setattr(res, "class", c("writR_aov", class(res)))
  res
}

.rowid <- NULL

#' Readable errors for the usual reasons afex cannot fit a design.
#' @noRd
.afex_error <- function(msg, rowid, between) {
  if (grepl("more than one between subjects condition", msg, fixed = TRUE))
    return(sprintf(paste0("Some subjects (`%s`) appear in more than one level of %s. Each ",
                          "subject must belong to one level of a between-subject factor."),
                   rowid, .and(sprintf("`%s`", between))))
  if (grepl("contrasts can be applied only to factors with 2 or more levels", msg, fixed = TRUE))
    return(paste0("A factor has a single level among the subjects with complete data ",
                  "(those measured in every within-subject condition), so it cannot be ",
                  "compared: each factor needs at least two levels with data."))
  sprintf("The ANOVA could not be fitted: %s", msg)
}

#' Assumption checks of a factorial ANOVA.
#' @noRd
.aov_checks <- function(model, between, within, response, rowid) {
  rows <- list()
  r <- .normality(stats::residuals(model$lm))
  rows[[1L]] <- data.table::data.table(check = "normality", group = "residuals",
                                       test = "Shapiro-Wilk", statistic = r$statistic,
                                       p.value = r$p.value, met = r$decision, note = r$note)
  if (length(between)) {
    long <- model$data$long
    agg <- stats::aggregate(long[[response]], long[c(rowid, between)], mean)
    cell <- interaction(agg[between], drop = TRUE)
    if (nlevels(cell) >= 2L) {
      v <- .variance_test(agg$x, cell)
      rows[[2L]] <- data.table::data.table(check = "variance", group = "between cells",
                                           test = v$test, statistic = v$statistic,
                                           p.value = v$p.value, met = isTRUE(v$p.value > 0.05),
                                           note = NA_character_)
    }
  }
  if (length(within)) {
    p <- mauchly(model)
    if (length(p)) {
      gg <- GG(model)
      rows[[length(rows) + 1L]] <- data.table::data.table(
        check = "sphericity", group = names(p), test = "Mauchly", statistic = NA_real_,
        p.value = unname(p), met = unname(p) > 0.05,
        note = sprintf("Greenhouse-Geisser epsilon = %s", .fmt(gg[names(p)], 3)))
    }
  }
  data.table::rbindlist(rows)
}

#' @export
print.writR_aov <- function(x, ...) {
  .check_dots(..., .fn = "print")
  info <- attr(x, "info")
  cat("<writR> ANOVA for", x$y[1L], "\n")
  if (length(info$within)) cat("  Sphericity correction:", info$correction, "\n")
  rm <- .removed_text(info$removed)
  cat(sprintf("  n = %s%s\n", x$n_obs[1L], if (is.null(rm)) "" else sprintf(" (%s)", rm)))
  lab <- lablr(x)
  print(data.table::data.table(term = lab$x, text = lab$full), row.names = FALSE)
  invisible(x)
}
