#' Post-hoc comparisons after a factorial ANOVA
#'
#' Compares every pair of levels of a term of an [aov_r()] model through its
#' estimated marginal means (Searle, Speed & Milliken, 1980), computed with
#' emmeans from the fitted model. With `by`, the pairs are compared within
#' each level of the other factors (simple effects), which is the usual
#' follow-up of a significant interaction.
#'
#' Each comparison is a t test on the model's error term (the multivariate
#' model for within-subject factors, so sphericity is not assumed), with the
#' mean difference and its confidence interval. P values are adjusted within
#' each level of `by` (each family of comparisons).
#'
#' @param x A result of [aov_r()].
#' @param term The factor (or factors, for their cells) whose levels are
#'   compared, named with or without quotes.
#' @param by Factors within whose levels the pairs are compared (`NULL`, the
#'   default, averages over them).
#' @param p.adjust.method Method of [stats::p.adjust()]. Default `"holm"`.
#' @param conf.level Confidence level of the mean differences. Default `0.95`.
#' @param character.only If `TRUE`, the names are taken as character strings.
#' @param ... Not used; unknown arguments give a warning.
#'
#' @returns A `writR_pairwise` table (a `data.table`) with one row per pair:
#'   the two levels (`group1`, `group2`), the level of `by` (when given), the
#'   mean difference (`estimate`) with its confidence interval, the t
#'   statistic, its degrees of freedom and the raw and adjusted p values.
#'   It prints, becomes a data frame and is written by [results_text()] and
#'   [methods_text()].
#'
#' @references
#' Lenth, R. V. (2024). *emmeans: Estimated marginal means, aka least-squares
#' means*. R package. \url{https://CRAN.R-project.org/package=emmeans}
#'
#' Searle, S. R., Speed, F. M., & Milliken, G. A. (1980). Population marginal
#' means in the linear model: An alternative to least squares means. *The
#' American Statistician*, 34(4), 216-221. \doi{10.1080/00031305.1980.10483031}
#'
#' @seealso [aov_r()] for the ANOVA, [pairwise_test()] for one factor
#'   without a model.
#'
#' @examples
#' res <- aov_r(stroop, score, between = gender, within = time, rowid = subject)
#'
#' # The interaction is significant: compare the times within each gender
#' aov_pairs(res, time, by = gender)
#'
#' # A main effect, averaged over gender
#' aov_pairs(res, time)
#' @export
aov_pairs <- function(x, term, by = NULL, p.adjust.method = "holm", conf.level = 0.95,
                      character.only = FALSE, ...) {
  .check_dots(..., .fn = "aov_pairs")
  if (missing(x) || !inherits(x, "writR_aov"))
    stop("`x` must be a result of aov_r().", call. = FALSE)
  if (missing(term)) stop("`term` must name the factor to compare.", call. = FALSE)
  term <- deparser(term, character.only)
  term <- .held_cols(term, match.call()$term,
                     c(attr(x, "info")$between, attr(x, "info")$within), parent.frame())
  by <- deparser(by, character.only)
  by <- .held_cols(by, match.call()$by,
                   c(attr(x, "info")$between, attr(x, "info")$within), parent.frame())
  .check_choice(p.adjust.method, "p.adjust.method", stats::p.adjust.methods)
  .check_scalar(conf.level, "conf.level", 0, 1, lower_open = TRUE, upper_open = TRUE)
  info <- attr(x, "info")
  factors <- c(info$between, info$within)
  bad <- setdiff(c(term, by), factors)
  if (length(bad))
    stop(sprintf("%s %s not a factor of the model; the factors are %s.",
                 .and(sprintf("`%s`", bad)), if (length(bad) == 1L) "is" else "are",
                 .and(sprintf("`%s`", factors))), call. = FALSE)
  if (length(intersect(term, by)))
    stop("A factor cannot be in both `term` and `by`.", call. = FALSE)

  emm <- .quiet(emmeans::emmeans(attr(x, "model"), specs = term,
                                 by = if (length(by)) by else NULL))
  grid <- emm@grid
  cell <- do.call(paste, c(lapply(grid[term], as.character), sep = ", "))
  fam <- if (length(by)) do.call(paste, c(lapply(by, function(b)
    sprintf("%s = %s", b, grid[[b]])), sep = ", ")) else rep("", nrow(grid))
  lv <- unique(cell)
  if (length(lv) < 2L) stop("`term` must have at least two levels.", call. = FALSE)
  pr <- .pairs(lv)
  # One contrast per pair, written on the cells of one family; emmeans applies
  # it within each level of `by`.
  first <- fam == fam[1L]
  w <- stats::setNames(lapply(seq_len(nrow(pr)), function(i)
    as.numeric(cell[first] == pr[i, 1L]) - as.numeric(cell[first] == pr[i, 2L])),
    sprintf("%s - %s", pr[, 1L], pr[, 2L]))
  s <- as.data.frame(summary(emmeans::contrast(emm, method = w, adjust = "none"),
                             infer = c(TRUE, TRUE), level = conf.level))
  s$fam <- if (length(by)) do.call(paste, c(lapply(by, function(b)
    sprintf("%s = %s", b, s[[b]])), sep = ", ")) else ""
  k <- nrow(pr)
  res <- data.table::data.table(
    group1 = rep(pr[, 1L], length.out = nrow(s)), group2 = rep(pr[, 2L], length.out = nrow(s)),
    by = s$fam, estimate = s$estimate, conf.level = conf.level,
    conf.low = s$lower.CL, conf.high = s$upper.CL,
    statistic = s$t.ratio, df = s$df, p.value = s$p.value,
    method = "t-tests on estimated marginal means")
  res[, p.adjusted := stats::p.adjust(p.value, p.adjust.method), by = "by"]
  res[, p.adjust.method := p.adjust.method]
  if (!length(by)) res[, by := NULL]
  data.table::setattr(res, "info", list(selection = "user", type = "p", paired = FALSE,
                                        x = paste(term, collapse = ":"), y = x$y[1L],
                                        term = term, by_vars = by, conf.level = conf.level,
                                        n_families = if (length(by)) length(unique(s$fam)) else 1L,
                                        k = k, kind = "aov_pairs"))
  data.table::setattr(res, "class", c("writR_pairwise", class(res)))
  res[]
}
