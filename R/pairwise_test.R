#' Post-hoc comparisons between every pair of levels
#'
#' Compares every pair of levels of `x` after an omnibus test, with the
#' post-hoc procedure that matches the omnibus test of [k_sample()], and
#' adjusts the p values for multiple comparisons.
#'
#' | `type` | Independent groups | Repeated measures |
#' |---|---|---|
#' | `"p"` | Games-Howell (`var.equal = FALSE`) or pooled-SD t-tests | paired t-tests |
#' | `"np"` | Dunn's test | Durbin-Conover test |
#' | `"r"` | trimmed means ([WRS2::lincon()]) | trimmed means of the differences ([WRS2::rmmcp()]) |
#'
#' `type = "auto"` picks the family with the same checks as [k_sample()].
#' The Games-Howell test already controls the family-wise error through the
#' studentized range distribution, so its p values are not adjusted again;
#' every other procedure uses `p.adjust.method` (Holm by default).
#'
#' The Games-Howell, Dunn and Durbin-Conover tests are computed in closed
#' form, following the formulas of the PMCMRplus package (Pohlert, 2024):
#'
#' * Games-Howell: \eqn{t = (\bar{y}_i - \bar{y}_j) / \sqrt{s_i^2/n_i + s_j^2/n_j}}
#'   with Welch's degrees of freedom; the p value is that of
#'   \eqn{q = \sqrt{2}|t|} in the studentized range distribution with `k` means.
#' * Dunn: \eqn{z = (\bar{R}_i - \bar{R}_j) / \sqrt{(N(N+1)/12 - C)(1/n_i + 1/n_j)}},
#'   with the tie correction \eqn{C = \sum (t^3 - t) / (12(N - 1))}.
#' * Durbin-Conover: ranks within subjects, compared with a t statistic on
#'   \eqn{bk - b - k + 1} degrees of freedom.
#'
#' @inheritParams k_sample
#' @param p.adjust.method Method of [stats::p.adjust()]. Default `"holm"`.
#'
#' @returns A `writR_pairwise` table (a `data.table`) with one row per pair
#'   and the columns `group1`, `group2`, `estimate` (difference of means,
#'   mean ranks or trimmed means), `statistic`, `df`, `p.value`, `p.adjusted`,
#'   `method` and `p.adjust.method`.
#'
#' @references
#' Games, P. A., & Howell, J. F. (1976). Pairwise multiple comparison
#' procedures with unequal n's and/or variances: A Monte Carlo study.
#' *Journal of Educational Statistics*, 1(2), 113-125.
#' \doi{10.3102/10769986001002113}
#'
#' Dunn, O. J. (1964). Multiple comparisons using rank sums. *Technometrics*,
#' 6(3), 241-252. \doi{10.1080/00401706.1964.10490181}
#'
#' Durbin, J. (1951). Incomplete blocks in ranking experiments. *British
#' Journal of Statistical Psychology*, 4(2), 85-90.
#' \doi{10.1111/j.2044-8317.1951.tb00299.x}
#'
#' Holm, S. (1979). A simple sequentially rejective multiple test procedure.
#' *Scandinavian Journal of Statistics*, 6(2), 65-70.
#'
#' @seealso [k_sample()] for the omnibus test, [pairs_two_sample()] for full
#'   two-group tests (with effect sizes) on every pair.
#'
#' @examples
#' # After a Welch ANOVA: Games-Howell
#' pairwise_test(iris, Species, Sepal.Length, type = "p")
#'
#' # After a Kruskal-Wallis test: Dunn's test with Holm's adjustment
#' pairwise_test(iris, Species, Sepal.Length, type = "np")
#'
#' # Repeated measures
#' pairwise_test(stroop, time, score, rowid = subject, paired = TRUE)
#' @export
pairwise_test <- function(data, x, y,
                          rowid = NULL,
                          type = "auto",
                          paired = FALSE,
                          var.equal = FALSE,
                          trim = 0.2,
                          p.adjust.method = "holm",
                          character.only = FALSE,
                          ...) {
  .check_dots(..., .fn = "pairwise_test")
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(x) || missing(y))
    .stop_xy(if (!missing(x)) substitute(x), "pairwise_test",
             "`x` names the column of groups and `y` the column of values")
  x <- deparser(x, character.only)
  x <- .held_cols(x, match.call()$x, data, parent.frame())
  y <- deparser(y, character.only)
  y <- .held_cols(y, match.call()$y, data, parent.frame())
  rowid <- deparser(rowid, character.only)
  rowid <- .held_cols(rowid, match.call()$rowid, data, parent.frame())
  type <- if (missing(type)) "auto" else .resolve_type(type)
  .check_flag(paired, "paired")
  .check_flag(var.equal, "var.equal")
  .check_scalar(trim, "trim", 0, 0.5, upper_open = TRUE)
  .check_choice(p.adjust.method, "p.adjust.method", stats::p.adjust.methods)

  .check_swapped(data, x, y, "pairwise_test")
  d <- clean_data(data, x, y, rowid, paired = paired, character.only = TRUE)
  .check_response(d[[y]], y)
  g <- d[[x]]
  if (nlevels(g) < 2L) stop(sprintf("`%s` must have at least two levels.", x), call. = FALSE)
  if (any(table(g) < 2L)) stop("Each group needs at least two values.", call. = FALSE)

  selection <- if (type == "auto") "auto" else "user"
  if (type == "auto") {
    checks <- .assumption_table(d[[y]], g, paired = paired, rowid = d$rowid,
                                variance = !paired, sphericity = FALSE)
    normal <- all(checks[check == "normality", met])
    type <- if (normal) "p" else "np"
    if (normal && !paired) var.equal <- isTRUE(checks[check == "variance", met])
  }

  v <- d[[y]]
  res <- if (paired) {
    w <- .wide(v, g, d$rowid)
    switch(type,
           p = .ph_paired_t(w),
           np = .ph_durbin(w),
           r = .ph_rmmcp(v, g, d$rowid, trim))
  } else {
    switch(type,
           p = if (var.equal) .ph_pooled_t(v, g) else .ph_games_howell(v, g),
           np = .ph_dunn(v, g),
           r = .ph_lincon(v, g, trim))
  }
  gh <- res$method[1L] == "Games-Howell"
  res[, p.adjusted := if (gh) p.value else stats::p.adjust(p.value, p.adjust.method)]
  res[, p.adjust.method := if (gh) "none (studentized range)" else p.adjust.method]
  data.table::setattr(res, "info", list(selection = selection, type = type, paired = paired,
                                        x = x, y = y, kind = "pairwise",
                                        removed = attr(d, "removed")))
  data.table::setattr(res, "class", c("writR_pairwise", class(res)))
  res[]
}

p.adjusted <- p.value <- conf.low <- conf.high <- NULL

#' All pairs of levels, in order.
#' @noRd
.pairs <- function(lv) {
  if (length(lv) < 2L) return(matrix(character(), 0L, 2L))
  t(utils::combn(lv, 2L))
}

#' Assemble a post-hoc table.
#' @noRd
.ph_table <- function(pr, estimate, statistic, df, p, method) {
  data.table::data.table(group1 = pr[, 1L], group2 = pr[, 2L], estimate = estimate,
                         statistic = statistic, df = df, p.value = p, method = method)
}

#' Games-Howell test.
#' @noRd
.ph_games_howell <- function(v, g) {
  lv <- levels(g)
  m <- tapply(v, g, mean)
  s2n <- tapply(v, g, stats::var) / tapply(v, g, length)
  n <- tapply(v, g, length)
  pr <- .pairs(lv)
  i <- pr[, 1L]
  j <- pr[, 2L]
  se <- sqrt(s2n[i] + s2n[j])
  t <- (m[i] - m[j]) / se
  df <- (s2n[i] + s2n[j])^2 / (s2n[i]^2 / (n[i] - 1) + s2n[j]^2 / (n[j] - 1))
  p <- stats::ptukey(sqrt(2) * abs(t), length(lv), df, lower.tail = FALSE)
  .ph_table(pr, unname(m[i] - m[j]), unname(t), unname(df), unname(p), "Games-Howell")
}

#' Pairwise t-tests with the SD pooled across all groups.
#' @noRd
.ph_pooled_t <- function(v, g) {
  lv <- levels(g)
  m <- tapply(v, g, mean)
  n <- tapply(v, g, length)
  df <- length(v) - length(lv)
  sp <- sqrt(sum(tapply(v, g, function(z) sum((z - mean(z))^2))) / df)
  pr <- .pairs(lv)
  i <- pr[, 1L]
  j <- pr[, 2L]
  t <- (m[i] - m[j]) / (sp * sqrt(1 / n[i] + 1 / n[j]))
  .ph_table(pr, unname(m[i] - m[j]), unname(t), df,
            unname(2 * stats::pt(abs(t), df, lower.tail = FALSE)), "Pooled-SD t-test")
}

#' Paired t-tests on every pair of columns of a wide matrix.
#' @noRd
.ph_paired_t <- function(w) {
  pr <- .pairs(colnames(w))
  dif <- w[, pr[, 1L], drop = FALSE] - w[, pr[, 2L], drop = FALSE]
  n <- nrow(w)
  est <- colMeans(dif)
  t <- est / (apply(dif, 2L, stats::sd) / sqrt(n))
  .ph_table(pr, unname(est), unname(t), n - 1,
            unname(2 * stats::pt(abs(t), n - 1, lower.tail = FALSE)), "Paired t-test")
}

#' Dunn's test with the tie correction.
#' @noRd
.ph_dunn <- function(v, g) {
  N <- length(v)
  r <- rank(v)
  rb <- tapply(r, g, mean)
  n <- tapply(r, g, length)
  ties <- table(r)
  C <- sum(ties^3 - ties) / (12 * (N - 1))
  pr <- .pairs(levels(g))
  i <- pr[, 1L]
  j <- pr[, 2L]
  z <- (rb[i] - rb[j]) / sqrt((N * (N + 1) / 12 - C) * (1 / n[i] + 1 / n[j]))
  .ph_table(pr, unname(rb[i] - rb[j]), unname(z), NA_real_,
            as.vector(2 * stats::pnorm(-abs(z))), "Dunn's test")
}

#' Durbin-Conover test for complete blocks (subjects x conditions).
#' @noRd
.ph_durbin <- function(w) {
  b <- nrow(w)
  k <- ncol(w)
  r <- t(apply(w, 1L, rank))
  if (k == 1L) r <- t(r)
  colnames(r) <- colnames(w)
  R <- colSums(r)
  A <- sum(r^2)
  C <- b * k * (k + 1)^2 / 4
  D <- A - C
  T1 <- (k - 1) / D * sum((R - b * (k + 1) / 2)^2)
  df <- b * k - b - k + 1
  denom <- sqrt((D * 2 * b) / df * (1 - T1 / (b * (k - 1))))
  pr <- .pairs(colnames(w))
  dR <- R[pr[, 1L]] - R[pr[, 2L]]
  t <- dR / denom
  .ph_table(pr, unname(dR / b), unname(t), df,
            unname(2 * stats::pt(abs(t), df, lower.tail = FALSE)), "Durbin-Conover test")
}

#' Pairwise comparisons of trimmed means (WRS2::lincon).
#' @noRd
.ph_lincon <- function(v, g, trim) {
  dd <- data.frame(v = v, g = g)
  lc <- WRS2::lincon(v ~ g, data = dd, tr = trim)
  comp <- lc$comp
  lv <- lc$fnames %||% levels(g)
  pr <- cbind(lv[comp[, 1L]], lv[comp[, 2L]])
  .ph_table(pr, comp[, "psihat"], NA_real_, NA_real_, comp[, "p.value"],
            "Trimmed means (lincon)")
}

#' Pairwise comparisons of trimmed means of the differences (WRS2::rmmcp).
#' @noRd
.ph_rmmcp <- function(v, g, id, trim) {
  rm <- WRS2::rmmcp(v, g, id, tr = trim)
  comp <- rm$comp
  lv <- rm$fnames %||% levels(g)
  pr <- cbind(lv[comp[, 1L]], lv[comp[, 2L]])
  .ph_table(pr, comp[, "psihat"], if ("test" %in% colnames(comp)) comp[, "test"] else NA_real_, NA_real_, comp[, "p.value"],
            "Trimmed means of differences (rmmcp)")
}

#' @export
print.writR_pairwise <- function(x, ...) {
  .check_dots(..., .fn = "print")
  info <- attr(x, "info")
  cat("<writR> Pairwise comparisons:", x$method[1L], "\n")
  adj <- x$p.adjust.method[1L]
  if (!is.null(info$y)) cat(sprintf("  %s by %s%s, %s\n", info$y, info$x,
                                    if (length(info$by_vars))
                                      sprintf(" within %s", paste(info$by_vars, collapse = ", "))
                                    else "",
                                    if (grepl("^none", adj)) "p values not adjusted"
                                    else sprintf("p values adjusted by the %s method", .adj_name(adj))))
  rm <- .removed_text(info$removed)
  if (!is.null(rm)) cat(sprintf("  %s\n", .cap(rm)))
  tb <- data.table::as.data.table(unclass(x))
  num <- c("estimate", "statistic", "df")
  tb[, (num) := lapply(.SD, round, 2), .SDcols = num]
  ci <- character()
  if (!is.null(tb$conf.low)) {
    ci <- sprintf("%s%% CI", format(100 * tb$conf.level[1L]))
    tb[, (ci) := sprintf("[%s, %s]", .fmt(conf.low, 2), .fmt(conf.high, 2))]
  }
  tb[, `:=`(p.value = style_p(p.value, relation = FALSE),
            p.adjusted = style_p(p.adjusted, relation = FALSE))]
  keep <- c(intersect("by", names(tb)), "group1", "group2", "estimate", ci, "statistic", "df",
            "p.value", "p.adjusted")
  if (length(info$by_vars) == 1L) {
    tb[, by := sub("^.*? = ", "", by)]
    data.table::setnames(tb, "by", info$by_vars)
    keep[1L] <- info$by_vars
  }
  keep <- keep[vapply(keep, function(k) !all(is.na(tb[[k]])), NA)]
  print(tb[, keep, with = FALSE], row.names = FALSE)
  invisible(x)
}
