#' Two-group tests on every pair of levels
#'
#' Runs [two_sample()] on every pair of levels of `x`, with the same test
#' family for all pairs, and returns the full results (statistic, effect size
#' and confidence interval) with adjusted p values. Use it when you want to
#' report an effect size for each comparison; [pairwise_test()] gives the
#' classic post-hoc procedures.
#'
#' With `type = "auto"` the family is chosen once, from the checks on all the
#' groups (as in [k_sample()]), so that every pair is tested the same way.
#'
#' @inheritParams two_sample
#' @param p.adjust.method Method of [stats::p.adjust()] for the p values of
#'   all pairs. Default `"holm"`.
#'
#' @returns A `writR_pairs` table (a `data.table`) with one row per pair:
#'   `group1`, `group2`, the fields of a [writR result][writR-result],
#'   `p.adjusted` and `p.adjust.method`. [lablr()] gives the text of each row.
#'
#' @seealso [pairwise_test()], [two_sample()], [k_sample()].
#'
#' @examples
#' res <- pairs_two_sample(iris, Species, Sepal.Length)
#' res
#' lablr(res)$full
#' @export
pairs_two_sample <- function(data, x, y,
                             rowid = NULL,
                             type = "auto",
                             paired = FALSE,
                             var.equal = FALSE,
                             trim = 0.2,
                             nboot = 1000L,
                             effsize.type = "unbiased",
                             alternative = "two.sided",
                             conf.level = 0.95,
                             p.adjust.method = "holm",
                             character.only = FALSE,
                             ...) {
  .check_dots(..., .fn = "pairs_two_sample")
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(x) || missing(y))
    .stop_xy(if (!missing(x)) substitute(x), "pairs_two_sample",
             "`x` names the column of groups and `y` the column of values")
  x <- deparser(x, character.only)
  x <- .held_cols(x, match.call()$x, data, parent.frame())
  y <- deparser(y, character.only)
  y <- .held_cols(y, match.call()$y, data, parent.frame())
  rowid <- deparser(rowid, character.only)
  rowid <- .held_cols(rowid, match.call()$rowid, data, parent.frame())
  type <- if (missing(type)) "auto" else .resolve_type(type)
  .check_flag(paired, "paired")
  .check_choice(p.adjust.method, "p.adjust.method", stats::p.adjust.methods)

  .check_swapped(data, x, y, "pairs_two_sample")
  d <- clean_data(data, x, y, rowid, paired = paired, character.only = TRUE)
  .check_response(d[[y]], y)
  g <- d[[x]]
  if (nlevels(g) < 2L) stop(sprintf("`%s` must have at least two levels.", x), call. = FALSE)
  selection <- if (type == "auto") "auto" else "user"
  if (type == "auto") {
    checks <- .assumption_table(d[[y]], g, variance = !paired)
    normal <- all(checks[check == "normality", met])
    type <- if (normal) "p" else "np"
    if (normal && !paired) var.equal <- isTRUE(checks[check == "variance", met])
  }

  pr <- .pairs(levels(g))
  rows <- lapply(seq_len(nrow(pr)), function(i) {
    sub <- d[g %in% pr[i, ]]
    res <- two_sample(sub, x, y, rowid = "rowid", type = type, paired = paired,
                      var.equal = var.equal, trim = trim, nboot = nboot,
                      effsize.type = effsize.type, alternative = alternative,
                      conf.level = conf.level, character.only = TRUE)
    c(list(group1 = pr[i, 1L], group2 = pr[i, 2L]), unclass(res)[.result_fields])
  })
  out <- data.table::rbindlist(rows)
  out[, p.adjusted := stats::p.adjust(p.value, p.adjust.method)]
  out[, p.adjust.method := p.adjust.method]
  data.table::setattr(out, "info", list(selection = selection, type = type, paired = paired,
                                        x = x, y = y, kind = "pairs",
                                        removed = attr(d, "removed")))
  data.table::setattr(out, "class", c("writR_pairs", class(out)))
  out[]
}

#' @export
print.writR_pairs <- function(x, ...) {
  .check_dots(..., .fn = "print")
  cat("<writR> Two-group tests on every pair:", x$method[1L], "\n")
  cat(sprintf("  p values adjusted: %s\n", x$p.adjust.method[1L]))
  rm <- .removed_text(attr(x, "info")$removed)
  if (!is.null(rm)) cat(sprintf("  %s\n", .cap(rm)))
  tb <- data.table::data.table(group1 = x$group1, group2 = x$group2, text = lablr(x)$full,
                               p.adjusted = style_p(x$p.adjusted, relation = FALSE))
  print(tb, row.names = FALSE)
  invisible(x)
}
