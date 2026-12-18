#' Prepare data for a group comparison
#'
#' Selects the grouping factor, the response and (for repeated measures) the
#' subject identifier, removes missing values in the way the design needs, and
#' returns the data in long or wide format. Every test in writR calls it
#' first, so it is also a quick way to see which observations a test will use.
#'
#' For independent groups, rows with a missing group or response are dropped.
#' Blank group labels (`""` or spaces, as `read.csv()` gives for an empty cell)
#' count as missing. A group that had rows but no values of the response is
#' left out with a warning that names it.
#' For repeated measures (`paired = TRUE`), a subject is kept only when it has
#' a value at every level of `x`, so that all levels are compared on the same
#' subjects; levels with no values at all are dropped first.
#'
#' @param data Data frame with the variables named in `x`, `y` and `rowid`.
#' @param x Grouping factor, quoted or unquoted.
#' @param y Numeric response, quoted or unquoted.
#' @param rowid Subject identifier for repeated measures, quoted or unquoted.
#'   If `NULL` with `paired = TRUE`, the data are assumed to be sorted so
#'   that the i-th value of each level belongs to the same subject.
#' @param paired Logical. `TRUE` for repeated measures (within-subjects), the
#'   default `FALSE` for independent groups.
#' @param wide Logical. `TRUE` returns one column per level of `x`; the
#'   default `FALSE` returns long data.
#' @param character.only Logical. If `TRUE`, `x`, `y` and `rowid` are
#'   variables that hold the column names, instead of the names themselves.
#' @param ... Not used; unknown arguments give a warning.
#'
#' The number of rows (or, when `paired = TRUE`, subjects) left out for
#' missing values is kept in the attribute `"removed"`.
#' @returns A `data.table`. In long format it has the columns `rowid`, `x`
#'   and `y` (named as in `data`), with `x` and `rowid` as factors. In wide
#'   format it has `rowid` and one column per level of `x`.
#'
#' @seealso [two_sample()], [k_sample()] and [check_assumptions()], which call
#'   it.
#'
#' @examples
#' # Independent groups: one row per observation
#' clean_data(PlantGrowth, group, weight)
#'
#' # Repeated measures: only subjects measured at every time are kept
#' st <- stroop
#' st$score[c(1, 5)] <- NA
#' nrow(clean_data(st, time, score, rowid = subject, paired = TRUE))
#' clean_data(st, "time", "score", rowid = "subject", paired = TRUE, wide = TRUE)
#' @export
clean_data <- function(data, x, y,
                       rowid = NULL,
                       paired = FALSE,
                       wide = FALSE,
                       character.only = FALSE,
                       ...) {
  .check_dots(..., .fn = "clean_data")
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(x) || missing(y))
    .stop_xy(if (!missing(x)) substitute(x), "clean_data",
             "`x` names the column of groups and `y` the column of values")
  .check_flag(paired, "paired")
  .check_flag(wide, "wide")

  x_name <- deparser(x, character.only)
  x_name <- .held_cols(x_name, match.call()$x, data, parent.frame())
  y_name <- deparser(y, character.only)
  y_name <- .held_cols(y_name, match.call()$y, data, parent.frame())
  id_name <- deparser(rowid, character.only)
  id_name <- .held_cols(id_name, match.call()$rowid, data, parent.frame())
  .check_columns(data, x_name, "x")
  .check_columns(data, y_name, "y")
  if (length(id_name)) .check_columns(data, id_name, "rowid")

  .check_numeric(data[[y_name]], y_name)
  g <- .blank_as_na(data[[x_name]])
  dt <- data.table::data.table(x = g, y = data[[y_name]])
  if (paired && length(id_name)) {
    dt[, rowid := .blank_as_na(data[[id_name]])]
  } else {
    dt[, rowid := factor(seq_len(.N)), by = "x"]
  }
  n_rows <- nrow(dt)
  n_ids <- data.table::uniqueN(dt$rowid[!is.na(dt$rowid)])
  dt <- dt[!is.na(x)]

  if (paired) {
    dt <- dt[!is.na(rowid)]
    if (anyDuplicated(dt[, list(rowid, x)]))
      stop("Some subjects have more than one value at the same level of `x`. ",
           "Aggregate them (for example, take the mean) before the test.", call. = FALSE)
    keep_levels <- dt[, list(any_value = any(!is.na(y))), by = "x"][any_value == TRUE, x]
    dt <- dt[x %in% keep_levels]
    dt[, x := droplevels(x)]
    k <- nlevels(dt$x)
    complete <- dt[, list(ok = sum(!is.na(y)) == k), by = "rowid"][ok == TRUE, rowid]
    dt <- dt[rowid %in% complete]
    dt[, rowid := droplevels(rowid)]
    data.table::setorderv(dt, c("x", "rowid"))
  } else {
    dt <- dt[!is.na(y)]
    dt[, x := droplevels(x)]
  }

  had_rows <- levels(droplevels(g[!is.na(g)]))
  lost <- setdiff(had_rows, levels(dt$x))
  if (length(lost))
    warning(sprintf("%s %s of `%s` %s no values of `%s`, so %s left out.",
                    if (length(lost) == 1L) "The group" else "The groups",
                    .and(paste0("\"", lost, "\"")), x_name,
                    if (length(lost) == 1L) "has" else "have", y_name,
                    if (length(lost) == 1L) "it was" else "they were"), call. = FALSE)

  removed <- if (paired) {
    list(n = n_ids - nlevels(dt$rowid), unit = "subjects")
  } else list(n = n_rows - nrow(dt), unit = "rows")
  data.table::setcolorder(dt, c("rowid", "x", "y"))
  if (wide) {
    dt <- data.table::dcast(dt, rowid ~ x, value.var = "y")
    data.table::setattr(dt, "removed", removed)
    return(dt[])
  }
  data.table::setnames(dt, c("x", "y"), c(x_name, y_name))
  data.table::setattr(dt, "removed", removed)
  dt[]
}

#' A grouping column as a factor, with empty or blank labels as missing.
#'
#' A blank cell read by read.csv() comes as "" and would otherwise be a group
#' of its own with no name.
#' @noRd
.blank_as_na <- function(v) {
  if (!is.character(v) && !is.factor(v)) return(factor(v))
  lv <- if (is.factor(v)) levels(v) else NULL
  v <- as.character(v)
  v[!is.na(v) & !nzchar(trimws(v))] <- NA
  if (is.null(lv)) factor(v) else factor(v, levels = lv[nzchar(trimws(lv))])
}

#' How many rows or subjects were left out for missing values.
#' @noRd
.removed <- function(n, unit = "rows") list(n = as.integer(n), unit = unit)

#' "3 rows with missing values left out", or NULL when none were.
#' @noRd
.removed_text <- function(removed) {
  if (is.null(removed) || !isTRUE(removed$n > 0L)) return(NULL)
  unit <- if (removed$n == 1L) sub("s$", "", removed$unit) else removed$unit
  sprintf("%d %s with missing values left out", removed$n, unit)
}

any_value <- ok <- NULL
