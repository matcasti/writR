#' Variable labels for text, tables and figures
#'
#' Reads the labels stored in the columns of a data frame (the `"label"`
#' attribute that haven, labelled and Hmisc set when data come from SPSS,
#' Stata or SAS), so that they can be used as the words of the paper:
#' `options(writR.labels = var_labels(data))` makes [results_text()],
#' [table_one()], [write_report()] and the figures use them.
#'
#' @param data A data frame.
#' @param ... Extra labels, as `name = "label"`, that are added to (or
#'   replace) those stored in the columns.
#'
#' @returns A named character vector: names are column names, values are
#'   labels. Columns without a label are left out.
#'
#' @seealso [results_text()], [table_one()], [write_report()].
#'
#' @examples
#' d <- clinic
#' attr(d$sbp_post, "label") <- "systolic pressure after 12 weeks"
#' var_labels(d)
#' var_labels(d, arm = "group")
#'
#' old <- options(writR.labels = var_labels(d))
#' results_text(two_sample(d, arm, sbp_post))
#' options(old)
#' @export
var_labels <- function(data, ...) {
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  extra <- c(...)
  if (length(extra) && (is.null(names(extra)) || any(!nzchar(names(extra))) ||
                        !is.character(extra)))
    stop("Extra labels must be given as name = \"label\".", call. = FALSE)
  lab <- vapply(data, function(v) {
    l <- attr(v, "label", exact = TRUE)
    if (is.character(l) && length(l) == 1L && !is.na(l) && nzchar(l)) l else NA_character_
  }, "")
  lab <- lab[!is.na(lab)]
  lab[names(extra)] <- unname(extra)
  lab
}

#' Wide data to long format
#'
#' Repeated measures are often stored one column per occasion (`pre`,
#' `post`). The paired tests of writR take one row per measurement, so
#' `to_long()` stacks those columns, keeping a subject identifier.
#'
#' @param data A data frame with one row per subject.
#' @param cols The columns to stack, with or without quotes:
#'   `c(pre, post)`, `c("pre", "post")` or a range such as `pre:post`.
#' @param id The subject identifier, with or without quotes. `NULL`
#'   (default) numbers the rows.
#' @param names_to Name of the new column that holds the occasion (the
#'   names of `cols`, as a factor in the order given).
#' @param values_to Name of the new column that holds the values.
#'
#' @returns A `data.table` with the columns `id` (or the name given),
#'   `names_to` and `values_to`, plus every column of `data` that was not
#'   stacked.
#'
#' @seealso [two_sample()], [k_sample()] and [rm_anova()] with
#'   `paired = TRUE`, [clean_data()] for the reverse with `wide = TRUE`.
#'
#' @examples
#' w <- data.frame(subject = 1:20, pre = rnorm(20, 140, 15), post = rnorm(20, 135, 15))
#' long <- to_long(w, c(pre, post), id = subject)
#' head(long)
#' two_sample(long, time, value, rowid = subject, paired = TRUE)
#' @export
to_long <- function(data, cols, id = NULL, names_to = "time", values_to = "value") {
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  if (missing(cols)) stop("`cols` must name the columns to stack.", call. = FALSE)
  env <- parent.frame()
  cols <- .select_cols(substitute(cols), data, env, "cols")
  id <- .select_cols(substitute(id), data, env, "id")
  .check_columns(data, cols, "cols")
  if (length(cols) < 2L) stop("`cols` must name at least two columns.", call. = FALSE)
  for (a in c("names_to", "values_to"))
    if (!is.character(get(a)) || length(get(a)) != 1L || !nzchar(get(a)))
      stop(sprintf("`%s` must be a string.", a), call. = FALSE)
  d <- data.table::as.data.table(data)
  if (is.null(id)) {
    id <- "id"
    if (id %in% names(d)) stop("`data` already has a column `id`; name it with `id`.", call. = FALSE)
    d[, id := seq_len(.N)]
  } else {
    .check_columns(data, id, "id")
    if (anyDuplicated(d[[id]])) stop("`id` must identify one row per subject.", call. = FALSE)
  }
  clash <- intersect(c(names_to, values_to), setdiff(names(d), cols))
  if (length(clash))
    stop(sprintf("`data` already has a column called %s.", .and(sprintf("`%s`", clash))),
         call. = FALSE)
  keep <- setdiff(names(d), cols)
  out <- data.table::melt(d, id.vars = keep, measure.vars = cols,
                          variable.name = names_to, value.name = values_to,
                          variable.factor = TRUE)
  out[[names_to]] <- factor(as.character(out[[names_to]]), levels = cols)
  data.table::setcolorder(out, c(id, names_to, values_to))
  out[]
}
