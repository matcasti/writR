#' Descriptive statistics for several variables, by group
#'
#' Summarises every variable of `vars`, overall or for each level of `by`.
#' Numeric variables get the number of values and missing values, mean, SD,
#' median, interquartile range, minimum, maximum and the text of
#' [cent_disp()]; categorical variables (factor, character or logical) get the
#' count and percentage of each level, with percentages of the non-missing
#' values.
#'
#' @param data A data frame.
#' @param vars The columns to describe, with or without quotes:
#'   `c(age, bmi)`, `c("age", "bmi")` or a range such as `age:bmi`.
#'   Defaults to every column except `by` and identifiers (text columns, or
#'   columns named `id`, with a different value in each row).
#' @param by A grouping column, with or without quotes, or `NULL` (default)
#'   for no grouping.
#' @param type How the `text` column describes numeric variables: `"auto"`
#'   (default; mean and SD when the Shapiro-Wilk test does not reject
#'   normality in any group, median and IQR otherwise, the same for every
#'   group of a variable), `"p"`, `"np"` or `"r"`. See [cent_disp()].
#' @param digits Decimals of the `text` column. Default `1`.
#' @param lang Language of the `text` column (`M`, `SD` or `M`, `DE`) and of
#'   the group of all rows: `"en"` (default) or `"es"`. See [writR-lang].
#' @param character.only `TRUE` to give `vars` and `by` as strings held in
#'   variables; names with or without quotes are read either way.
#' @param ... Not used; misspelled arguments are reported.
#'
#' @returns A `writR_desc` table (a `data.table`) with one row per variable
#'   (and level, for categorical variables) and group: `variable`, `level`,
#'   `group`, `n`, `missing`, `mean`, `sd`, `median`, `iqr`, `min`, `max`,
#'   `percent` and `text`. [plot()] draws the numeric variables.
#'
#' @seealso [table_one()] for a table of groups with tests, [cent_disp()] for
#'   one vector.
#'
#' @examples
#' desc_table(iris, by = "Species")
#'
#' # Categorical and numeric variables together
#' desc_table(clinic, c("age", "sex", "steps"), by = "arm")
#' @export
desc_table <- function(data, vars = NULL, by = NULL, type = "auto", digits = 1,
                       lang = getOption("writR.lang", "en"), character.only = FALSE, ...) {
  .check_dots(..., .fn = "desc_table")
  if (missing(data) || !is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  .check_flag(character.only, "character.only")
  .use_lang(lang)
  env <- parent.frame()
  if (!character.only) {
    by <- .select_cols(substitute(by), data, env, "by")
    vars <- .select_cols(substitute(vars), data, env, "vars")
  }
  if (!is.null(by)) .check_columns(data, by, "by")
  skipped <- NULL
  if (is.null(vars)) {
    vars <- .default_vars(data, by)
    skipped <- attr(vars, "skipped")
    vars <- as.vector(vars)
  }
  if (!is.character(vars) || !length(vars)) stop("`vars` must name columns of `data`.", call. = FALSE)
  .check_columns(data, vars, "vars")
  type <- .resolve_type(type)
  .check_scalar(digits, "digits", 0, 10)

  g <- if (is.null(by)) factor(rep(.tr("All", "Total"), nrow(data))) else droplevels(.blank_as_na(data[[by]]))
  keep <- !is.na(g)
  rows <- lapply(vars, function(v) {
    val <- data[[v]][keep]
    gg <- g[keep]
    if (is.numeric(val)) .desc_numeric(v, .check_numeric(val, v), gg, type, digits)
    else if (is.factor(val) || is.character(val) || is.logical(val)) .desc_categorical(v, val, gg)
    else stop(sprintf("`%s` is neither numeric nor categorical.", v), call. = FALSE)
  })
  res <- data.table::rbindlist(rows, fill = TRUE)
  data.table::setattr(res, "info", list(vars = vars, by = by, kind = "desc", skipped = skipped))
  data.table::setattr(res, "class", c("writR_desc", class(res)))
  res[]
}

#' Rows of a numeric variable.
#' @noRd
.desc_numeric <- function(v, val, g, type, digits) {
  if (type == "auto") {
    normal <- all(vapply(split(val, g), function(s) is_normal(s[!is.na(s)]), NA))
    type <- if (normal) "p" else "np"
  }
  data.table::rbindlist(lapply(levels(g), function(l) {
    s <- val[g == l]
    o <- s[!is.na(s)]
    has <- length(o) > 0L
    data.table::data.table(
      variable = v, level = NA_character_, group = l, n = length(o),
      missing = sum(is.na(s)),
      mean = if (has) mean(o) else NA_real_,
      sd = if (length(o) > 1L) stats::sd(o) else NA_real_,
      median = if (has) stats::median(o) else NA_real_,
      iqr = if (has) stats::IQR(o) else NA_real_,
      min = if (has) min(o) else NA_real_,
      max = if (has) max(o) else NA_real_,
      percent = NA_real_,
      text = if (length(o) > 1L) cent_disp(o, type = type, k = digits, markdown = FALSE)
             else NA_character_)
  }))
}

#' Rows of a categorical variable (one per level).
#' @noRd
.desc_categorical <- function(v, val, g) {
  val <- factor(val)
  tab <- table(val, g)
  miss <- tapply(is.na(val), g, sum)
  tot <- colSums(tab)
  out <- data.table::as.data.table(as.data.frame(tab, stringsAsFactors = FALSE))
  data.table::setnames(out, c("level", "group", "n"))
  out[, variable := v]
  out[, missing := as.integer(miss[group])]
  out[, percent := ifelse(tot[group] > 0, 100 * n / tot[group], NA_real_)]
  out[, text := sprintf("%d (%s%%)", n, formatC(percent, format = "f", digits = 1))]
  out[, c("variable", "level", "group", "n", "missing", "percent", "text"), with = FALSE]
}

variable <- group <- percent <- text <- level <- n <- NULL

#' @rdname desc_table
#' @param x A `writR_desc` table.
#' @export
print.writR_desc <- function(x, ...) {
  .check_dots(..., .fn = "print")
  if (!all(c("variable", "level", "group", "n", "missing", "text") %in% names(x)))
    return(NextMethod())
  by <- attr(x, "info")$by
  cat("<writR> Descriptive statistics", if (!is.null(by)) paste("by", by), "\n")
  out <- data.frame(variable = x$variable,
                    level = ifelse(is.na(x$level), "", x$level),
                    group = x$group, n = x$n, missing = x$missing, text = x$text)
  if (is.null(by)) out$group <- NULL
  if (all(out$level == "")) out$level <- NULL
  print(out, row.names = FALSE)
  .skipped_note(attr(x, "info")$skipped)
  invisible(x)
}

#' @rdname desc_table
#' @param title,subtitle Plot labels.
#' @export
plot.writR_desc <- function(x, title = NULL, subtitle = NULL, ...) {
  .plot_symbols()
  .check_dots(..., .fn = "plot")
  d <- as.data.frame(x)[is.na(x$level) & !is.na(x$mean), ]
  if (!nrow(d)) stop("There are no numeric variables to plot.", call. = FALSE)
  col <- writr_colors()
  d$lo <- d$mean - ifelse(is.na(d$sd), 0, d$sd)
  d$hi <- d$mean + ifelse(is.na(d$sd), 0, d$sd)
  ggplot2::ggplot(d, ggplot2::aes(x = .data$group, y = .data$mean)) +
    ggplot2::geom_linerange(ggplot2::aes(ymin = .data$lo, ymax = .data$hi),
                            colour = col[["light"]], linewidth = 2.5) +
    ggplot2::geom_point(colour = col[["main"]], size = 3) +
    ggplot2::facet_wrap(~ variable, scales = "free_y",
                        labeller = ggplot2::as_labeller(function(v) .lab_name(v, NULL))) +
    ggplot2::labs(x = .lab_name(attr(x, "info")$by, NULL), y = paste("Mean", .sym("\u00b1", "+/-"), "SD"),
                  title = title %||% "Descriptive statistics", subtitle = subtitle) +
    .writr_theme()
}
