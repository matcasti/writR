#' Format p values in APA style
#'
#' Turns p values into the text APA style asks for: the exact value with
#' three decimals and no leading zero (`"= .014"`), or `"< .001"` when the
#' value is smaller than that. A value that rounds to one is shown as
#' `"> .999"`.
#'
#' @param p Numeric vector of p values, between 0 and 1.
#' @param digits Number of decimals (default 3, as APA style recommends).
#' @param relation Logical. If `TRUE` (default) the result starts with its
#'   relation sign (`"= "`, `"< "` or `"> "`), ready to follow a `p`.
#'
#' @returns A character vector of the same length as `p`, with `NA` where
#'   `p` is missing.
#'
#' @seealso [lablr()], which uses it to write the inline result, and
#'   [cent_disp()] for descriptive statistics.
#'
#' @references American Psychological Association (2020). *Publication manual
#'   of the American Psychological Association* (7th ed.).
#'   \doi{10.1037/0000165-000}
#'
#' @examples
#' style_p(c(0.5, 0.0491, 0.0001))
#' style_p(0.0491, relation = FALSE)
#' paste0("p ", style_p(0.0491))
#' @export
style_p <- function(p, digits = 3, relation = TRUE) {
  .check_scalar(digits, "digits", 1, 10)
  .check_flag(relation, "relation")
  if (!is.numeric(p)) stop("`p` must be numeric.", call. = FALSE)
  if (any(p < 0 | p > 1, na.rm = TRUE))
    stop("`p` must be between 0 and 1.", call. = FALSE)
  limit <- 10^-digits
  value <- .drop_zero(formatC(round(p, digits), format = "f", digits = digits))
  out <- paste0("= ", value)
  out[p > 1 - limit / 2] <- paste0("> ", .drop_zero(formatC(1 - limit, format = "f", digits = digits)))
  out[p < limit] <- paste0("< ", .drop_zero(formatC(limit, format = "f", digits = digits)))
  out[is.na(p)] <- NA_character_
  if (!relation) out <- sub("^= ", "", out)
  out
}

#' @rdname style_p
#' @param k Number of decimals. Old name of `digits`.
#' @description `style.p()` is the name used up to version 1; it still works
#'   and calls `style_p()`.
#' @export
style.p <- function(p, k = 3) {
  lifecycle::deprecate_soft("2.0.0", "style.p()", "style_p()")
  style_p(p, digits = k)
}

#' Fixed decimals, with "-0.00" shown as "0.00".
#' @noRd
.fmt <- function(x, digits = 2) {
  out <- formatC(round(x, digits), format = "f", digits = digits)
  out <- sub("^-(0\\.0*)$", "\\1", out)
  out[is.na(x)] <- NA_character_
  out
}

#' Drop the leading zero of a number that cannot exceed one (APA style).
#' @noRd
.drop_zero <- function(s) sub("^(-?)0\\.", "\\1.", s)

#' Degrees of freedom: whole numbers as integers, others with two decimals.
#' @noRd
.fmt_df <- function(df) {
  vapply(df, function(d) {
    if (is.na(d)) return(NA_character_)
    # A df that rounds to a whole number at two decimals is shown as one.
    if (abs(d - round(d)) < 0.005) format(round(d), scientific = FALSE) else .fmt(d, 2)
  }, character(1))
}
