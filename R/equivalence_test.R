#' Equivalence test with two one-sided tests (TOST)
#'
#' Tests whether a mean difference is small enough to be ignored: inside the
#' equivalence bounds that you set before seeing the data. A non-significant
#' t-test does not show that two means are equal; an equivalence test can.
#' Two one-sided t-tests check that the difference is above the lower bound
#' and below the upper bound; equivalence is declared when both are
#' significant, which is the same as the \eqn{1 - 2\alpha} confidence interval
#' (90% for alpha = .05) lying inside the bounds.
#'
#' Designs:
#' * one sample (`x = NULL`): the mean of `y` against `test.value`;
#' * paired (`paired = TRUE`): the mean of the paired differences;
#' * two independent groups: Welch's t (default) or Student's t with
#'   `var.equal = TRUE`.
#'
#' With `bounds.type = "d"` the bounds are standardized and multiplied by the
#' standard deviation of the data (the pooled SD for two groups, the SD of the
#' differences for paired data, the SD of `y` for one sample). Bounds in the
#' units of the response (`"raw"`, default) are easier to justify, and are
#' fixed before the data are seen.
#'
#' @inheritParams two_sample
#' @param x Grouping variable with two levels, or `NULL` for a one-sample
#'   test.
#' @param bounds Equivalence bounds: one positive number for symmetric bounds
#'   (`-bounds`, `bounds`), or two numbers (lower, upper).
#' @param bounds.type `"raw"` (default; units of `y`) or `"d"` (standardized,
#'   multiplied by the SD of the data).
#' @param test.value For one sample: the value the mean is compared with.
#'   Default `0`.
#' @param alpha Level of each one-sided test. Default `0.05`, which gives a
#'   90% confidence interval.
#'
#' @returns A [writR result][writR-result] whose `estimate` is the mean
#'   difference with its \eqn{1 - 2\alpha} confidence interval, `statistic`
#'   and `df` are those of the one-sided test with the larger p value, and
#'   `p.value` is that larger p value. `attr(, "info")` holds the bounds, both
#'   one-sided tests and the decision.
#'
#' @seealso [two_sample()] for the usual test of a difference, [plot.writR()]
#'   for the equivalence plot.
#'
#' @references Schuirmann, D. J. (1987). A comparison of the two one-sided
#'   tests procedure and the power approach for assessing the equivalence of
#'   average bioavailability. *Journal of Pharmacokinetics and
#'   Biopharmaceutics*, 15(6), 657-680. \doi{10.1007/BF01068419}
#'
#'   Lakens, D. (2017). Equivalence tests: A practical primer for t tests,
#'   correlations, and meta-analyses. *Social Psychological and Personality
#'   Science*, 8(4), 355-362. \doi{10.1177/1948550617697177}
#'
#' @examples
#' # Are the two supplements equivalent within 3 units of tooth length?
#' eq <- equivalence_test(ToothGrowth, supp, len, bounds = 3)
#' eq
#' plot(eq)
#'
#' # Paired: did the score change less than half a standard deviation?
#' st <- stroop[stroop$time != "post", ]
#' equivalence_test(st, time, score, rowid = subject, paired = TRUE,
#'                  bounds = 0.5, bounds.type = "d")
#' @export
equivalence_test <- function(data, x = NULL, y,
                             rowid = NULL,
                             paired = FALSE,
                             bounds,
                             bounds.type = "raw",
                             test.value = 0,
                             var.equal = FALSE,
                             alpha = 0.05,
                             character.only = FALSE,
                             ...) {
  .check_dots(..., .fn = "equivalence_test")
  if (missing(data)) stop("`data` is missing.", call. = FALSE)
  if (missing(y)) stop("`y` must be given.", call. = FALSE)
  if (missing(bounds)) stop("`bounds` must be given, and set before looking at the data.",
                            call. = FALSE)
  x <- deparser(x, character.only)
  x <- .held_cols(x, match.call()$x, data, parent.frame())
  y <- deparser(y, character.only)
  y <- .held_cols(y, match.call()$y, data, parent.frame())
  rowid <- deparser(rowid, character.only)
  rowid <- .held_cols(rowid, match.call()$rowid, data, parent.frame())
  .check_flag(paired, "paired")
  .check_flag(var.equal, "var.equal")
  .check_choice(bounds.type, "bounds.type", c("raw", "d"))
  .check_scalar(test.value, "test.value")
  .check_scalar(alpha, "alpha", 0, 0.5, lower_open = TRUE, upper_open = TRUE)
  if (!is.numeric(bounds) || !length(bounds) %in% 1:2 || anyNA(bounds))
    stop("`bounds` must be one positive number or two numbers (lower, upper).", call. = FALSE)
  if (length(bounds) == 1L) {
    if (bounds <= 0) stop("A single `bounds` value must be positive.", call. = FALSE)
    bounds <- c(-bounds, bounds)
  }
  if (bounds[1L] >= bounds[2L]) stop("The lower bound must be below the upper bound.", call. = FALSE)

  if (!length(x)) {
    .check_columns(data, y, "y")
    v <- data[[y]]
    .check_response(v, y)
    v <- v[!is.na(v)]
    if (length(v) < 2L) stop("`y` needs at least two non-missing values.", call. = FALSE)
    d <- data.table::data.table(y = v)
    data.table::setattr(d, "removed", .removed(length(data[[y]]) - length(v)))
    est <- mean(v) - test.value
    s <- stats::sd(v)
    se <- s / sqrt(length(v))
    df <- length(v) - 1
    method <- "One-sample TOST equivalence test"
    n <- length(v)
    design <- "one"
  } else {
    d <- clean_data(data, x, y, rowid, paired = paired, character.only = TRUE)
    .check_response(d[[y]], y)
    g <- d[[x]]
    if (nlevels(g) != 2L)
      stop(sprintf("`%s` must have exactly two levels.", x), call. = FALSE)
    y1 <- d[[y]][g == levels(g)[1L]]
    y2 <- d[[y]][g == levels(g)[2L]]
    if (paired) {
      dif <- y1 - y2
      est <- mean(dif)
      s <- stats::sd(dif)
      se <- s / sqrt(length(dif))
      df <- length(dif) - 1
      method <- "Paired TOST equivalence test"
      n <- length(dif)
      design <- "paired"
    } else {
      n1 <- length(y1)
      n2 <- length(y2)
      v1 <- stats::var(y1)
      v2 <- stats::var(y2)
      est <- mean(y1) - mean(y2)
      s <- sqrt(((n1 - 1) * v1 + (n2 - 1) * v2) / (n1 + n2 - 2))
      if (var.equal) {
        se <- s * sqrt(1 / n1 + 1 / n2)
        df <- n1 + n2 - 2
        method <- "Two-sample TOST equivalence test (Student)"
      } else {
        se <- sqrt(v1 / n1 + v2 / n2)
        df <- (v1 / n1 + v2 / n2)^2 / ((v1 / n1)^2 / (n1 - 1) + (v2 / n2)^2 / (n2 - 1))
        method <- "Two-sample TOST equivalence test (Welch)"
      }
      n <- n1 + n2
      design <- "two"
    }
  }
  if (!is.finite(se) || se == 0) stop("The data have no variability.", call. = FALSE)
  raw <- if (bounds.type == "d") bounds * s else bounds

  t_low <- (est - raw[1L]) / se
  t_upp <- (est - raw[2L]) / se
  p_low <- stats::pt(t_low, df, lower.tail = FALSE)
  p_upp <- stats::pt(t_upp, df)
  worst <- if (p_low >= p_upp) "lower" else "upper"
  q <- stats::qt(1 - alpha, df)
  ci <- est + c(-1, 1) * q * se
  conf <- 1 - 2 * alpha

  .new_result("equivalence", y = y, x = if (length(x)) x else NULL,
              statistic = if (worst == "lower") t_low else t_upp, df = df,
              p.value = max(p_low, p_upp), method = method,
              es = list(estimate = est, conf.level = conf, conf.low = ci[1L],
                        conf.high = ci[2L]),
              effectsize = "Mean difference", n_obs = n, data = d,
              info = list(selection = "user", kind = "equivalence", design = design,
                          paired = paired, bounds = raw, bounds.type = bounds.type,
                          bounds.input = bounds, alpha = alpha,
                          test_value = if (design == "one") test.value else NULL,
                          lower = c(t = t_low, p.value = p_low),
                          upper = c(t = t_upp, p.value = p_upp),
                          equivalent = max(p_low, p_upp) < alpha,
                          levels = if (design != "one") levels(d[[x]]) else NULL))
}
