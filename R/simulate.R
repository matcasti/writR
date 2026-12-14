#' Simulated data for teaching and checking tests
#'
#' Generate data whose truth you know: groups with a chosen standardized
#' difference between them, or two variables with a chosen correlation. The
#' shape of the errors can be normal, skewed, heavy-tailed or contaminated
#' with outliers, so that students can see when each test works and when it
#' fails, and how the automatic choice of [autest()] reacts.
#'
#' `simulate_groups()` gives group `j` the mean `mean + effect * (j - 1) * sd`,
#' so `effect` is the standardized difference (Cohen's d) between consecutive
#' groups. For repeated measures (`paired = TRUE`) each subject has its own
#' level, and `rho` is the correlation between two measurements of the same
#' subject. Every error distribution is scaled to mean 0 and standard
#' deviation `sd`, so `effect` keeps its meaning across shapes.
#'
#' `simulate_correlation()` draws two standard normal variables with
#' correlation `rho`, then applies the chosen shape: `"skewed"` exponentiates
#' both (log-normal), `"outliers"` moves 5% of the pairs far from the cloud,
#' and `"monotonic"` keeps the ranks but bends the relation (`y` cubed), which
#' rank correlations handle and Pearson's does not.
#'
#' @param n Number of subjects per group (one number, or one per group for
#'   unequal groups), or of pairs for `simulate_correlation()`.
#' @param k Number of groups or occasions. Default `2`.
#' @param effect Standardized difference between consecutive groups. Default
#'   `0.5`.
#' @param mean,sd Mean of the first group and the standard deviation of the
#'   errors. Defaults `50` and `10`.
#' @param paired `TRUE` for repeated measures of the same subjects.
#' @param rho For `simulate_groups()`: correlation between measurements of a
#'   subject (with `paired = TRUE`). For `simulate_correlation()`: the
#'   correlation of the underlying normal variables. Default `0.5`.
#' @param distribution Shape of the errors: `"normal"` (default), `"skewed"`
#'   (exponential), `"heavy"` (t with 3 degrees of freedom) or `"outliers"`
#'   (normal, with 5% of the values drawn with five times the SD). For
#'   `simulate_correlation()`: `"normal"`, `"skewed"`, `"outliers"` or
#'   `"monotonic"`.
#' @param seed Optional random seed, for reproducible data. Your own random
#'   number stream is left as it was.
#'
#' @returns A data frame: `subject`, `group` (a factor) and `y` for
#'   `simulate_groups()`; `x` and `y` for `simulate_correlation()`. The
#'   settings are in `attr(, "truth")`.
#'
#' @seealso The article *Teaching with writR* on the package website, and the
#'   tests to try on the data: [two_sample()], [k_sample()], [corr_test()].
#'
#' @examples
#' d <- simulate_groups(n = 25, effect = 0.8, seed = 1)
#' two_sample(d, group, y)
#'
#' # Skewed data: the automatic choice moves to a rank test
#' s <- simulate_groups(n = 25, effect = 0.8, distribution = "skewed", seed = 1)
#' two_sample(s, group, y)$method
#'
#' # Three occasions of the same subjects
#' r <- simulate_groups(n = 20, k = 3, paired = TRUE, rho = 0.7, seed = 2)
#' k_sample(r, group, y, rowid = subject, paired = TRUE)
#'
#' # A monotonic but curved relation
#' m <- simulate_correlation(40, rho = 0.7, distribution = "monotonic", seed = 3)
#' corr_test(m, x, y)
#' @name simulate
NULL

#' @rdname simulate
#' @export
simulate_groups <- function(n = 30, k = 2, effect = 0.5, mean = 50, sd = 10,
                            paired = FALSE, rho = 0.5, distribution = "normal",
                            seed = NULL) {
  .check_scalar(k, "k", 2, 26)
  k <- as.integer(k)
  if (!is.numeric(n) || anyNA(n) || any(n < 2) || !length(n) %in% c(1L, k))
    stop("`n` must be one number of at least 2, or one per group.", call. = FALSE)
  n <- rep_len(as.integer(n), k)
  if (paired && length(unique(n)) > 1L)
    stop("Repeated measures need the same `n` at every occasion.", call. = FALSE)
  .check_scalar(effect, "effect")
  .check_scalar(mean, "mean")
  .check_scalar(sd, "sd", 0, Inf, lower_open = TRUE)
  .check_flag(paired, "paired")
  .check_scalar(rho, "rho", 0, 1, upper_open = TRUE)
  .check_choice(distribution, "distribution", c("normal", "skewed", "heavy", "outliers"))
  if (!is.null(seed)) {
    restore <- .set_seed(seed)
    on.exit(restore(), add = TRUE)
  }

  mu <- mean + effect * sd * (seq_len(k) - 1L)
  lv <- if (paired) paste0("T", seq_len(k)) else LETTERS[seq_len(k)]
  if (paired) {
    b <- .errors(n[1L], distribution)
    y <- unlist(lapply(seq_len(k), function(j)
      mu[j] + sd * (sqrt(rho) * b + sqrt(1 - rho) * .errors(n[1L], distribution))))
    subject <- rep(sprintf("S%02d", seq_len(n[1L])), k)
  } else {
    y <- unlist(lapply(seq_len(k), function(j) mu[j] + sd * .errors(n[j], distribution)))
    subject <- sprintf("S%02d", seq_len(sum(n)))
  }
  out <- data.frame(subject = factor(subject), group = factor(rep(lv, n), levels = lv),
                    y = round(y, 2))
  attr(out, "truth") <- list(means = stats::setNames(mu, lv), sd = sd, effect = effect,
                             paired = paired, rho = if (paired) rho else NULL,
                             distribution = distribution)
  out
}

#' @rdname simulate
#' @export
simulate_correlation <- function(n = 50, rho = 0.5, distribution = "normal", seed = NULL) {
  .check_scalar(n, "n", 4, Inf)
  .check_scalar(rho, "rho", -1, 1, lower_open = TRUE, upper_open = TRUE)
  .check_choice(distribution, "distribution", c("normal", "skewed", "outliers", "monotonic"))
  if (!is.null(seed)) {
    restore <- .set_seed(seed)
    on.exit(restore(), add = TRUE)
  }
  n <- as.integer(n)
  z1 <- stats::rnorm(n)
  z2 <- rho * z1 + sqrt(1 - rho^2) * stats::rnorm(n)
  if (distribution == "skewed") {
    z1 <- exp(z1)
    z2 <- exp(z2)
  } else if (distribution == "outliers") {
    m <- max(1L, round(0.05 * n))
    i <- sample.int(n, m)
    z1[i] <- z1[i] + sample(c(-1, 1), m, replace = TRUE) * 4
    z2[i] <- z2[i] - sign(z1[i]) * 4
  } else if (distribution == "monotonic") {
    z2 <- z2^3
  }
  out <- data.frame(x = round(z1, 3), y = round(z2, 3))
  attr(out, "truth") <- list(rho = rho, distribution = distribution)
  out
}

#' Standardized errors (mean 0, SD 1) of a given shape.
#' @noRd
.errors <- function(n, distribution) {
  switch(distribution,
         normal = stats::rnorm(n),
         skewed = stats::rexp(n) - 1,
         heavy = stats::rt(n, df = 3) / sqrt(3),
         outliers = {
           e <- stats::rnorm(n)
           bad <- stats::runif(n) < 0.05
           e[bad] <- e[bad] * 5
           e / sqrt(0.95 + 0.05 * 25)
         })
}

#' Set the random seed and return a function that restores the user's
#' random number stream, so that `seed` does not change their session.
#' @noRd
.set_seed <- function(seed) {
  .check_scalar(seed, "seed")
  env <- globalenv()
  had <- exists(".Random.seed", envir = env, inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = env, inherits = FALSE)
  set.seed(seed)
  function() {
    if (had) assign(".Random.seed", old, envir = env)
    else if (exists(".Random.seed", envir = env, inherits = FALSE))
      rm(".Random.seed", envir = env)
  }
}
