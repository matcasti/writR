# Messy data that users really have: missing values, infinite values, blank
# labels, groups that vanish, factors left with one level. Every function must
# either give a finite result that its methods can print and report, or stop
# with a clear message of its own (an error with no call, as writR raises them).

expect_clear_error <- function(expr, regexp = NULL) {
  err <- tryCatch({ expr; NULL }, error = function(e) e)
  expect_s3_class(err, "error")
  expect_null(conditionCall(err))
  if (!is.null(regexp)) expect_match(conditionMessage(err), regexp)
  invisible(err)
}

expect_usable <- function(r) {
  expect_false(inherits(r, "error"))
  expect_no_error(utils::capture.output(print(r)))
  expect_no_error(lablr(r))
  expect_no_error(results_text(r))
  est <- tryCatch(as.data.frame(r)$estimate, error = function(e) NULL)
  if (length(est)) expect_false(any(is.nan(est) | is.infinite(est)))
  invisible(r)
}

edge_base <- clinic[, c("id", "arm", "sex", "activity", "age", "bmi", "steps")]

edge_calls <- list(
  one_sample  = function(d) one_sample(d, bmi, test.value = 28),
  two_sample  = function(d) two_sample(d, arm, bmi),
  k_sample    = function(d) k_sample(d, activity, bmi),
  pairwise    = function(d) pairwise_test(d, activity, bmi),
  pairs_two   = function(d) pairs_two_sample(d, activity, bmi),
  contingency = function(d) contingency(d, arm, activity),
  equivalence = function(d) equivalence_test(d, arm, bmi, bounds = c(-2, 2)),
  aov_r       = function(d) aov_r(d, bmi, between = c(arm, sex)),
  desc_table  = function(d) desc_table(d, c(age, bmi, steps), by = arm),
  table_one   = function(d) table_one(d, arm, c(age, bmi, activity)),
  test_many   = function(d) test_many(d, arm, c(age, bmi, steps)),
  corr_test   = function(d) corr_test(d, age, bmi),
  corr_matrix = function(d) corr_matrix(d, c(age, bmi, steps)),
  linear_reg  = function(d) linear_reg(d, c(age, arm), bmi),
  assumptions = function(d) check_assumptions(d, activity, bmi)
)

run_edge <- function(d) {
  for (fn in names(edge_calls)) {
    r <- suppressWarnings(tryCatch(edge_calls[[fn]](d), error = function(e) e))
    if (inherits(r, "error")) {
      expect(is.null(conditionCall(r)),
             sprintf("%s gave an unclear error: %s", fn, conditionMessage(r)))
    } else if (!fn %in% c("desc_table", "table_one", "assumptions")) {
      expect_usable(r)
    }
  }
}

test_that("scattered missing values give finite, reportable results everywhere", {
  d <- edge_base
  d$bmi[c(2, 9, 17, 33, 48, 70)] <- NA
  d$age[c(5, 40)] <- NA
  d$arm[c(4, 61)] <- NA
  d$activity[c(3, 77)] <- NA
  for (fn in names(edge_calls)) {
    r <- suppressWarnings(edge_calls[[fn]](d))
    if (!fn %in% c("desc_table", "table_one", "assumptions")) expect_usable(r)
  }
})

test_that("infinite, constant, text and one-group data stop with clear messages", {
  d <- edge_base; d$bmi[5] <- Inf; run_edge(d)
  expect_clear_error(desc_table(d, c(age, bmi), by = arm), "infinite")
  expect_clear_error(check_assumptions(d, activity, bmi), "infinite")
  d <- edge_base; d$bmi[5] <- NaN; run_edge(d)
  d <- edge_base; d$bmi <- 30; run_edge(d)
  d <- edge_base; d$bmi <- as.character(d$bmi); run_edge(d)
  d <- edge_base; d$arm <- factor(rep("control", nrow(d))); run_edge(d)
  run_edge(edge_base[c(1:3, 61:63), ])
})

test_that("blank group labels count as missing, not as a group", {
  d <- edge_base
  d$activity <- as.character(d$activity)
  d$activity[1:3] <- c("", " ", "")
  run_edge(d)
  r <- pairwise_test(d, activity, bmi)
  expect_false(any(c("", " ") %in% c(r$group1, r$group2)))
  expect_false(anyNA(r$group1))
  expect_usable(r)
  expect_usable(pairs_two_sample(d, activity, bmi))
  expect_equal(nlevels(clean_data(d, activity, bmi)$activity), 3L)
})

test_that("a group left without values of y is named, not dropped silently", {
  d <- edge_base
  d$bmi[d$activity == "high"] <- NA
  expect_warning(r <- k_sample(d, activity, bmi), "high")
  expect_usable(r)
  expect_warning(clean_data(d, activity, bmi), "left out")
})

test_that("a group with one value and an empty factor level are handled", {
  d <- edge_base
  d$activity[which(d$activity == "high")[-1]] <- "low"
  run_edge(d)
  d <- edge_base
  d$activity <- factor(as.character(d$activity), levels = c(levels(d$activity), "none"))
  run_edge(d)
  expect_usable(k_sample(d, activity, bmi))
})

test_that("models with a factor left at one level explain which one", {
  d <- edge_base
  d$sex[d$arm == "control"] <- NA
  expect_clear_error(aov_r(d, bmi, between = c(arm, sex)), "single level")
  expect_clear_error(linear_reg(d, c(arm, sex), bmi), "arm")
})

test_that("blank or missing subject ids do not break repeated-measures ANOVA", {
  d <- data.frame(subject = rep(sprintf("s%02d", 1:12), each = 3),
                  group = rep(c("a", "b"), each = 18),
                  time = rep(c("t1", "t2", "t3"), 12))
  set.seed(4)
  d$score <- 10 + as.integer(factor(d$time)) + rnorm(36)
  d$subject[c(1, 5)] <- ""
  r <- suppressWarnings(aov_r(d, score, between = group, within = time, rowid = subject))
  expect_usable(r)
  d$subject[c(1, 5)] <- NA
  expect_usable(suppressWarnings(aov_r(d, score, between = group, within = time, rowid = subject)))
})

test_that("paired contingency tables explain misuse and edge cases", {
  long <- data.frame(time = rep(c("t1", "t2", "t3"), 10), hi = rep(c(TRUE, FALSE), 15))
  expect_clear_error(contingency(long, time, hi, paired = TRUE), "measured twice")
  same <- data.frame(a = c(TRUE, TRUE, FALSE, FALSE), b = c(TRUE, TRUE, FALSE, FALSE))
  expect_clear_error(contingency(same, a, b, paired = TRUE), "changed category")
  # Bowker's test with an empty pair of off-diagonal cells stays finite
  lv <- c("low", "mid", "high")
  w <- data.frame(a = factor(c(rep("low", 6), rep("mid", 6), rep("high", 6)), levels = lv),
                  b = factor(c("mid", "mid", "mid", "low", "low", "low",
                               "mid", "mid", "low", "mid", "mid", "mid",
                               "high", "high", "high", "high", "high", "high"), levels = lv))
  r <- suppressWarnings(contingency(w, a, b, paired = TRUE))
  expect_true(is.finite(r$statistic))
  expect_usable(r)
})

test_that("results_text copes with missing p values", {
  r <- pairwise_test(edge_base, activity, bmi)
  r$p.value[1] <- NA
  expect_no_error(results_text(r))
})

test_that("paired designs drop incomplete subjects and stay reportable", {
  set.seed(7)
  d <- data.frame(subject = rep(sprintf("s%02d", 1:15), each = 3),
                  time = rep(c("t1", "t2", "t3"), 15))
  d$score <- 10 + as.integer(factor(d$time)) + rnorm(45)
  d$score[c(2, 10, 31)] <- NA
  d$subject[c(4, 5)] <- c("", NA)
  for (t in c("p", "np")) {
    expect_usable(suppressWarnings(k_sample(d, time, score, rowid = subject, paired = TRUE, type = t)))
    expect_usable(suppressWarnings(pairwise_test(d, time, score, rowid = subject, paired = TRUE, type = t)))
  }
  d2 <- d[d$time != "t3", ]
  expect_usable(suppressWarnings(two_sample(d2, time, score, rowid = subject, paired = TRUE)))
  d$score[4] <- Inf
  expect_clear_error(k_sample(d, time, score, rowid = subject, paired = TRUE), "infinite")
})

test_that("mixed_reg names a predictor left with one level", {
  set.seed(1)
  d <- data.frame(s = rep(1:10, each = 3), g = rep(c("a", "b"), each = 15), x = rnorm(30))
  d$y <- d$x + rnorm(30)
  d$g[d$g == "b"] <- NA
  expect_clear_error(mixed_reg(d, c(x, g), y, group = s), "`g`")
})
