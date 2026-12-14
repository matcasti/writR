# Linear regression ----------------------------------------------------------

test_that("linear_reg() matches lm() for coefficients, intervals and model fit", {
  fit <- linear_reg(clinic, c(sbp_pre, age, arm), sbp_post)
  m <- lm(sbp_post ~ sbp_pre + age + arm, clinic)
  s <- summary(m)
  expect_s3_class(fit, "writR_reg")
  expect_equal(fit$estimate, unname(coef(m)))
  expect_equal(fit$std.error, unname(s$coefficients[, 2]))
  expect_equal(fit$statistic, unname(s$coefficients[, 3]))
  expect_equal(fit$p.value, unname(s$coefficients[, 4]))
  expect_equal(cbind(fit$conf.low, fit$conf.high), unname(confint(m)))
  expect_equal(fit$x, c("(Intercept)", "sbp_pre", "age", "arm [exercise]"))
  f <- attr(fit, "info")$fit
  expect_equal(f$statistic, unname(s$fstatistic[1]))
  expect_equal(c(f$df, f$df.error), unname(s$fstatistic[2:3]))
  expect_equal(f$r2, s$r.squared)
  expect_equal(f$adj.r2, s$adj.r.squared)
  expect_equal(f$aic, AIC(m))
  expect_equal(f$bic, BIC(m))
  expect_identical(attr(fit, "info")$type, "p")
})

test_that("the model test and R squared follow lm() without an intercept", {
  fit <- linear_reg(mtcars, formula = mpg ~ 0 + wt + hp)
  s <- summary(lm(mpg ~ 0 + wt + hp, mtcars))
  f <- attr(fit, "info")$fit
  expect_equal(f$statistic, unname(s$fstatistic[1]))
  expect_equal(f$r2, s$r.squared)
  expect_equal(f$adj.r2, s$adj.r.squared)
})

test_that("standardized coefficients match a refit on standardized variables", {
  fit <- linear_reg(clinic, c(sbp_pre, age, arm), sbp_post)
  m <- lm(scale(sbp_post) ~ scale(sbp_pre) + scale(age) + arm, clinic)
  expect_equal(fit$beta[2:3], unname(coef(m)[2:3]))
  expect_equal(fit$beta[4], unname(coef(lm(sbp_post ~ sbp_pre + age + arm, clinic))[4]) /
                 sd(clinic$sbp_post))
  expect_true(is.na(fit$beta[1]))
  # Powers and interactions are read together, so they have no beta.
  expect_true(all(is.na(linear_reg(mtcars, hp, mpg, degree = 2)$beta)))
})

test_that("the checks match lmtest, car and cooks.distance()", {
  skip_if_not_installed("lmtest")
  skip_if_not_installed("car")
  fit <- linear_reg(clinic, c(sbp_pre, age, activity), sbp_post)
  m <- lm(sbp_post ~ sbp_pre + age + activity, clinic)
  ch <- attr(fit, "assumptions")
  expect_equal(ch[check == "normality", statistic],
               unname(shapiro.test(residuals(m))$statistic))
  bp <- lmtest::bptest(m)
  expect_equal(ch[check == "variance", statistic], unname(bp$statistic))
  expect_equal(ch[check == "variance", p.value], unname(bp$p.value))
  v <- car::vif(m)
  expect_equal(ch[check == "multicollinearity", statistic], max(v[, 1]))
  expect_equal(ch[check == "influence", statistic], max(cooks.distance(m)))
  # No variance inflation factors for models with powers or interactions.
  expect_false("multicollinearity" %in%
                 attr(linear_reg(clinic, formula = sbp_post ~ sbp_pre * arm), "assumptions")$check)
})

test_that("HC3 standard errors match sandwich, and type = 'auto' picks them when needed", {
  skip_if_not_installed("sandwich")
  skip_if_not_installed("lmtest")
  set.seed(3)
  d <- data.frame(x = runif(300, 0, 10))
  d$y <- 2 + 0.5 * d$x + rnorm(300, sd = 0.2 + 0.4 * d$x)
  m <- lm(y ~ x, d)
  hc3 <- sqrt(diag(sandwich::vcovHC(m, type = "HC3")))
  auto <- linear_reg(d, x, y)
  expect_identical(attr(auto, "info")$type, "r")
  expect_equal(auto$std.error, unname(hc3))
  expect_match(auto$method[1], "HC3")
  w <- lmtest::waldtest(m, vcov = sandwich::vcovHC(m, type = "HC3"), test = "F")
  expect_equal(attr(auto, "info")$fit$statistic, w$F[2])
  expect_identical(attr(linear_reg(d, x, y, type = "p"), "info")$type, "p")
  expect_equal(linear_reg(clinic, sbp_pre, sbp_post, type = "r")$std.error,
               unname(sqrt(diag(sandwich::vcovHC(lm(sbp_post ~ sbp_pre, clinic),
                                                 type = "HC3")))))
})

test_that("polynomials, formulas and missing values", {
  expect_equal(linear_reg(mtcars, hp, mpg, degree = 3)$estimate,
               unname(coef(lm(mpg ~ hp + I(hp^2) + I(hp^3), mtcars))))
  expect_equal(linear_reg(mtcars, hp, mpg, degree = 2)$x, c("(Intercept)", "hp", "hp^2"))
  fit <- linear_reg(clinic, formula = sbp_post ~ sbp_pre * arm)
  expect_equal(fit$estimate, unname(coef(lm(sbp_post ~ sbp_pre * arm, clinic))))
  expect_match(fit$x[4], "sbp_pre .* arm \\[exercise\\]")
  d <- clinic
  d$age[1:3] <- NA
  fit <- linear_reg(d, c(sbp_pre, age), sbp_post)
  expect_identical(fit$n_obs[1], 117L)
  expect_identical(attr(fit, "info")$removed$n, 3L)
  expect_match(methods_text(fit, software = FALSE)$text, "left out")
})

test_that("linear_reg() explains what is wrong", {
  expect_error(linear_reg(clinic, x = sbp_pre), "response")
  expect_error(linear_reg(clinic, sbp_pre, arm), "numeric")
  expect_error(linear_reg(clinic, sbp_pre, sbp_pre), "also be a predictor")
  expect_error(linear_reg(clinic, formula = sbp_post ~ nope), "nope")
  expect_error(linear_reg(clinic, formula = ~ sbp_pre), "two-sided")
  d <- clinic
  d$twice <- 2 * d$sbp_pre
  expect_error(linear_reg(d, c(sbp_pre, twice), sbp_post), "collinear")
  expect_error(linear_reg(clinic, sbp_pre, sbp_post, type = "np"), "rank-based")
  expect_error(linear_reg(clinic, sbp_pre, sbp_post, degree = 1.5), "whole number")
  expect_warning(linear_reg(clinic, sbp_pre, sbp_post, conf.levl = 0.9), "conf.level")
})

test_that("results and methods describe the model", {
  fit <- linear_reg(clinic, c(sbp_pre, age, arm), sbp_post)
  txt <- results_text(fit)
  expect_match(txt[1], "explained 82.1% of its variance, F\\(3, 116\\)")
  expect_match(txt[2], "sbp_post increased by 1.09 per unit of sbp_pre, holding")
  expect_match(txt[3], "age was not significantly associated")
  expect_match(txt[4], "8.33 lower with arm exercise than with control")
  mt <- methods_text(fit, software = FALSE)
  expect_match(mt$text, "ordinary least squares")
  expect_match(mt$text, "Breusch-Pagan")
  expect_true(any(grepl("Koenker", mt$references)))
  expect_true(any(grepl("Cook", mt$references)))
  expect_equal(nrow(report_table(fit)), 4L)
  expect_match(lablr(fit)$full[2], "^t\\(116\\) = 21.91, p < .001, b = 1.09, 95% CI")
  # Small coefficients keep two significant digits.
  expect_match(lablr(linear_reg(mtcars, hp, mpg, degree = 2))$es[3], "b = 0.00042")
  auto <- methods_text(linear_reg(clinic, sbp_pre, sbp_post, type = "r"), software = FALSE)
  expect_match(auto$text, "HC3")
  expect_true(any(grepl("Long", auto$references)))
})

test_that("plots show the fitted line, lines by group or the coefficients", {
  p <- plot(linear_reg(clinic, sbp_pre, sbp_post))
  expect_s3_class(p, "ggplot")
  expect_match(p$labels$title, "Fitted line")
  p <- plot(linear_reg(clinic, formula = sbp_post ~ sbp_pre * arm))
  expect_identical(p$labels$colour, "arm")
  p <- plot(linear_reg(clinic, c(sbp_pre, age, arm), sbp_post))
  expect_match(p$labels$title, "Standardized coefficients")
  set.seed(1)
  big <- data.frame(x = rnorm(6000))
  big$y <- big$x + rnorm(6000)
  p <- plot(linear_reg(big, x, y))
  expect_match(p$labels$caption, "5000 of the 6,000")
})

# Nonlinear regression -------------------------------------------------------

test_that("nonlinear_reg() matches nls() for every built-in curve", {
  tr <- Puromycin[Puromycin$state == "treated", ]
  run1 <- DNase[DNase$Run == 1, ]
  cases <- list(
    list(nonlinear_reg(tr, conc, rate, model = "michaelis-menten"),
         nls(rate ~ SSmicmen(conc, Vm, K), tr)),
    list(nonlinear_reg(run1, conc, density, model = "logistic"),
         nls(density ~ SSlogis(log(conc), Asym, xmid, scal), run1)),
    list(nonlinear_reg(Loblolly, age, height, model = "asymptotic", type = "p"),
         nls(height ~ SSasymp(age, Asym, R0, lrc), Loblolly)),
    list(nonlinear_reg(run1, conc, density, model = "gompertz"),
         nls(density ~ SSgompertz(conc, Asym, b2, b3), run1)),
    list(nonlinear_reg(mtcars, hp, mpg, model = "exponential"),
         nls(mpg ~ a * exp(b * hp), mtcars, start = list(a = 30, b = -0.005))),
    list(nonlinear_reg(mtcars, hp, mpg, model = "power"),
         nls(mpg ~ a * hp^b, mtcars, start = list(a = 100, b = -0.5)))
  )
  # The logistic case is fitted on conc, not log(conc), so refit the reference.
  cases[[2]][[2]] <- nls(density ~ SSlogis(conc, Asym, xmid, scal), run1)
  for (cs in cases) {
    fit <- cs[[1]]
    m <- cs[[2]]
    s <- summary(m)$coefficients
    expect_equal(fit$estimate, unname(s[, 1]), tolerance = 1e-5)
    expect_equal(fit$std.error, unname(s[, 2]), tolerance = 1e-4)
    expect_equal(attr(fit, "info")$fit$aic, AIC(m), tolerance = 1e-6)
    expect_equal(attr(fit, "info")$fit$bic, BIC(m), tolerance = 1e-6)
  }
})

test_that("a custom curve with starting values gives the same fit", {
  tr <- Puromycin[Puromycin$state == "treated", ]
  a <- nonlinear_reg(tr, conc, rate, model = "michaelis-menten")
  b <- nonlinear_reg(tr, formula = rate ~ Vm * conc / (K + conc), start = c(Vm = 200, K = 0.1))
  expect_equal(b$estimate, a$estimate, tolerance = 1e-5)
  expect_equal(b$x, c("Vm", "K"))
  expect_true(all(is.na(b$description)))
  expect_match(results_text(b)[2], "The parameter Vm was 212.68")
})

test_that("Wald intervals and HC3 standard errors of a nonlinear model", {
  tr <- Puromycin[Puromycin$state == "treated", ]
  fit <- nonlinear_reg(tr, conc, rate, model = "michaelis-menten", type = "r")
  m <- nls(rate ~ SSmicmen(conc, Vm, K), tr)
  J <- m$m$gradient()
  XtXi <- solve(crossprod(J))
  h <- rowSums((J %*% XtXi) * J)
  e <- residuals(m)
  V <- XtXi %*% crossprod(J * (e / (1 - h))) %*% XtXi
  expect_equal(fit$std.error, unname(sqrt(diag(V))), tolerance = 1e-6)
  q <- qt(0.975, 10)
  expect_equal(fit$conf.low, fit$estimate - q * fit$std.error)
  expect_match(fit$method[1], "HC3")
})

test_that("nonlinear_reg() writes, describes and plots the curve", {
  tr <- Puromycin[Puromycin$state == "treated", ]
  fit <- nonlinear_reg(tr, conc, rate, model = "michaelis-menten")
  txt <- results_text(fit)
  expect_match(txt[1], "A Michaelis-Menten curve fitted rate on conc")
  expect_match(txt[3], "K, the x at half the asymptote, was 0.064, 95% CI \\[0.046, 0.083\\]")
  mt <- methods_text(fit, software = FALSE)
  expect_match(mt$text, "nonlinear least squares")
  expect_true(any(grepl("Bates", mt$references)))
  p <- plot(fit)
  expect_s3_class(p, "ggplot")
  expect_match(p$labels$title, "Fitted curve")
  expect_identical(lablr(fit)$es[2], "K = 0.064")
})

test_that("nonlinear_reg() explains what is wrong", {
  expect_error(nonlinear_reg(mtcars, hp, mpg, model = "logistc"), "logistic")
  expect_error(nonlinear_reg(mtcars, formula = mpg ~ a * exp(b * hp)), "start")
  expect_error(nonlinear_reg(mtcars, formula = mpg ~ a * exp(b * hp), start = c(a = 30)),
               "no value for b")
  expect_error(nonlinear_reg(mtcars, formula = mpg ~ a * exp(b * hp),
                             start = c(a = 30, b = 0, c = 1)), "c in `start`")
  expect_error(nonlinear_reg(mtcars, hp, mpg, start = c(a = 1)), "Asym")
  d <- data.frame(x = 1:10, y = c(-1, 2:10))
  expect_error(nonlinear_reg(d, x, y, model = "exponential"), "starting values")
  expect_error(nonlinear_reg(mtcars, hp, mpg, model = "michaelis-menten",
                             start = c(Vm = -1e6, K = -1e6)), "could not be fitted")
})

# Model comparison -----------------------------------------------------------

test_that("compare_models() matches anova() and computes Akaike weights", {
  l1 <- linear_reg(mtcars, hp, mpg)
  l2 <- linear_reg(mtcars, hp, mpg, degree = 2)
  ex <- nonlinear_reg(mtcars, hp, mpg, model = "exponential")
  cmp <- compare_models(line = l1, quadratic = l2, exponential = ex)
  expect_s3_class(cmp, "writR_models")
  a <- anova(attr(l1, "model"), attr(l2, "model"))
  expect_equal(cmp$statistic[2], a$F[2])
  expect_equal(cmp$p.value[2], a$`Pr(>F)`[2])
  expect_true(is.na(cmp$statistic[1]) && is.na(cmp$statistic[3]))
  aic <- c(AIC(attr(l1, "model")), AIC(attr(l2, "model")), AIC(attr(ex, "model")))
  w <- exp(-(aic - min(aic)) / 2)
  expect_equal(cmp$weight, w / sum(w))
  expect_equal(sum(cmp$weight), 1)
  txt <- results_text(cmp)
  expect_match(txt[1], "quadratic \\(hp \\+ hp\\^2\\) had the lowest AIC")
  expect_match(txt[2], "Quadratic fitted significantly better than line, F\\(1, 29\\)")
  expect_true(any(grepl("Burnham", methods_text(cmp, software = FALSE)$references)))
  expect_s3_class(plot(cmp), "ggplot")
  expect_equal(nrow(report_table(cmp)), 3L)
  # Models of several predictors are plotted by their distance from the best.
  cmp2 <- compare_models(linear_reg(clinic, sbp_pre, sbp_post),
                         linear_reg(clinic, c(sbp_pre, arm), sbp_post))
  expect_identical(cmp2$x, c("Model 1", "Model 2"))
  expect_match(plot(cmp2)$labels$title, "Distance")
})

test_that("compare_models() explains what is wrong", {
  l1 <- linear_reg(mtcars, hp, mpg)
  expect_error(compare_models(l1), "two or more")
  expect_error(compare_models(l1, lm(mpg ~ hp, mtcars)), "linear_reg")
  expect_error(compare_models(l1, linear_reg(mtcars, hp, qsec)), "same response")
  expect_error(compare_models(a = l1, a = l1), "different name")
})

# Large data ------------------------------------------------------------------

test_that("large data are handled without n-by-n matrices", {
  set.seed(9)
  n <- 2e5
  d <- data.frame(x = rnorm(n), g = factor(sample(c("a", "b", "c"), n, TRUE)))
  d$y <- 1 + d$x + as.integer(d$g) + rnorm(n)
  fit <- linear_reg(d, c(x, g), y)
  expect_equal(fit$estimate, unname(coef(lm(y ~ x + g, d))))
  expect_match(attr(fit, "assumptions")[check == "normality", note], "5000")
  d$z <- 10 / (1 + exp(-d$x / 0.5)) + rnorm(n, sd = 0.2)
  nl <- nonlinear_reg(d, x, z)
  expect_equal(nl$estimate, c(10, 0, 0.5), tolerance = 0.01)
})

test_that("models go into write_report()", {
  skip_if_not(rmarkdown::pandoc_available())
  l1 <- linear_reg(mtcars, hp, mpg)
  l2 <- linear_reg(mtcars, hp, mpg, degree = 2)
  f <- tempfile(fileext = ".md")
  write_report(Line = l1, compare_models(l1, l2), file = f, overwrite = TRUE)
  txt <- paste(readLines(f), collapse = "\n")
  expect_match(txt, "ordinary least squares")
  expect_match(txt, "Comparison of models of mpg")
  expect_match(txt, "Burnham")
})
