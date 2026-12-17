# Linear mixed models ----------------------------------------------------------

sleep <- lme4::sleepstudy

test_that("mixed_reg() matches lmerTest for coefficients, df, tests and intervals", {
  fit <- mixed_reg(sleep, Days, Reaction, group = Subject, random = "slope")
  m <- lmerTest::lmer(Reaction ~ Days + (1 + Days | Subject), sleep)
  s <- coef(summary(m))
  expect_s3_class(fit, "writR_reg")
  expect_equal(fit$x, c("(Intercept)", "Days"))
  expect_equal(fit$estimate, unname(s[, "Estimate"]))
  expect_equal(fit$std.error, unname(s[, "Std. Error"]))
  expect_equal(fit$df, unname(s[, "df"]))
  expect_equal(fit$statistic, unname(s[, "t value"]))
  expect_equal(fit$p.value, unname(s[, "Pr(>|t|)"]))
  q <- qt(0.975, s[, "df"])
  expect_equal(fit$conf.low, unname(s[, "Estimate"] - q * s[, "Std. Error"]))
  expect_equal(fit$conf.high, unname(s[, "Estimate"] + q * s[, "Std. Error"]))
  a <- anova(m)
  f <- attr(fit, "info")$fit
  expect_equal(f$statistic, a[["F value"]])
  expect_equal(c(f$df, f$df.error), c(a$NumDF, a$DenDF))
  expect_equal(f$aic, AIC(m))
  expect_equal(f$bic, BIC(m))
  expect_equal(f$sigma, sigma(m))
  expect_identical(fit$method[1], "Linear mixed model (Satterthwaite df)")
})

test_that("R squared and ICC match the published values and their definitions", {
  fit <- mixed_reg(sleep, Days, Reaction, group = Subject, random = "slope")
  f <- attr(fit, "info")$fit
  # Values reported for this model by the performance package.
  expect_equal(round(c(f$r2, f$r2c, f$icc), 3), c(0.279, 0.799, 0.722))
  # Random intercepts: R2 and ICC from the variance components directly.
  ri <- mixed_reg(stroop, c(time, gender), score, group = subject)
  m <- lme4::lmer(score ~ time + gender + (1 | subject), stroop)
  vf <- var(drop(model.matrix(m) %*% lme4::fixef(m)))
  vu <- as.numeric(lme4::VarCorr(m)$subject)
  s2 <- sigma(m)^2
  g <- attr(ri, "info")$fit
  expect_equal(g$r2, vf / (vf + vu + s2))
  expect_equal(g$r2c, (vf + vu) / (vf + vu + s2))
  expect_equal(g$icc, vu / (vu + s2))
  # With performance (and the package it needs), where installed.
  skip_if_not_installed("performance")
  skip_if_not_installed("reformulas")
  r2 <- performance::r2_nakagawa(lme4::lmer(Reaction ~ Days + (Days | Subject), sleep))
  expect_equal(f$r2, unname(r2$R2_marginal), tolerance = 1e-6)
  expect_equal(f$r2c, unname(r2$R2_conditional), tolerance = 1e-6)
})

test_that("the variance components and terms tests match lme4 and lmerTest", {
  fit <- mixed_reg(stroop, c(time, gender), score, group = subject)
  m <- lmerTest::lmer(score ~ time + gender + (1 | subject), stroop)
  info <- attr(fit, "info")
  vc <- as.data.frame(lme4::VarCorr(m))
  expect_equal(info$random$sd, vc$sdcor)
  expect_equal(info$random$term, c("(Intercept)", "Residual"))
  a <- anova(m, type = 3)
  expect_equal(info$anova$term, c("time", "gender"))
  expect_equal(info$anova$statistic, a[["F value"]])
  expect_equal(info$anova$df.error, a$DenDF)
  expect_equal(info$anova$p.value, a[["Pr(>F)"]])
  # The joint test of all fixed effects.
  jt <- lmerTest::contest(m, diag(4)[-1, ], joint = TRUE)
  expect_equal(info$fit$statistic, jt[["F value"]])
  expect_equal(info$fit$df.error, jt$DenDF)
  expect_equal(info$groups, c(subject = 60L))
  sl <- attr(mixed_reg(sleep, Days, Reaction, group = Subject, random = "slope"), "info")
  expect_equal(nrow(sl$correlations), 1L)
  expect_equal(sl$correlations$r, attr(lme4::VarCorr(m <- lme4::lmer(
    Reaction ~ Days + (Days | Subject), sleep))$Subject, "correlation")[1, 2])
})

test_that("Kenward-Roger results match pbkrtest", {
  fit <- mixed_reg(stroop, c(time, gender), score, group = subject,
                   df.method = "kenward-roger")
  m <- lme4::lmer(score ~ time + gender + (1 | subject), stroop)
  V <- as.matrix(pbkrtest::vcovAdj(m))
  expect_equal(fit$std.error, unname(sqrt(diag(V))))
  kr <- pbkrtest::KRmodcomp(m, lme4::lmer(score ~ time + (1 | subject), stroop))
  av <- attr(fit, "info")$anova
  expect_equal(av$statistic[av$term == "gender"], kr$test["Ftest", "stat"], tolerance = 1e-6)
  expect_equal(av$df.error[av$term == "gender"], kr$test["Ftest", "ddf"], tolerance = 1e-6)
  expect_identical(fit$method[1], "Linear mixed model (Kenward-Roger df)")
  expect_error(mixed_reg(stroop, time, score, group = subject, df.method = "kenward-roger",
                         REML = FALSE), "REML")
})

test_that("standardized coefficients follow the basic method", {
  fit <- mixed_reg(sleep, Days, Reaction, group = Subject)
  expect_equal(fit$beta[2], fit$estimate[2] * sd(sleep$Days) / sd(sleep$Reaction))
  expect_true(is.na(fit$beta[1]))
  g <- mixed_reg(stroop, c(time, gender), score, group = subject)
  expect_equal(g$beta[4], g$estimate[4] / sd(stroop$score))
  # Powers and interactions are read together, so they have no beta.
  expect_true(all(is.na(mixed_reg(sleep, Days, Reaction, group = Subject, degree = 2)$beta)))
})

test_that("the formula interface takes nested, crossed and uncorrelated random effects", {
  set.seed(4)
  d <- data.frame(school = rep(1:8, each = 30), class = rep(1:24, each = 10),
                  item = rep(1:10, 24), x = rnorm(240))
  d$y <- d$x + rnorm(8)[d$school] + rnorm(24)[d$class] + rnorm(10)[d$item] + rnorm(240)
  nested <- mixed_reg(d, formula = y ~ x + (1 | school / class))
  expect_equal(nested$estimate, unname(lme4::fixef(lme4::lmer(y ~ x + (1 | school / class), d))))
  expect_setequal(names(attr(nested, "info")$groups), c("class:school", "school"))
  expect_equal(unname(attr(nested, "info")$groups[c("class:school", "school")]), c(24L, 8L))
  crossed <- mixed_reg(d, x, y, group = c(class, item))
  expect_equal(crossed$estimate,
               unname(lme4::fixef(lme4::lmer(y ~ x + (1 | class) + (1 | item), d))))
  expect_match(results_text(crossed)[1], "groups of class and 10 groups of item")
  unc <- mixed_reg(sleep, formula = Reaction ~ Days + (Days || Subject))
  expect_equal(unc$estimate,
               unname(lme4::fixef(lme4::lmer(Reaction ~ Days + (Days || Subject), sleep))))
  expect_equal(nrow(attr(unc, "info")$correlations), 0L)
  inter <- mixed_reg(stroop, formula = score ~ time * gender + (1 | subject))
  expect_equal(nrow(inter), 6L)
  expect_true(all(c("time", "gender", "time:gender") %in% attr(inter, "info")$anova$term))
  expect_type(results_text(inter), "character")
})

test_that("random slopes use the predictors that change within groups", {
  slope <- mixed_reg(sleep, Days, Reaction, group = Subject, random = "slope")
  expect_match(deparse1(attr(slope, "info")$formula), "(1 + Days | Subject)", fixed = TRUE)
  quad <- mixed_reg(sleep, Days, Reaction, group = Subject, random = "slope", degree = 2)
  expect_match(deparse1(attr(quad, "info")$formula), "I(Days^2) + (1 + Days | Subject)",
               fixed = TRUE)
  # gender does not change within subjects, and time is a factor.
  expect_error(mixed_reg(stroop, c(time, gender), score, group = subject, random = "slope"),
               "No numeric predictor changes within the groups")
})

test_that("mixed_reg() gives clear errors and warnings", {
  expect_error(mixed_reg(sleep, Days, Reaction), "`group` must name")
  expect_error(mixed_reg("a", Days, Reaction, group = Subject), "data frame")
  expect_error(mixed_reg(sleep, Days, Reaction, group = Subject, random = "slopes"),
               "Did you mean \"slope\"")
  expect_error(mixed_reg(sleep, Days, Reaction, group = Subject, df.method = "kr"), "df.method")
  expect_error(mixed_reg(sleep, Days, Reaction, group = Subject, conf.level = 95), "conf.level")
  expect_error(mixed_reg(sleep, Days, Reaction, group = Subject, degree = 1.5), "whole number")
  expect_error(mixed_reg(sleep, Days, Days, group = Subject), "response cannot also")
  expect_error(mixed_reg(sleep, Subject, Reaction, group = Subject), "groups cannot also")
  expect_error(mixed_reg(stroop, time, gender, group = subject), "numeric")
  expect_error(mixed_reg(sleep, Days, Reactoin, group = Subject), "Reaction")
  expect_error(mixed_reg(sleep, formula = Reaction ~ Days), "linear_reg\\(\\)")
  expect_error(mixed_reg(sleep, formula = Reaction ~ Dayz + (1 | Subject)), "Did you mean")
  expect_error(mixed_reg(sleep, formula = ~ Days + (1 | Subject)), "two-sided")
  d <- sleep
  d$Days2 <- 2 * d$Days
  expect_error(mixed_reg(d, c(Days, Days2), Reaction, group = Subject), "collinear")
  d$one <- "a"
  expect_error(mixed_reg(d, Days, Reaction, group = one), "single group")
  d$row <- seq_len(nrow(d))
  expect_error(mixed_reg(d, Days, Reaction, group = row), "more than one observation")
  d$flat <- 1
  expect_error(mixed_reg(d, Days, flat, group = Subject), "has a single value")
  expect_warning(mixed_reg(stroop[stroop$subject %in% c("S01", "S02", "S03"), ], time, score,
                           group = subject), "fewer than 5 groups")
  expect_warning(mixed_reg(sleep, Days, Reaction, group = Subject, conf.levl = 0.9), "conf.level")
})

test_that("missing values, group types and options are handled", {
  d <- sleep
  d$Reaction[c(3, 50)] <- NA
  d$Subject <- as.character(d$Subject)
  fit <- mixed_reg(d, Days, Reaction, group = Subject)
  expect_equal(fit$n_obs[1], 178L)
  expect_equal(attr(fit, "info")$removed$n, 2L)
  expect_match(methods_text(fit, software = FALSE)$text, "(n = 2)", fixed = TRUE)
  d$id <- as.integer(factor(d$Subject))
  expect_equal(mixed_reg(d, Days, Reaction, group = id)$estimate, fit$estimate)
  # Confidence level and maximum likelihood.
  ml <- mixed_reg(sleep, Days, Reaction, group = Subject, REML = FALSE, conf.level = 0.9)
  m <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), sleep, REML = FALSE)
  ct <- lmerTest::contest(m, diag(2), joint = FALSE, confint = TRUE, level = 0.9)
  expect_equal(ml$conf.low, ct$lower)
  expect_equal(attr(ml, "info")$fit$logLik, as.numeric(logLik(m)))
  expect_match(methods_text(ml)$text, "fitted by maximum likelihood")
  expect_match(lablr(ml)$full[2], "90% CI")
})

test_that("a model with an intercept only gives the classic ICC", {
  fit <- mixed_reg(stroop, formula = score ~ 1 + (1 | subject))
  m <- lme4::lmer(score ~ 1 + (1 | subject), stroop)
  vu <- as.numeric(lme4::VarCorr(m)$subject)
  f <- attr(fit, "info")$fit
  expect_equal(f$icc, vu / (vu + sigma(m)^2))
  expect_equal(f$r2, 0)
  expect_true(is.na(f$statistic))
  expect_null(attr(fit, "info")$anova)
  expect_true(all(nzchar(results_text(fit))))
  expect_output(print(fit), "ICC")
  expect_s3_class(plot(fit), "ggplot")
})

test_that("the checks flag singular fits and report the random effects", {
  fit <- mixed_reg(sleep, Days, Reaction, group = Subject, random = "slope")
  ch <- attr(fit, "assumptions")
  expect_setequal(ch$check, c("normality", "variance", "singular fit", "convergence"))
  expect_true(all(c("random intercepts (Subject)", "random slopes of Days (Subject)") %in%
                    ch$group))
  re <- lme4::ranef(lme4::lmer(Reaction ~ Days + (Days | Subject), sleep))$Subject
  expect_equal(ch[group == "random intercepts (Subject)", statistic],
               unname(shapiro.test(re[[1]])$statistic))
  expect_true(ch[check == "singular fit", met])
  expect_true(ch[check == "convergence", met])
  # No variance between groups: a boundary (singular) fit.
  set.seed(2)
  d <- data.frame(g = rep(1:10, each = 6), x = rnorm(60))
  d$y <- d$x + rnorm(60)
  sing <- suppressWarnings(mixed_reg(d, x, y, group = g))
  cs <- attr(sing, "assumptions")
  if (lme4::isSingular(attr(sing, "model"))) {
    expect_false(cs[check == "singular fit", met])
    expect_false("random intercepts (g)" %in% cs$group)
    expect_output(print(sing), "singular fit")
  }
  # Variance inflation for several fixed predictors.
  g <- mixed_reg(stroop, c(time, gender), score, group = subject)
  expect_true("multicollinearity" %in% attr(g, "assumptions")$check)
})

test_that("printing, text and plots of a mixed model", {
  fit <- mixed_reg(sleep, Days, Reaction, group = Subject, random = "slope")
  out <- capture.output(print(fit))
  expect_match(out[1], "Linear mixed model of Reaction")
  expect_match(out[2], "18 groups of Subject")
  expect_true(any(grepl("Random effects \\(SD\\): Subject: intercept 24.74", out)))
  expect_true(any(grepl("Correlation of random effects", out)))
  g <- mixed_reg(stroop, c(time, gender), score, group = subject)
  expect_true(any(grepl("Terms: time F\\(2, 118\\)", capture.output(print(g)))))
  txt <- results_text(fit)
  expect_match(txt[1], "random intercepts and slopes of Days for Subject")
  expect_match(txt[2], "marginal R")
  expect_match(results_text(g)[length(results_text(g)) - 1L], "Overall, time was significantly")
  lab <- results_text(fit, labels = c(Reaction = "reaction time", Days = "days"),
                      markdown = TRUE)
  expect_match(lab[2], "*R*^2^", fixed = TRUE)
  expect_match(lab[1], "reaction time on days")
  mt <- methods_text(fit)
  expect_match(mt$text, "Satterthwaite")
  expect_true(any(grepl("Bates, D.", mt$references)))
  expect_true(any(grepl("^Johnson", mt$references)))
  expect_false(any(grepl("^Johnson", methods_text(g)$references)))
  expect_true(any(grepl("Kenward", methods_text(mixed_reg(
    stroop, time, score, group = subject, df.method = "kenward-roger"))$references)))
  expect_identical(lablr(fit)$full[2],
                   "t(17) = 6.77, p < .001, b = 10.47, 95% CI [7.21, 13.73]")
  p <- plot(fit)
  expect_s3_class(p, "ggplot")
  expect_true(any(vapply(p$layers, function(l) inherits(l$geom, "GeomLine"), NA)))
  expect_match(p$labels$caption, "each group")
  expect_match(p$labels$title, "fixed effects")
  # Factors only: the coefficient plot.
  expect_match(plot(g)$labels$title, "coefficients")
  # A factor and a number: one line per level.
  h <- mixed_reg(sleep[sleep$Days < 8, ], formula = Reaction ~ Days + (1 | Subject))
  expect_s3_class(plot(h), "ggplot")
  tb <- report_table(fit)
  expect_true(is.data.frame(tb) && nrow(tb) == 2L)
})

test_that("the plot of many groups draws at most 100 group lines", {
  set.seed(9)
  d <- data.frame(g = rep(1:150, each = 4), x = rep(1:4, 150))
  d$y <- d$x + rnorm(150)[d$g] + rnorm(600)
  cv <- .reg_curve(mixed_reg(d, x, y, group = g))
  expect_equal(length(unique(cv$lines$.g)), 100L)
})

test_that("compare_models() refits by ML and tests nested mixed models", {
  ri <- mixed_reg(sleep, Days, Reaction, group = Subject)
  rs <- mixed_reg(sleep, Days, Reaction, group = Subject, random = "slope")
  m1 <- lme4::lmer(Reaction ~ Days + (1 | Subject), sleep)
  m2 <- lme4::lmer(Reaction ~ Days + (Days | Subject), sleep)
  a <- suppressMessages(anova(m1, m2))
  cmp <- compare_models(intercepts = ri, slopes = rs)
  expect_equal(cmp$aic, a$AIC)
  expect_equal(cmp$bic, a$BIC)
  expect_equal(cmp$statistic[2], a$Chisq[2])
  expect_equal(cmp$df[2], a$Df[2])
  expect_equal(cmp$p.value[2], a[["Pr(>Chisq)"]][2])
  expect_identical(cmp$method[2], "Likelihood-ratio test")
  expect_match(lablr(cmp)$full[2], "^\u03c7\u00b2\\(2\\)|^chi2\\(2\\)")
  mt <- methods_text(cmp, software = FALSE)$text
  expect_match(mt, "refitted by maximum likelihood")
  expect_match(mt, "conservative")
  expect_true(any(grepl("Test \\(vs previous\\)", capture.output(print(cmp)))))
  expect_match(cmp$model[2], "(1 + Days | Subject)", fixed = TRUE)
  # Nested fixed effects with the same random part.
  f0 <- mixed_reg(stroop, formula = score ~ time + (1 | subject), REML = FALSE)
  f1 <- mixed_reg(stroop, formula = score ~ time + gender + (1 | subject), REML = FALSE)
  b <- anova(lme4::lmer(score ~ time + (1 | subject), stroop, REML = FALSE),
             lme4::lmer(score ~ time + gender + (1 | subject), stroop, REML = FALSE))
  c2 <- compare_models(f0, f1)
  expect_equal(c2$statistic[2], b$Chisq[2])
  expect_false(grepl("conservative", methods_text(c2)$text))
  # A linear model and a mixed model: criteria only, on comparable likelihoods.
  lm0 <- linear_reg(sleep, Days, Reaction)
  c3 <- compare_models(lm0, ri)
  expect_true(all(is.na(c3$statistic)))
  expect_equal(c3$aic[2], AIC(lme4::refitML(m1)))
  # Models that are not nested: no test.
  c4 <- compare_models(f0, mixed_reg(stroop, formula = score ~ gender + (1 | subject)))
  expect_true(is.na(c4$statistic[2]))
  expect_error(compare_models(f0, two_sample(ToothGrowth, supp, len)), "mixed_reg\\(\\)")
})

test_that("large data use the fast path and finish quickly", {
  skip_on_cran()
  set.seed(5)
  n <- 2e5
  d <- data.frame(g = rep(seq_len(n / 10), each = 10), x = rnorm(n))
  d$y <- 1 + 0.5 * d$x + rnorm(n / 10)[d$g] + rnorm(n)
  t <- system.time(fit <- mixed_reg(d, x, y, group = g))[["elapsed"]]
  expect_lt(t, 60)
  expect_equal(fit$estimate[2], 0.5, tolerance = 0.02)
  expect_true(attr(fit, "assumptions")[check == "convergence", met])
  expect_match(attr(fit, "assumptions")[check == "normality" & group == "residuals", note],
               "more than 5000")
})

test_that("mixed models go into write_report()", {
  skip_if_not(rmarkdown::pandoc_available())
  ri <- mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject)
  rs <- mixed_reg(lme4::sleepstudy, Days, Reaction, group = Subject, random = "slope")
  f <- tempfile(fileext = ".md")
  write_report(Slopes = rs, compare_models(ri, rs), file = f, overwrite = TRUE)
  txt <- paste(readLines(f), collapse = "\n")
  expect_match(txt, "linear mixed model")
  expect_match(txt, "Satterthwaite")
  expect_match(txt, "likelihood-ratio tests")
  expect_match(txt, "Kuznetsova")
})

test_that("the final UX review holds: guidance, labels, checks and parameter counts", {
  sleep <- lme4::sleepstudy
  expect_error(linear_reg(sleep, formula = Reaction ~ Days + (1 | Subject)), "mixed_reg\\(\\)")
  expect_error(mixed_reg(sleep, Days, Reaction), "without it, use linear_reg\\(\\)")
  ri <- mixed_reg(sleep, Days, Reaction, group = Subject)
  # check_assumptions() shows the checks a result kept.
  ck <- check_assumptions(ri)
  expect_s3_class(ck, "writR_checks")
  expect_identical(ck$check, attr(ri, "assumptions")$check)
  expect_output(print(ck), "singular fit")
  expect_s3_class(check_assumptions(linear_reg(mtcars, hp, mpg)), "writR_checks")
  expect_s3_class(check_assumptions(two_sample(ToothGrowth, supp, len)), "writR_checks")
  # Model labels follow the formula, not the coefficient names.
  q <- mixed_reg(sleep, formula = Reaction ~ poly(Days, 2) + (Days | Subject))
  cm <- compare_models(ri, q)
  expect_identical(cm$model, c("Days + (1 | Subject)", "poly(Days, 2) + (Days | Subject)"))
  expect_error(check_assumptions(cm), "each model")
  f <- compare_models(linear_reg(stroop, c(time, gender), score),
                      linear_reg(stroop, formula = score ~ time * gender),
                      linear_reg(stroop, formula = score ~ 1))
  expect_identical(f$model[1], "time + gender")
  expect_match(f$model[2], "^time \\+ gender \\+ time .* gender$")
  expect_identical(f$model[3], "intercept only")
  # The R squared of a mixed model is named as the marginal one.
  expect_output(print(cm), "Marginal R")
  expect_output(print(compare_models(linear_reg(sleep, Days, Reaction), ri)), "marginal if mixed")
  # Parameters are those counted by AIC, for every kind of model.
  lm0 <- linear_reg(sleep, Days, Reaction)
  nl <- nonlinear_reg(data.frame(x = 1:30, y = 10 / (1 + exp(-(1:30 - 15) / 3)) +
                                   stats::rnorm(30, 0, 0.3)), x, y)
  three <- compare_models(lm0, ri, q)
  expect_identical(three$n_par, c(3, 4, 7))
  expect_identical(compare_models(nl, nl)$n_par[1], 4)
  expect_equal(three$aic, unname(c(AIC(stats::lm(Reaction ~ Days, sleep)),
                                   AIC(lme4::refitML(attr(ri, "model"))),
                                   AIC(lme4::refitML(attr(q, "model"))))))
  # The methods use the labels, as the results do.
  old <- options(writR.labels = c(Subject = "participant", Reaction = "reaction time"))
  on.exit(options(old))
  m <- methods_text(ri, software = FALSE)$text
  expect_match(m, "The response reaction time .* random intercepts for participant")
  expect_match(paste(results_text(ri), collapse = " "), "model of reaction time on Days")
})
