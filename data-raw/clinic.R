# Simulated two-arm trial: 120 adults with high blood pressure, randomised to
# usual care or a 12-week exercise programme. Baseline characteristics are
# balanced by design; the programme lowers systolic pressure by about 6 mmHg
# more than usual care. Everything is simulated: no real patient is included.
set.seed(2026)
n <- 120L
arm <- factor(rep(c("control", "exercise"), each = n / 2L), levels = c("control", "exercise"))
sex <- factor(sample(c("female", "male"), n, replace = TRUE, prob = c(0.55, 0.45)))
age <- round(stats::rnorm(n, 58, 9))
bmi <- round(stats::rlnorm(n, log(28), 0.14), 1)
smoker <- factor(sample(c("no", "yes"), n, replace = TRUE, prob = c(0.8, 0.2)))
activity <- factor(sample(c("low", "moderate", "high"), n, replace = TRUE,
                          prob = c(0.5, 0.35, 0.15)), levels = c("low", "moderate", "high"))
sbp_pre <- round(stats::rnorm(n, 150, 11) + 0.3 * (age - 58))
change <- ifelse(arm == "exercise", -10, -4) + stats::rnorm(n, 0, 8)
sbp_post <- round(sbp_pre + change)
steps <- round(stats::rgamma(n, shape = 4, rate = 4 / ifelse(arm == "exercise", 8500, 6500)))
clinic <- data.frame(id = sprintf("P%03d", seq_len(n)), arm, sex, age, bmi, smoker, activity,
                     sbp_pre, sbp_post, steps)
save(clinic, file = file.path("data", "clinic.rda"), compress = "bzip2", version = 2)
