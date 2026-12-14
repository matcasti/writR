# Simulated Stroop task: 60 subjects (30 per gender) measured at three times.
# Each subject has their own baseline (random intercept), so the repeated
# measures are correlated, as in real data. Scores are reaction times (ms).
set.seed(2021)
n <- 60L
times <- c("pre", "mid", "post")
subject <- factor(sprintf("S%02d", seq_len(n)))
gender <- factor(rep(c("male", "female"), each = n / 2L), levels = c("male", "female"))
baseline <- stats::rnorm(n, 0, 20)
effect <- rbind(male = c(0, 10, 25), female = c(0, -8, -18))
stroop <- data.frame(
  subject = rep(subject, times = 3L),
  gender = rep(gender, times = 3L),
  time = factor(rep(times, each = n), levels = times),
  score = NA_real_
)
mu <- 150 + baseline[as.integer(stroop$subject)] +
  effect[cbind(as.integer(stroop$gender), as.integer(stroop$time))]
stroop$score <- round(mu + stats::rnorm(nrow(stroop), 0, 12), 1)
usethis_save <- function(obj, name) save(list = name, file = file.path("data", paste0(name, ".rda")),
                                         compress = "bzip2", version = 2)
usethis_save(stroop, "stroop")
