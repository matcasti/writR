# Figures for the gallery on the home page of the website.
# Run from the package root: Rscript data-raw/gallery.R
devtools::load_all(quiet = TRUE)
out <- "pkgdown/assets/gallery"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
save <- function(p, name, w = 6, h = 3.6)
  ggplot2::ggsave(file.path(out, paste0(name, ".svg")), p, width = w, height = h, bg = "white")

save(plot(two_sample(clinic, arm, sbp_post)), "two-groups")
save(plot(k_sample(stroop, time, score, rowid = subject, paired = TRUE)), "repeated")
save(plot(aov_r(stroop, score, between = gender, within = time, rowid = subject)), "factorial")
save(plot(corr_test(clinic, sbp_pre, sbp_post)), "correlation")
save(plot(corr_matrix(clinic, c("age", "bmi", "sbp_pre", "sbp_post", "steps"))), "matrix")
save(plot(equivalence_test(clinic, arm, age, bounds = 5)), "equivalence", h = 2.6)
