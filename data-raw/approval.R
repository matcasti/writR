# Presidential approval of the same 1600 voters in two surveys a month apart
# (Agresti, 2007, An Introduction to Categorical Data Analysis, table 8.1).
counts <- c(approve_approve = 794, approve_disapprove = 150,
            disapprove_approve = 86, disapprove_disapprove = 570)
lv <- c("approve", "disapprove")
pairs <- strsplit(rep(names(counts), counts), "_", fixed = TRUE)
approval <- data.frame(
  voter = seq_along(pairs),
  first = factor(vapply(pairs, `[`, "", 1L), levels = lv),
  second = factor(vapply(pairs, `[`, "", 2L), levels = lv)
)
save(approval, file = file.path("data", "approval.rda"), compress = "bzip2", version = 2)
