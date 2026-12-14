# Small data sets shared by the tests.
st2 <- function() stroop[stroop$time != "post", ]
skewed <- function(n = 40, seed = 1) {
  set.seed(seed)
  data.frame(g = gl(2, n / 2, labels = c("a", "b")), y = c(rexp(n / 2), rexp(n / 2) + 0.5))
}
