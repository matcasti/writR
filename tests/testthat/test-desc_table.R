test_that("desc_table describes numeric variables by group", {
  d <- desc_table(iris, "Sepal.Length", by = "Species", type = "p")
  expect_s3_class(d, "writR_desc")
  expect_equal(d$mean, as.vector(tapply(iris$Sepal.Length, iris$Species, mean)))
  expect_equal(d$sd, as.vector(tapply(iris$Sepal.Length, iris$Species, sd)))
  expect_equal(d$text[1], cent_disp(iris$Sepal.Length[1:50], type = "p", markdown = FALSE))
  expect_output(print(d), "setosa")
  expect_s3_class(plot(d), "ggplot")
})

test_that("desc_table counts categorical variables and missing values", {
  x <- data.frame(g = c("a", "a", "b", "b", "b"), f = c("u", NA, "u", "v", "v"),
                  y = c(1, NA, 3, 4, 5))
  d <- desc_table(x, c("f", "y"), by = "g")
  cat_rows <- d[d$variable == "f"]
  expect_equal(cat_rows$n, c(1, 0, 1, 2))
  expect_equal(cat_rows$missing, c(1, 1, 0, 0))
  expect_equal(cat_rows$percent[3:4], c(100 / 3, 200 / 3))
  num <- d[d$variable == "y"]
  expect_equal(num$missing, c(1, 0))
  expect_true(is.na(num$text[1]))
  expect_error(desc_table(x, "nope"), "not in `data`")
  expect_error(desc_table(list(1)), "data frame")
})

test_that("an automatic type is shared by all groups of a variable", {
  d <- desc_table(clinic, "steps", by = "arm")
  expect_true(all(grepl("^Mdn", d$text)))
})
