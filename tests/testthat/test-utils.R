test_that("columns_with_na returns correct columns with NA", {
  df <- data.frame(a = c(1, 2, NA), b = 1:3, c = c(NA, 3, 4))
  expect_equal(columns_with_na_values(df), c("a", "c"))
})

test_that("columns_with_na returns empty vector for no NA", {
  df <- data.frame(a = 1:3, b = 1:3, c = 1:3)
  expect_equal(columns_with_na_values(df), character(0))
})
