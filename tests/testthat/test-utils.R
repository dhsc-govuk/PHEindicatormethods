# test error handling
# check_dataframe----
test_that("check_dataframe validates input", {

  df <- data.frame(x = 1:5)
  x <- 1:5

  expect_equal(check_dataframe(df), "")
  expect_equal(check_dataframe(tibble::tibble()), "")
  expect_equal(check_dataframe(x), "x needs to be a data frame")
  expect_equal(check_dataframe(NULL), "NULL needs to be a data frame")

})
#______________________________________________________________________________#
# check_column_in_dataframe
test_that("check_column_in_dataframe validates column names", {

  df <- data.frame(x = 1:5, y = 6:10)

  expect_equal(check_column_in_dataframe(df, "x"), "")
  expect_equal(check_column_in_dataframe(df, "y"), "")
  expect_equal(
    check_column_in_dataframe(df, "z"),
    "could not find the column z in df"
  )

})
#______________________________________________________________________________#

check_duplicates <- function(vec) {

  # check for duplicates
  no_duplicates <- as.data.frame(table(vec, useNA = "ifany")) %>%
    filter(.data$Freq > 1) %>%
    nrow()

  # if found, give error
  if (no_duplicates > 0) {
    error <- "duplicate sources areas were found, make sure each source area only has one count/denominator/value"
  } else {
    error <- ""
  }
  error
}
#______________________________________________________________________________#
