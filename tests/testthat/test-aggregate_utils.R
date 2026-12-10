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
# _____________________________________________________________________________#
# check_column_in_dataframe----
test_that("check_column_in_dataframe validates column names", {
  df <- data.frame(x = 1:5, y = 6:10)

  expect_equal(check_column_in_dataframe(df, "x"), "")
  expect_equal(check_column_in_dataframe(df, "y"), "")
  expect_equal(
    check_column_in_dataframe(df, "z"),
    "could not find the column z in df"
  )
})
# _____________________________________________________________________________#
# check_duplicates----
test_that("check_duplicates validates duplicate values", {
  expect_equal(check_duplicates(c("A", "B", "C")), "")
  expect_equal(check_duplicates(character(0)), "")
  expect_equal(check_duplicates(c("A", NA, "B")), "")

  expect_equal(
    check_duplicates(c("A", "A", "B")),
    "duplicate sources areas were found, make sure each source area only has one count/denominator/value"
  )

  expect_equal(
    check_duplicates(c("A", NA, NA)),
    "duplicate sources areas were found, make sure each source area only has one count/denominator/value"
  )
})
# _____________________________________________________________________________#
# check_years----
test_that("check_years validates year inputs", {
  error <- "years must be a single numeric value or a sequence in the format minyear:maxyear"

  expect_equal(check_years(2020), "")
  expect_equal(check_years(2020:2025), "")
  expect_equal(check_years("2020"), "years must be numeric")
  expect_equal(check_years(c(2020, 2022)), error)
  expect_equal(check_years(c(2020, NA)), error)
})
# _____________________________________________________________________________#
# check_sex----
test_that("check_sex validates inputs", {
  error <- "sex needs to be 'Persons', 'Male' or 'Female'"

  expect_true(all(purrr::map_chr(c("Persons", "Male", "Female"), check_sex) == ""))
  expect_equal(check_sex("Other"), error)
  expect_equal(check_sex(c("Male", "Female")), error)
  expect_equal(check_sex(NULL), error)
  expect_equal(check_sex(NA), error)
})
# _____________________________________________________________________________#
