# test error handling
# _____________________________________________________________________________#
# type_compatible----
test_that("type_compatible validates inputs", {
  expect_equal(type_compatible(1, "numeric"), "")
  expect_equal(type_compatible(1L, "numeric"), "")
  expect_equal(type_compatible("A", "character"), "")

  expect_match(type_compatible("A", "numeric"), "needs to be numeric")
  expect_match(type_compatible(1, "character"), "needs to be character")
  expect_match(type_compatible(NULL, "numeric"), "needs to be numeric")
})
# _____________________________________________________________________________#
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
    paste0("duplicate sources areas were found, make sure each source area ",
           "only has one count/denominator/value")
  )

  expect_equal(
    check_duplicates(c("A", NA, NA)),
    paste0("duplicate sources areas were found, make sure each source area ",
           "only has one count/denominator/value")
  )
})
# _____________________________________________________________________________#
# check_years----
test_that("check_years validates inputs", {
  error <- paste0(
    "years must be a single numeric value or a sequence in the ",
    "format minyear:maxyear"
  )

  expect_equal(check_years(2020), "")
  expect_equal(check_years(2020:2025), "")
  expect_equal(check_years("2020"), "years must be numeric")

  expect_equal(check_years(numeric(0)), error)
  expect_equal(check_years(2020.5), error)
  expect_equal(check_years(c(2020, 2022)), error)
  expect_equal(check_years(c(2020, NA)), error)
})
# _____________________________________________________________________________#
# check_sex----
test_that("check_sex validates inputs", {
  error <- "sex needs to be 'Persons', 'Male' or 'Female'"

  expect_equal(map_chr(c("Persons", "Male", "Female"), check_sex), rep("", 3))
  expect_equal(check_sex("Other"), error)
  expect_equal(check_sex(c("Male", "Female")), error)
  expect_equal(check_sex(NULL), error)
  expect_equal(check_sex(NA), error)
})
# _____________________________________________________________________________#
# check_df_data----
test_that("check_df_data validates data", {
  df <- tibble::tibble(num = c(1, NA), den = c(2, NA), stat = c(1, NA))
  check <- function(type) check_df_data(df, type, "num", "den", "stat")

  expect_equal(check("Count"), "")
  expect_equal(check("Statistic"), "")

  df$num <- NA_real_
  expect_match(check("Count"), "there's no data in the column num")

  df$stat <- NA_real_
  expect_match(check("Statistic"), "there's no data in the column stat")
})
# _____________________________________________________________________________#
# check_age----
test_that("check_age validates inputs", {
  error <- "needs to be a single number between 0 and 90"

  expect_equal(check_age(0, 90), "")
  expect_equal(check_age(20, 20), "")

  expect_match(check_age(-1, 90), error)
  expect_match(check_age(0, 91), error)
  expect_match(check_age(NA_real_, 90), error)
  expect_match(check_age(c(10, 20), 90), error)
  expect_match(check_age(20, 10), "equal to or greater")
  expect_match(check_age(-1, 91), "min_age.*and max_age")
})
# _____________________________________________________________________________#
# area_not_in_custom_lkp----
test_that("area_not_in_custom_lkp returns correct message", {
  result <- area_not_in_custom_lkp("E123")

  expect_type(result, "character")
  expect_match(result, "'E123' not found")
  expect_match(result, "population_proportions")
  expect_match(result, "required_area matches the column")
})
# _____________________________________________________________________________#
# check_population_proportions----
test_that("check_population_proportions validates inputs", {
  df <- tibble::tibble(
    Area = "A",
    Region = "B",
    Population = 100,
    Proportion_Area_In_Region = 0.5,
    Proportion_Region_In_Area = 1,
    Area_Total_Pop = 200,
    Region_Total_Pop = 100
  )

  class(df) <- c("publichealthaggregation_pops", class(df))
  attr(df, "source") <- "Area"
  attr(df, "required") <- "Region"

  msg <- "population_proportions needs to have a data frame created using the custom_proportional_pops() function"

  expect_identical(check_population_proportions(df), "")
  expect_identical(check_population_proportions(NULL), msg)

  # Invalid class
  invalid <- df
  class(invalid) <- setdiff(class(invalid), "publichealthaggregation_pops")
  expect_identical(check_population_proportions(invalid), msg)

  # Missing attributes
  for (field in c("source", "required")) {
    invalid <- df
    attr(invalid, field) <- NULL
    expect_identical(check_population_proportions(invalid), msg)
  }

  # Attributes referencing missing columns
  for (field in c("source", "required")) {
    invalid <- df
    attr(invalid, field) <- "Missing"
    expect_identical(check_population_proportions(invalid), msg)
  }

  # Missing required columns
  for (field in names(df)) {
    invalid <- dplyr::select(df, -dplyr::all_of(field))
    expect_identical(check_population_proportions(invalid), msg)
  }

  # Empty data frame with valid structure
  expect_identical(check_population_proportions(df[0, ]), "")

  # Extra columns are permitted
  expect_identical(
    check_population_proportions(dplyr::mutate(df, Extra = 1)),
    ""
  )

  # Missing population values are not checked
  invalid <- df
  invalid$Population <- NA_real_
  expect_identical(check_population_proportions(invalid), "")
})
