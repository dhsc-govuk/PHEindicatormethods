# Aggregation utils----
# _____________________________________________________________________________#
#' @title Check input type compatibility
#'
#' @description
#' Checks whether an input matches the expected data type.
#'
#' @param input Object to check.
#' @param type Character string specifying the expected type:
#'   "numeric" or "character".
#'
#' @return An empty character string if the input matches the expected
#'   type, otherwise an error message.
#' @keywords internal
#' @noRd
type_compatible <- function(input, type) {
  error <- ""

  if (
    (type == "numeric" && !is.numeric(input)) ||
    (type == "character" && !is.character(input))
  ) {
    error <- paste0(
      "input for ", deparse(substitute(input)),
      " needs to be ", type
    )
  }

  error
}
# _____________________________________________________________________________#
#' @title check dataframe
#' @description Checks the input is a dataframe.
#'
#' @param df data frame containing the data to be aggregated; unquoted string;
#' no default
#'
#' @return returns an text string of error if it is not a dataframe.
#' @keywords internal
#' @noRd
check_dataframe <- function(df) {
  error <- ""
  if (!is.data.frame(df)) {
    error <- paste0(deparse(substitute(df)), " needs to be a data frame")
  }
  error
}
# _____________________________________________________________________________#
#' @title check dataframe
#' @description Check column is in the dataframe.
#'
#' @param df data frame containing the data to be aggregated; unquoted string;
#' no default
#' @param column_name name of the column to check; unquoted string; no default
#' @return returns an text string of error if the column does not exist.
#' @keywords internal
#' @noRd
check_column_in_dataframe <- function(df, column_name) {
  error <- ""

  if (!column_name %in% names(df)) {
    error <- paste0(
      "could not find the column ", column_name,
      " in ", deparse(substitute(df))
    )
  }

  error
}
# _____________________________________________________________________________#
#' @title Check duplicates
#' @description Check duplicates within the dataframe.
#'
#' @param vec, vector; unquoted string; no default
#' @return returns an text string of error if the column does not exist.
#' @keywords internal
#' @noRd
check_duplicates <- function(vec) {
  error <- ""
  if (n_distinct(vec) < length(vec)) {
    error <- paste0(
      "duplicate sources areas were found, ",
      "make sure each source area only has one count/denominator/value"
    )
  }

  error
}
# _____________________________________________________________________________#
#' @title check years
#' @description Check years are the correct format
#'
#' @param years year column or vector; numeric; no default
#' @return returns a text string of error if the year format is incorrect
#' @keywords internal
#' @noRd
check_years <- function(years) {
  error <- ""

  if (!is.numeric(years)) {
    error <- "years must be numeric"
  } else if (
    length(years) == 0 ||
      any(!is.finite(years)) ||
      any(years != floor(years)) ||
      !identical(seq(min(years), max(years)), as.integer(years))
  ) {
    error <- paste0(
      "years must be a single numeric value or a sequence in the ",
      "format minyear:maxyear"
    )
  }

  error
}
# _____________________________________________________________________________#
#' @title check sex
#' @description Check sex are the correct format
#'
#' @param years year column or vector; numeric; no default
#' @return returns an text string of error if the sex format is incorrect
#' @keywords internal
#' @noRd
check_sex <- function(sex) {
  error <- ""

  if (
    length(sex) != 1 ||
      is.na(sex) ||
      !sex %in% c("Persons", "Male", "Female")
  ) {
    error <- "sex needs to be 'Persons', 'Male' or 'Female'"
  }

  error
}
# _____________________________________________________________________________#
# TODO: check_df_data correct description and parameters
#' @title check dataframe data
#' @description Check years are the correct format
#'
#' @param years year column or vector; numeric; no default
#' @return returns an text string of error if the column does not exist.
#' @keywords internal
#' @noRd
check_df_data <- function(data, value_type, numerator, denominator, statistic) {
  error <- ""

  if (value_type == "Count") {
    if (all(is.na(dplyr::pull(data, numerator))) ||
      all(is.na(dplyr::pull(data, denominator)))) {
      error <- paste0(
        "there's no data in the column ", numerator,
        " and/or ", denominator,
        ", check data has the relevant data in it"
      )
    }
  } else if (value_type == "Statistic") {
    if (all(is.na(dplyr::pull(data, statistic)))) {
      error <- paste0(
        "there's no data in the column ", statistic,
        ", check data has the relevant data in it"
      )
    }
  }

  error
}
# _____________________________________________________________________________#
# TODO: check_age correct description and parameters
#' @title Check age inputs
#' @description Checks that minimum and maximum ages are valid numeric
#' values between 0 and 90, and that maximum age is not less than minimum age.
#'
#' @param min_age Numeric value representing the minimum age.
#' @param max_age Numeric value representing the maximum age.
#'
#' @return A character string containing validation errors, or an empty
#'   string if both inputs are valid.
#'
#' @keywords internal
#'
#' @noRd
check_age <- function(min_age, max_age) {
  check_age_value <- function(age, name) {
    error <- type_compatible(age, "numeric")

    if (error != "") {
      return(error)
    }

    if (
      length(age) != 1 ||
        !is.finite(age) ||
        age < 0 ||
        age > 90
    ) {
      return(paste0(name, " needs to be a single number between 0 and 90"))
    }

    ""
  }

  min_age_error <- check_age_value(min_age, "min_age")
  max_age_error <- check_age_value(max_age, "max_age")

  if (min_age_error == "" && max_age_error == "" && max_age < min_age) {
    max_age_error <- "max_age needs to be equal to or greater than min_age"
  }

  errors <- c(min_age_error, max_age_error)
  errors <- errors[nzchar(errors)]

  paste(errors, collapse = " and ")
}
# _____________________________________________________________________________#
#' @title Create error message for missing area
#'
#' @description
#' Returns an error message when an area is not found in the
#' supplied population proportions lookup.
#'
#' @param input Character string. Area code or name not found in the lookup.
#'
#' @return A character string containing the error message.
#' @keywords internal
#' @noRd
area_not_in_custom_lkp <- function(input) {
  paste0(
    "'", input,
    "' not found in the provided population_proportions. Make sure ",
    "required_area matches the column in population_proportions that has ",
    "the codes or name of area being aggregated to"
  )
}
# _____________________________________________________________________________#
# TODO: check_years correct description and parameters
#' @title check dataframe data
#' @description Check years are the correct format
#'
#' @param years year column or vector; numeric; no default
#' @return returns an text string of error if the column does not exist.
#' @keywords internal
#' @noRd
check_population_proportions <- function(df) {
  error <- paste0(
    "population_proportions needs to have a data frame ",
    "created using the custom_proportional_pops() function"
  )

  # Check input class and structure
  if (!is.data.frame(df) ||
      !inherits(df, "publichealthaggregation_pops")) {
    return(error)
  }

  # Get required attributes
  source <- attr(df, "source", exact = TRUE)
  required <- attr(df, "required", exact = TRUE)

  # Check attributes are valid
  valid_field <- function(x) {
    is.character(x) &&
      length(x) == 1L &&
      !is.na(x) &&
      nzchar(x)
  }

  if (!valid_field(source) || !valid_field(required)) {
    return(error)
  }

  # Check required fields exist
  fields <- c(source, required, "Population")

  if (check_column_in_dataframe(df, source) != "" ||
      check_column_in_dataframe(df, required) != "" ||
      check_column_in_dataframe(df, "Population") != "") {
    return(error)
  }

  # Check proportion and total population columns
  proportion_cols <- paste0(
    "Proportion_",
    c(source, required),
    "_In_",
    c(required, source)
  )

  total_pop_cols <- paste0(
    c(source, required),
    "_Total_Pop"
  )

  if (!all(c(proportion_cols, total_pop_cols) %in% names(df))) {
    return(error)
  }

  ""
}
# _____________________________________________________________________________#
#' @title check aggregation inputs
#' @description Checks the inputs provided to `aggregate_count` and
#' `aggregate_statistic`.
#'
#' @param data data frame containing the data to be aggregated.
#' @param value_type description
#' @param source_area description
#' @param required_area description
#' @param numerator description
#' @param denominator description
#' @param statistic description
#' @param year description
#' @param sex description
#' @param min_age description
#' @param max_age description
#' @param population_proportions description
#' @param include_partial_estimates description
#' @return returns a value equivalent to the specified funnel plot point for the
#'   input population
#' @keywords internal
#' @noRd


check_aggregate_data_inputs <- function(data,
                                        value_type,
                                        source_area,
                                        required_area,
                                        numerator,
                                        denominator,
                                        statistic,
                                        year,
                                        sex,
                                        min_age,
                                        max_age,
                                        population_proportions,
                                        include_partial_estimates) {
  # check data is a data frame
  data_error <- check_dataframe(data)

  # Check source area field is in data provided
  if (identical(source_area, "")) {
    source_area_field_error <- "source_area must be provided"
    source_area_duplicates <- ""
  } else {
    source_area_field_error <- check_column_in_dataframe(source_area, data)

    if (!identical(source_area_field_error, "")) {
      source_area_duplicates <- ""
    } else if (!is.character(data[[source_area]])) {
      source_area_field_error <- "source area field must be character"

      source_area_duplicates <- ""
    } else {
      # check duplicate source areas
      source_area_duplicates <- check_duplicates(data[source_area])
    }
  }

  # check required area in lookup
  if (length(required_area) != 1 || !is.character(required_area) ||
    is.na(required_area)) {
    required_area_error <- "required_area must be a length 1 character vector"
  } else if (!(required_area %in% names(population_proportions))) {
    required_area_error <- area_not_in_custom_lkp(required_area)
  } else if (!is.character(population_proportions[[required_area]])) {
    required_area_error <- "required area field must be character"
  } else {
    required_area_error <- ""
  }

  # Check numerator & denominator if count
  if (value_type %in% c("Count")) {
    if (identical(numerator, "")) {
      numerator_field_error <- "numerator must be provided"
    } else {
      numerator_field_error <- check_column_in_dataframe(numerator, data)
    }

    if (identical(numerator_field_error, "") &&
      !is.numeric(data[[numerator]])) {
      numerator_field_error <- "numerator field should be numeric"
    }


    if (identical(denominator, "")) {
      denominator_field_error <- "denominator must be provided"
    } else {
      denominator_field_error <- check_column_in_dataframe(denominator, data)
    }


    if (identical(denominator_field_error, "") &&
      !is.numeric(data[[denominator]])) {
      denominator_field_error <- "denominator field should be numeric"
    }
  } else {
    numerator_field_error <- ""
    denominator_field_error <- ""
  }

  # check statistic if statistic
  if (value_type %in% c("Statistic")) {
    if (identical(statistic, "")) {
      statistic_field_error <- "statistic must be provided"
    } else {
      statistic_field_error <- check_column_in_dataframe(statistic, data)
    }

    if (identical(statistic_field_error, "") &&
      !is.numeric(data[[statistic]])) {
      statistic_field_error <- "statistic field must be numeric"
    }
  } else {
    statistic_field_error <- ""
  }

  # check data frame has data in relevant columns, i.e. not all NAs - only
  # if fields are identified
  if (numerator_field_error == "" && denominator_field_error == "" &&
    statistic_field_error == "") {
    no_data_error <- check_df_data(
      data, value_type, numerator, denominator,
      statistic
    )
  } else {
    no_data_error <- ""
  }


  # Carry out checks for automatic proportional_pops

  # Check year
  year_error <- check_years(year)

  # Check sex
  sex_error <- check_sex(sex)

  # Check age
  age_error <- check_age(min_age, max_age)

  # Custom population_proportions error
  population_proportions_error <- check_population_proportions(population_proportions)

  if (identical(source_area_field_error, "") &&
    identical(population_proportions_error, "")) {
    # Find areas in both data and lookup
    custom_pops_source <- attr(population_proportions, "source", exact = TRUE)
    areas_data_lkp <- any(data[[source_area]] %in% population_proportions[[custom_pops_source]])

    if (isFALSE(areas_data_lkp)) {
      population_proportions_error <-
        paste0(
          "source_area codes in data and ",
          "custom population_proportions do not match"
        )
    }
  }

  # Check include_partial_estimates is true or false
  include_partial_estimates_error <- check_true_false(include_partial_estimates)


  # Get base area type (i.e. UTLA13CD etc)
  if (identical(population_proportions_error, "")) {
    # If using custom lookup, set base_geog_code from custom lookup
    base_geog_code <- list(error = "", match = attr(
      population_proportions,
      "source"
    ))
  }

  # Create list of errors
  errors <- setNames(
    list(
      data_error, age_error,
      source_area_field_error, numerator_field_error,
      denominator_field_error, statistic_field_error,
      year_error, sex_error, population_proportions_error,
      include_partial_estimates_error, base_geog_code$error,
      required_area_error, no_data_error, source_area_duplicates
    ),
    c(
      "data_error", "age_error",
      "source_area_field_error", "numerator_field_error",
      "denominator_field_error", "statistic_field_error",
      "year_error", "sex_error", "population_proportions_error",
      "include_partial_estimates_error",
      "base_geog_code_error", "required_area_error",
      "no_data_error", "source_area_duplicates"
    )
  )

  # format errors for output
  output <- format_errors(errors)
  output$base_geography <- base_geog_code$match

  output
}
# ______________________________________________________________________________#
