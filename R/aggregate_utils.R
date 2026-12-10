# Aggregation utils----
# _____________________________________________________________________________#
#' @title check dataframe
#' @description Checks the input is a dataframe.
#'
#' @param df data frame containing the data to be aggregated; unquoted string; no default
#'
#' @return returns an text string of error if it is not a dataframe.
#'
#' @noRd
#'
#' @author , \email{@@dhsc.gov.uk}

check_dataframe <- function(df) {
  if (isFALSE(is.data.frame(df))) {
    error <- paste(deparse(substitute(df)), " needs to be a data frame", sep = "")
  } else {
    error <- ""
  }
  error
}
# _____________________________________________________________________________#
#' @title check dataframe
#' @description Check column is in the dataframe.
#'
#' @param df data frame containing the data to be aggregated; unquoted string; no default
#' @param column_name name of the column to check; unquoted string; no default
#' @return returns an text string of error if the column does not exist.
#'
#' @noRd
#'
#' @author r, \email{@@dhsc.gov.uk}
check_column_in_dataframe <- function(df, column_name) {
  if (field %in% colnames(df)) {
    error <- ""
  } else {
    error <- paste("could not find the column ", column_name, " in ",
      deparse(substitute(df)),
      sep = ""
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
#'
#' @noRd
#'
#' @author , \email{@@dhsc.gov.uk}
check_duplicates <- function(vec) {
  if (n_distinct(vec) < length(vec)) {
    error <- paste0(
      "duplicate sources areas were found, ",
      "make sure each source area only has one count/denominator/value"
    )
  } else {
    error <- ""
  }

  error
}
# _____________________________________________________________________________#
# TODO: check_years correct description and parameters
#' @title check years
#' @description Check years are the correct format
#'
#' @param years year column or vector; numeric; no default
#' @return returns an text string of error if the column does not exist.
#'
#' @noRd
#'
#' @author , \email{@@dhsc.gov.uk}
check_years <- function(years) {
  error <- ""

  if (!is.numeric(years)) {
    error <- "years must be numeric"
    return(error)
  }

  # Check giving sequence of years
  if (any(is.na(years)) || !identical(
    (min(years):max(years)),
    as.integer(years)
  )) {
    error <- paste0(
      "years must be a single numeric value or a sequence in the",
      "format minyear:maxyear"
    )
    return(error)
  }
  error
}
# _____________________________________________________________________________#
# TODO: check_years correct description and parameters
#' @title check sex
#' @description Check years are the correct format
#'
#' @param years year column or vector; numeric; no default
#' @return returns an text string of error if the column does not exist.
#'
#' @noRd
#'
#' @author , \email{@@dhsc.gov.uk}
check_sex <- function(sex) {
  if ((length(sex) != 1) || (!(sex %in% c("Persons", "Male", "Female")))) {
    error <- "sex needs to be 'Persons', 'Male' or 'Female'"
  } else {
    error <- ""
  }
}
# _____________________________________________________________________________#
# TODO: check_years correct description and parameters
#' @title check years
#' @description Check years are the correct format
#'
#' @param years year column or vector; numeric; no default
#' @return returns an text string of error if the column does not exist.
#'
#' @noRd
#'
#' @author , \email{@@dhsc.gov.uk}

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
#'
#' @noRd
#'
#' @author , \email{@@dhsc.gov.uk}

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

    if (identical(numerator_field_error, "") && !is.numeric(data[[numerator]])) {
      numerator_field_error <- "numerator field should be numeric"
    }


    if (identical(denominator, "")) {
      denominator_field_error <- "denominator must be provided"
    } else {
      denominator_field_error <- check_column_in_dataframe(denominator, data)
    }


    if (identical(denominator_field_error, "") && !is.numeric(data[[denominator]])) {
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
  if (numerator_field_error == "" & denominator_field_error == "" &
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
        "source_area codes in data and custom population_proportions do not match"
    }
  }

  # Check include_partial_estimates is true or false
  include_partial_estimates_error <- check_true_false(include_partial_estimates)


  # Get base area type (i.e. UTLA13CD etc)
  if (identical(population_proportions_error, "")) {
    # If using custom lookup, set base_geog_code from custom lookup
    base_geog_code <- list(error = "", match = attr(population_proportions, "source"))
  }

  # Create list of errors
  errors <- setNames(
    list(
      data_error, age_error,
      source_area_field_error, numerator_field_error,
      denominator_field_error, statistic_field_error,
      year_error, sex_error, population_proportions_error, include_partial_estimates_error,
      base_geog_code$error, required_area_error, no_data_error, source_area_duplicates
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

  # formate errors for output
  output <- format_errors(errors)
  output$base_geography <- base_geog_code$match

  output
}
# ______________________________________________________________________________#
