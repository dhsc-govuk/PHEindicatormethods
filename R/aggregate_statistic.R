#' Aggregate statistic
#'
#' Function to aggregate data from source areas to required areas and estimate a
#' statistic, such as rates, directly standardised rates, life expectancies,
#' proportions etc. Function can be used when the data required to calculate a
#' statistic is not available, for example where crude rates are available but
#' the numerator and denominator used to calculate them are not.
#'
#' @param statistic column of data frame with statistic; unquoted string; no
#'   default
#' @param include_partial_estimates If there are NAs in the base area values,
#'   the estimated values won't be able to be calculated for any required areas
#'   using data from this area. Setting to TRUE will remove these values before
#'   the calculation, allowing an estimate for the required area from the
#'   remaining data to be calculated. A warning is given indicating when data is
#'   missing and the estimates have still been calculated; unquoted string;
#'   default FALSE
#' @inheritParams aggregate_count
#'
#' @return A data frame that has aggregated/estimated data for the required
#'   area/organisation from the source data.
#'
#' @section Notes: The figures are estimated by aggregating source area's
#'   weighted data using the third method described in the PHE aggregation
#'   guidance (1).
#'
#' @references
#' 1. Technical Guide: Aggregations (2019), Public Health Data Science, [Public Health England](<https://fingertips.phe.org.uk/profile/guidance>)
#'
#' @examples
#' library(dplyr)
#' set.seed(123)
#'
#' # Example data for Hertfordshire Lower Tiered Local Authorities
#' df <- data.frame(LTLA23CD = c("E07000095", "E07000096", "E07000098", "E07000099",
#'                                 "E07000102", "E07000103", "E07000240", "E07000241",
#'                                 "E07000242", "E07000243"),
#'                  dsr = runif(10,50,100))
#'
#' # Calculate population proportions for custom area
#' custom_lkp <- custom_lkp_example
#' coterminous_pop <- coterminous_pop_example
#'
#' custom_area_proportions <- custom_proportional_pops(
#'   lookup = custom_lkp,
#'   coterminous_area = LSOA21CD,
#'   source_area = LTLA23CD,
#'   required_area = Custom_area,
#'   populations = coterminous_pop,
#'   population_column = Population
#' )
#'
#' # Use population proportions in aggregate function
#' custom_area_statistic <- aggregate_statistic(
#'   df,
#'   source_area = LTLA23CD,
#'   required_area = "Custom_area",
#'   statistic = dsr,
#'   population_proportions = custom_area_proportions
#' )
#'
#' @export
#' @family publichealthaggregation package functions

aggregate_statistic <- function(data,
                                source_area,
                                required_area,
                                statistic,
                                year = 2025,
                                sex = "Persons",
                                min_age = 0,
                                max_age = 90,
                                population_proportions,
                                include_partial_estimates = FALSE) {

  # Get column names as strings
  source_area <- deparse(substitute(source_area))
  statistic   <- deparse(substitute(statistic))

  # Check for errors in inputs
  input_checks <- check_aggregate_data_inputs(data, "Statistic", source_area,
                                              required_area,
                                              "NULL", "NULL",
                                              statistic, year, sex, min_age, max_age,
                                              population_proportions,include_partial_estimates)

  # If there was an error, stop and give message
  if (isTRUE(input_checks$errors)) {
    stop(input_checks$error_message)
  }

  # use internal aggregate_data function
  agg_data <- internal_aggregate_data(data = data,
                                      value_type = "Statistic",
                                      source_area = source_area,
                                      required_area = required_area,
                                      numerator = NULL,
                                      denominator = NULL,
                                      value = statistic,
                                      year = year,
                                      sex = sex,
                                      min_age = min_age,
                                      max_age = max_age,
                                      population_proportions = population_proportions,
                                      include_partial_estimates = include_partial_estimates,
                                      base_geog_code = input_checks$base_geography)


  # give data
  agg_data
}
