#' Aggregate counts
#'
#' Function to aggregate count data from source areas to required areas.
#'
#' @param data a data.frame containing the data to aggregate the data from;
#'   unquoted string; no default
#' @param source_area Unquoted column name of data with area code of
#'   source area in it; unquoted string; no default
#' @param required_area Name of area type (CD field) to aggregate to, such as
#'   "ICB23CD" or "LTLA21CD". Use available_areas("CD") for a list of all
#'   default residential area codes available. Where using a custom population
#'   proportions table created with custom_proportional_pops() this is the name
#'   of the column in the proportions table with the required area codes in it;
#'   quoted string; no default
#' @param numerator	field name from data containing the numerators (e.g.
#'   observed number of events); unquoted string; no default
#' @param denominator	field name from data containing the denominators (e.g.
#'   populations); unquoted string; no default
#' @param year Year of data that is being aggregated. Sets the base populations
#'   used for weightings. Needs to be a numeric year or year range, e.g. 2021 or
#'   2021:2022; Ignored if using custom population proportions. numeric;
#'   default 2025.
#' @param sex Sex of the population being aggregated, i.e. 'Persons', 'Males' or
#'   'Females'. Used to set base population used for weightings; Ignored if
#'   using custom population proportions. quoted string; default 'Persons'
#' @param min_age Minimum age of the population being aggregated, used to set
#'   base population used for weightings. A number from 0 to 90, setting min_age
#'   to 0 and max_age to 90 will include the whole population; Ignored if using
#'   custom population proportions. numeric; default 0
#' @param max_age Maximum age of the population being aggregated, used to set
#'   base population used for weightings. A number from 0 to 90, setting min_age
#'   to 0 and max_age to 90 will include the whole population; Ignored if using
#'   custom population proportions. numeric; default 90
#' @param population_proportions If using custom areas - a data.frame that has
#'   the proportional population lookup. Not required when using default areas
#'   as the relevant proportional_pops function will calculate this
#'   automatically. To aggregate to custom areas, create custom proportional
#'   population lookups using the custom_proportional_pops() function with
#'   custom lookups and/or populations and pass the output to this argument;
#'   unquoted string; no default
#' @param include_partial_estimates If there are NAs in the base area counts or
#'   denominators, the estimated values won't be able to be calculated for any
#'   required areas using data from this area. Setting to TRUE will remove these
#'   values before the calculation, allowing an estimate for the required area
#'   from the remaining data to be calculated. A warning is given indicating
#'   when data is missing and the estimates have still been calculated; unquoted
#'   string; default FALSE
#'
#' @return A data frame that has aggregated/estimated data for the required
#'   area/organisation from the source data.
#'
#' @section Notes: Where the source areas are hierarchical/coterminous with the
#'   required areas, the figures are calculated by aggregating data using the
#'   first method described in the PHE aggregation guidance (1). Where the
#'   source areas are not hierarchical/coterminous with the required areas, the
#'   figures are estimated by aggregating source area's weighted data using the
#'   second method described in the PHE aggregation guidance.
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
#'                  obs = round(runif(10, 50, 100)),
#'                  denom = round(runif(10, 5000, 8000)))
#'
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
#' custom_area_count <- aggregate_count(
#'   df,
#'   source_area = LTLA23CD,
#'   required_area = "Custom_area",
#'   numerator = obs,
#'   denominator = denom,
#'   population_proportions = custom_area_proportions
#' )
#'
#' @export
#' @family publichealthaggregation package functions

aggregate_count <- function(data,
                            source_area,
                            required_area,
                            numerator,
                            denominator,
                            year = 2025,
                            sex = "Persons",
                            min_age = 0,
                            max_age = 90,
                            population_proportions,
                            include_partial_estimates = FALSE) {

  # Get column names as strings
  source_area <- deparse(substitute(source_area))
  numerator   <- deparse(substitute(numerator))
  denominator <- deparse(substitute(denominator))

  # Check for errors in inputs
  input_checks <- check_aggregate_data_inputs(data, "Count", source_area,
                                              required_area,
                                              numerator, denominator,
                                              "NULL", year, sex, min_age, max_age,
                                              population_proportions, include_partial_estimates)

  # If there was an error, stop and give message
  if (isTRUE(input_checks$errors)) {
    stop(input_checks$error_message)
  }

  # aggregate data
  agg_data <- internal_aggregate_data(data = data,
                                      value_type = "Count",
                                      source_area = source_area,
                                      required_area = required_area,
                                      numerator = numerator,
                                      denominator = denominator,
                                      value = NULL,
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

