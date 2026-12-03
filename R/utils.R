# -------------------------------------------------------------------------------------------------
#' Convert NAs to zeros using na.zero
#'
#' converts NAs to zeros
#'
#' @param y input vector
#'
#' @noRd
#'
# -------------------------------------------------------------------------------------------------
na.zero <- function (y) {
    y[is.na(y)] <- 0
    return(y)
}



# -------------------------------------------------------------------------------------------------
#' byars_lower
#'
#' Calculates the lower confidence limits for observed numbers of events using Byar's method (1).
#'
#' @param x the observed numbers of events; numeric vector; no default
#'
#' @inheritParams calculate_dsr
#'
#' @return Returns lower confidence limits for observed numbers of events using Byar's method (1)
#'
#' @section Notes: This is an internal package function that is appropriately
#'   called by exported 'phe_' prefixed functions within the PHEindicatormethods
#'   package.  \cr \cr The internal byars_lower and byars_upper functions
#'   together return symmetric confidence intervals around counts, therefore for
#'   a specified confidence level, \eqn{\alpha}, the probability that, by
#'   chance, the lower limit returned will be above the true underlying value,
#'   is \eqn{\alpha}/2. If the confidence level is very close to 1 or the number
#'   of events is very small Byar's method is inaccurate and may return a
#'   negative number - in these cases an error is returned.
#'
#' @references
#' (1) Breslow NE, Day NE. Statistical methods in cancer research,
#'  volume II: The design and analysis of cohort studies. Lyon: International
#'  Agency for Research on Cancer, World Health Organisation; 1987.
#'
#' @noRd
#'
# -------------------------------------------------------------------------------------------------

# create function to calculate Byar's lower CI limit
byars_lower <- function(x, confidence = 0.95) {

    # validate arguments
    if (any(x < 0, na.rm=TRUE)) {
        stop("observed events must all be greater than or equal to zero")
    } else if ((confidence<0.9)|(confidence >1 & confidence <90)|(confidence > 100)) {
        stop("confidence level must be between 90 and 100 or between 0.9 and 1")
    }

    # scale confidence level
    if (confidence >= 90) {
        confidence <- confidence/100
    }

    # populate z
    z <- qnorm(confidence + (1-confidence)/2)

    # calculate
    byars_lower <- x*(1-1/(9*x)-z/(3*sqrt(x)))^3

    # set negative values to NA
    byars_lower[byars_lower < 0]  <- NA

    return(byars_lower)

}


# -------------------------------------------------------------------------------------------------
#' byars_upper
#'
#' Calculates the upper confidence limits for observed numbers of events using Byar's method (1).
#'
#' @param x the observed numbers of events; numeric vector; no default
#'
#' @inheritParams calculate_dsr
#'
#' @return Returns upper confidence limits for observed numbers of events using Byar's method (1)
#'
#' @section Notes: This is an internal package function that is appropriately
#'   called by exported 'phe_' prefixed functions within the PHEindicatormethods
#'   package.  \cr \cr The internal byars_lower and byars_upper functions
#'   together return symmetric confidence intervals around counts, therefore for
#'   a specified confidence level, \eqn{\alpha}, the probability that, by
#'   chance, the upper limit returned will be below the true underlying value,
#'   is \eqn{\alpha}/2.
#'
#' @references
#' (1) Breslow NE, Day NE. Statistical methods in cancer research,
#'  volume II: The design and analysis of cohort studies. Lyon: International
#'  Agency for Research on Cancer, World Health Organisation; 1987.
#'
#' @noRd
#'
# -------------------------------------------------------------------------------------------------

# create function to calculate Byar's upper CI limit
byars_upper <- function(x, confidence = 0.95) {

    # validate arguments
    if (any(x < 0, na.rm=TRUE)) {
        stop("observed events must all be greater than or equal to zero")
    } else if ((confidence<0.9)|(confidence >1 & confidence <90)|(confidence > 100)) {
        stop("confidence level must be between 90 and 100 or between 0.9 and 1")
    }

    # scale confidence level
    if (confidence >= 90) {
        confidence <- confidence/100
    }

    # populate z
    z <- qnorm(confidence + (1-confidence)/2)

    byars_upper <- (x+1)*(1-1/(9*(x+1))+z/(3*sqrt(x+1)))^3
    return(byars_upper)
}


# -------------------------------------------------------------------------------------------------
#' wilson_lower
#'
#' Calculates lower confidence limits for observed numbers of events using the Wilson Score method (1,2).
#'
#' @param x the observed numbers of cases in the samples meeting the required condition; numeric vector; no default
#' @param n the numbers of cases in the samples; numeric vector; no default
#'
#' @inheritParams calculate_dsr
#'
#' @return Returns lower confidence limits for observed numbers of events using the Wilson Score method (1,2)
#'
#' @section Notes: This is an internal package function that is appropriately
#'   called by exported 'phe_' prefixed functions within the PHEindicatormethods
#'   package.  \cr \cr The internal wilson_lower and wilson_upper functions
#'   together return symmetric confidence intervals, therefore for a specified
#'   confidence level, \eqn{\alpha}, the probability that, by chance, the lower
#'   limit returned will be above the true underlying value, is
#'   \eqn{\alpha}/2.#'
#'
#' @references
#' (1) Wilson EB. Probable inference, the law of succession, and statistical
#'  inference. J Am Stat Assoc; 1927; 22. Pg 209 to 212. \cr
#' (2) Newcombe RG, Altman DG. Proportions and their differences. In Altman
#'  DG et al. (eds). Statistics with confidence (2nd edn). London: BMJ Books;
#'  2000. Pg 46 to 48.
#'
#' @noRd
#'
# ------------------------------------------------------------------------------------------------

# create function to calculate Wilson's lower CI limit
wilson_lower <- function(x, n, confidence = 0.95) {

    # validate arguments
    if (any(x < 0, na.rm=TRUE)) {
        stop("observed events must all be greater than or equal to zero")
    } else if (any(n < 0, na.rm=TRUE)) {
        stop("sample sizes must all be greater than zero")
    } else if (any(x > n, na.rm=TRUE)) {
        stop("numerators must be less than or equal to denominator for a Wilson score to be calculated")
    } else if ((confidence<0.9)|(confidence >1 & confidence <90)|(confidence > 100)) {
        stop("confidence level must be between 90 and 100 or between 0.9 and 1")
    }

    # scale confidence level
    if (confidence >= 90) {
        confidence <- confidence/100
    }

    if (confidence == 1) {
        wilson_lower <- 0
    } else {
        # set z
        z <- qnorm(confidence+(1-confidence)/2)
        # calculate
        wilson_lower <- (2*x+z^2-z*sqrt(z^2+4*x*(1-(x/n))))/2/(n+z^2)
    }

  return(wilson_lower)
}



# -------------------------------------------------------------------------------------------------
#' wilson_upper
#'
#' Calculates upper confidence limits for observed numbers of events using the Wilson Score method (1,2).
#'
#' @param x the observed numbers of cases in the samples meeting the required condition; numeric vector; no default
#' @param n the numbers of cases in the samples; numeric vector; no default
#'
#' @inheritParams calculate_dsr
#'
#' @return Returns upper confidence limits for observed numbers of events using the Wilson Score method (1,2)
#'
#' @section Notes: This is an internal package function that is appropriately
#'   called by exported 'phe_' prefixed functions within the PHEindicatormethods
#'   package.  \cr \cr The internal wilson_lower and wilson_upper functions
#'   together return symmetric confidence intervals, therefore for a specified
#'   confidence level, \eqn{\alpha}, the probability that, by chance, the upper
#'   limit returned will be below the true underlying value, is
#'   \eqn{\alpha}/2.#'
#'
#' @references
#' (1) Wilson EB. Probable inference, the law of succession, and statistical
#'  inference. J Am Stat Assoc; 1927; 22. Pg 209 to 212. \cr
#' (2) Newcombe RG, Altman DG. Proportions and their differences. In Altman
#'  DG et al. (eds). Statistics with confidence (2nd edn). London: BMJ Books;
#'  2000. Pg 46 to 48.
#'
#' @noRd
#'
# ------------------------------------------------------------------------------------------------

# create function to calculate Wilson's lower CI limit
wilson_upper <- function(x, n, confidence = 0.95) {

    # validate arguments
    if (any(x < 0, na.rm=TRUE)) {
        stop("observed events must all be greater than or equal to zero")
    } else if (any(n < 0, na.rm=TRUE)) {
        stop("sample sizes must all be greater than zero")
    } else if (any(x > n, na.rm=TRUE)) {
        stop("numerators must be less than or equal to denominator for a Wilson score to be calculated")
    } else if ((confidence<0.9)|(confidence >1 & confidence <90)|(confidence > 100)) {
        stop("confidence level must be between 90 and 100 or between 0.9 and 1")
    }

    # scale confidence level
    if (confidence >= 90) {
        confidence <- confidence/100
    }

    if (confidence == 1) {
        wilson_upper <- 1
    } else {
        # set z
        z <- qnorm(confidence+(1-confidence)/2)
        # calculate
        wilson_upper <- (2*x+z^2+z*sqrt(z^2+4*x*(1-(x/n))))/2/(n+z^2)
    }

    return(wilson_upper)
}

# -------------------------------------------------------------------------------------------------
#' FindXValues
#'
#' Calculates mid-points of cumulative population for each quantile
#'
#' @param xvals field name in input dataset that contains the quantile
#'        populations; unquoted string; no default
#' @param no_quantiles number of quantiles supplied in dataset for SII;
#'        integer; no default
#'
#' @noRd
#'
# -------------------------------------------------------------------------------------------------

FindXValues <- function(xvals, no_quantiles){

  # Create blank table with same number of rows as quantiles
  df <- data.frame(prop = numeric(no_quantiles),
                   cumprop = numeric(no_quantiles),
                   output = numeric(no_quantiles))

  # Calculates each group's population as proportion of total population
  df$prop <-xvals/sum(xvals, na.rm=TRUE)

  # Calculate cumulative proportion for subsequent groups
  df$cumprop = cumsum(df$prop)

  # lag calculates difference between the two proportions
  # "output" is the calculated mid-point of each proportion segment
  df$output = ifelse(is.na(lag(df$cumprop,1)), #(the lag function will produce NA for first item)
                     df$prop/2,
                     df$prop/2 + lag(df$cumprop,1))

  # Return output field
  FindXValues <- df$output

}

# -------------------------------------------------------------------------------------------------
#' SimulationFunc
#'
#' Function to simulate SII and RII range through random sampling of the indicator value
#' for each quantile, based on the associated mean and standard error
#'
#' @return returns lower and upper SII and RII confidence limits according to user
#' specified confidence
#'
#' @param data data.frame containing the data to calculate SII and RII
#'   confidence limits from; unquoted string; no default
#' @param value field name within data that contains the indicator value; unquoted
#'        string; no default
#' @param value_type indicates the indicator type (1 = rate, 2 = proportion, 0 = other);
#'        integer; default 0
#' @param se field name within data that contains the standard error of the indicator
#'        value; unquoted string; no default
#' @param repeats number of random samples to perform to return confidence interval of SII;
#'        numeric; default 100,000
#' @param confidence confidence level used to calculate the lower and upper confidence limits of SII;
#'        numeric between 0.5 and 0.9999 or 50 and 99.99; default 0.95
#' @param multiplier factor to multiply the SII and SII confidence limits by (e.g. set to 100 to return
#'        prevalences on a percentage scale between 0 and 100). If the multiplier is negative, the
#'        inverse of the RII is taken to account for the change in polarity; numeric; default 1;
#' @param sqrt_a field name within dataset containing square root of a values;
#'        unquoted string; no default
#' @param b_sqrt_a field name within dataset containing square root of a values multiplied
#'        by b values;unquoted string; no default
#' @param rii option to return the Relative Index of Inequality (RII) with associated confidence limits
#'        as well as the SII; logical; default FALSE
#' @param reliability_stat option to carry out the SII confidence interval simulation 10 times instead
#'        of once and return the Mean Average Difference between the first and subsequent samples (as a
#'        measure of the amount of variation); logical; default FALSE
#'
#' @noRd
#'
# -------------------------------------------------------------------------------------------------

SimulationFunc <- function(data,
                           value,
                           value_type = 0,
                           se,
                           repeats = 100000,
                           confidence = 0.95,
                           multiplier = 1,
                           sqrt_a,
                           b_sqrt_a,
                           rii = FALSE,
                           transform = FALSE,
                           reliability_stat = FALSE) {

  # Use NSE on input fields - apply quotes
  value = enquo(value)
  se = enquo(se)
  sqrt_a = enquo(sqrt_a)
  b_sqrt_a = enquo(b_sqrt_a)

  # find critical upper value at given confidence
  confidence_value <- confidence + ((1 - confidence) / 2)

  # Set 10x no. of reps if reliability stats requested
  no_reps <- if (reliability_stat == TRUE) {
    10 * repeats
  } else {
    repeats
  }

  # Take random samples from a normal distribution with mean as the indicator value
  # sd. as the associated standard error. Store results in a
  # (no. of quantiles)x(no. of repeats) dimensional matrix.
  yvals <- matrix(stats::rnorm(no_reps*length(pull(data, !!value)), pull(data, !!value), pull(data, !!se)), ncol = no_reps)

  # Retransform y values for rates (1) and proportions (2)
  if (value_type == 1 & transform == FALSE) {
    yvals_transformed <- exp(yvals)
  } else if (value_type == 2 & transform == FALSE) {
    yvals_transformed <- exp(yvals)/(1 + exp(yvals))
  } else {
    yvals_transformed <- yvals
  }

  # Combine explanatory variables sqrta and bsqrta into a matrix
  # (This is the transpose of matrix X in the regression formula)
  m <- as.matrix(rbind(pull(data, !!sqrt_a), pull(data, !!b_sqrt_a)))

  # Calculate inverse of (m*transpose (m))*m to use in calculation
  # of least squares estimate of regression parameters
  # Ref: https://onlinecourses.science.psu.edu/stat501/node/38
  invm_m <- solve((m) %*% t(m)) %*% m

  # Multiply transformed yvals matrix element-wise by sqrta - this weights the sampled
  # yvals by a measure of population
  final_yvals <- yvals_transformed*pull(data, !!sqrt_a)

  # Define function to matrix multiply invm_m by a vector
  matrix_mult <- function(x) {invm_m %*% x}

  # Carry out iterations - matrix multiply invm_m by each column of
  # population-weighted yvals in turn
  temp <- apply(final_yvals, 2, matrix_mult)

  # Extract the b_sqrt_a and sqrt_a parameters
  params_bsqrta <- temp[2,]
  params_sqrta <- temp[1,]

  # RII only calculations
  if (rii == TRUE) {

    # Calculate the RII
    RII_results <- (params_bsqrta + params_sqrta)/params_sqrta

    # Split simulated SII/RIIs into 10 samples if reliability stats requested
    if (reliability_stat == TRUE) {
      SII_results <- matrix(params_bsqrta, ncol = 10)
      RII_results <- matrix(RII_results, ncol = 10)
    } else {
      SII_results <- matrix(params_bsqrta, ncol = 1)
      RII_results <- matrix(RII_results, ncol = 1)
    }

    # Apply multiplicative factor to RII if transform = FALSE
     if (multiplier < 0 & transform == FALSE) {
       RII_results <- 1/RII_results
     } else {
       RII_results <- RII_results
     }

    # Order simulated RIIs from lowest to highest
    sortresults_RII <- apply(RII_results, 2, sort, decreasing = FALSE)

  } else {

    # Split simulated SII/RIIs into 10 samples if reliability stats requested
    if (reliability_stat == TRUE) {
      SII_results <- matrix(params_bsqrta, ncol = 10)
    } else {
      SII_results <- matrix(params_bsqrta, ncol = 1)
    }
  }

    # Apply multiplicative factor to SII if transform = FALSE
     if (transform == FALSE) {
       SII_results <- SII_results * multiplier
     } else {
       SII_results <- SII_results
     }

  # Order simulated SIIs from lowest to highest
  sortresults_SII <- apply(SII_results, 2, sort, decreasing = FALSE)

  # Extract specified percentiles (2.5 and 97.5 for 95% confidence) and return
  # as confidence limits

  # position of lower percentile
  pos_lower <- round(repeats * (1 - confidence_value), digits = 0)
  # position of upper percentile
  pos_upper <- round(repeats * confidence_value, digits = 0)

  # Combine position indexes for SII CLs
  pos <- rbind(pos_lower, pos_upper)
  colnames(pos) <- formatC(confidence * 100, format = "f", digits = 1)

  results_SII <- data.frame(sortresults_SII[pos, , drop = FALSE])
  names(results_SII) <- paste0("Rep_", seq_along(results_SII))
  rownames(results_SII) <- paste0(
    rep(c("sii_lower", "sii_upper"), length(confidence)),
    rep(paste0(gsub("\\.", "_", formatC(confidence * 100, format = "f", digits = 1)), "cl"), each = 2)
  )

  if (isFALSE(rii)) {
    results <- data.frame(t(results_SII))
  }

  if (isTRUE(rii)) {
    results_RII <- data.frame(sortresults_RII[pos, , drop = FALSE])
    names(results_RII) <- paste0("Rep_", seq_along(results_RII))
    rownames(results_RII) <- paste0(
      rep(c("rii_lower", "rii_upper"), length(confidence)),
      rep(paste0(gsub("\\.", "_", formatC(confidence * 100, format = "f", digits = 1)), "cl"), each = 2)
    )

  results <- data.frame(t(bind_rows(results_SII, results_RII)))
  }

  results

}


# ------------------------------------------------------------------------------
#' SII reliability stats
#' @param CI_data A nested dataframe containing the SII and RII CIs for each rep
#' @param confidence Confidence level used to calculate the lower and upper confidence limits of SII;
#'        numeric between 0.5 and 0.9999 or 50 and 99.99; default 0.95
#' @param rii Option to return the Relative Index of Inequality (RII) with
#'   associated confidence limits
#'
#' @return a data frame
#'
#' @noRd
# ------------------------------------------------------------------------------

calc_reliability <- function(CI_data,
                             confidence,
                             rii) {

  groups <- group_vars(CI_data)

  reliabity_stats <- CI_data %>%
    mutate(
      reliabity_stats_data = purrr::map(.data$CI_calcs, function(x){
        # Calculate mean average difference in SII and RII from first rep
        diffs_sample_original <- x |>
          mutate(across(everything(), function(y) {abs(y - y[1])})) |>
          slice(-1)

        map(confidence, function(conf) {
          conf_formatted <-
            gsub("\\.", "_", formatC(conf * 100, format = "f", digits = 1))

          if (isTRUE(rii)) {
            diffs_sample_original |>
              select(contains(conf_formatted)) |>
              summarise(
                "sii_mad{conf_formatted}" := mean(c_across(contains("sii"))),
                "rii_mad{conf_formatted}" := mean(c_across(contains("rii")))
              )
          } else {
            diffs_sample_original |>
              select(contains(conf_formatted)) |>
              summarise(
                "sii_mad{conf_formatted}" := mean(c_across(contains("sii")))
              )
          }

        }) |>
          bind_cols()

      }
      )
    ) |>
    select(all_of(groups), "reliabity_stats_data") |>
    unnest("reliabity_stats_data")

}

# ------------------------------------------------------------------------------
#' Poisson Function for funnel plots for ratios and rates
#'
#' @noRd
#'
# ------------------------------------------------------------------------------


poisson_cis <- function(z, x_a, x_b) {
  # none of the following can occur based on Funnels.R
  # if (any(z < 0, x_a < 0, x_b < 0, x_b < x_a, x_a %% 1 > 0, x_b %% 1 > 0))
  #   return(NA)

  q <- 1
  tot <- 0
  s <- 0
  k <- 0

  while (any(k <= z, q > tot * 1e-10)) {
    tot <- tot + q
    if (k >= x_a & k <= x_b) s <- s + q
    if (tot > 1e30) {
      s <- s / 1e30
      tot <- tot / 1e30
      q <- q / 1e30
    }

    k <- k + 1
    q <- q * z / k

  }
  return(s / tot)
}


# ------------------------------------------------------------------------------
#' Function for funnel plots for ratios and rates
#'
#' @noRd
#'
# ------------------------------------------------------------------------------

poisson_funnel <- function(obs, p, side) {
  # None of the following can occur based on Funnels.R
  # if (any(obs < 0, p < 0, p > 1, obs %% 1 != 0)) return(NA)

  v <- 0.5
  dv <- 0.5

  if (side == "low") {

    # this is in the Excel macro code, but obs can't be 0 based on Funnels.R
    # if (obs == 0) return(0)

    while (dv > 1e-7) {
      dv <- dv / 2

      if (poisson_cis((1 + obs) * v / (1 - v),
                      obs,
                      10000000000) > p) {
        v <- v - dv
      } else {
        v <- v + dv
      }
    }
  } else if (side == "high") {

    while (dv > 1e-7) {
      dv <- dv / 2
      if (poisson_cis((1 + obs) * v / (1 - v),
                      0,
                      obs) < p) {
        v <- v - dv
      } else {
        v <- v + dv
      }
    }

  }
  p <- (1 + obs) * v / (1 - v)
  return(p)
}

# ------------------------------------------------------------------------------
#' Function for funnel plots for rates and ratios
#'
#' @noRd
#' @importFrom stats qchisq
#'
# ------------------------------------------------------------------------------


funnel_ratio_significance <- function(obs, expected, p, side) {
  if (obs == 0 & side == "low") {
    test_statistic <- 0
  } else if (obs < 10) {
    if (side == "low") {
      degree_freedom <- 2 * obs
      lower_tail_setting <- FALSE
    } else if (side == "high") {
      degree_freedom <- 2 * obs + 2
      lower_tail_setting <- TRUE
    }

    test_statistic <- qchisq(p = 0.5 + p / 2,
                             df = degree_freedom,
                             lower.tail = lower_tail_setting) / 2
  } else {
    if (side == "low") {
      obs_adjusted <- obs
      test_statistic <- obs_adjusted * (1 - 1 / (9 * obs_adjusted) -
                                          qnorm(0.5 + p / 2) / 3 / sqrt(obs_adjusted))^3
    } else if (side == "high") {
      obs_adjusted <- obs + 1
      test_statistic <- obs_adjusted * (1 - 1 / (9 * obs_adjusted) +
                                          qnorm(0.5 + p / 2) / 3 / sqrt(obs_adjusted))^3
    }
  }

  test_statistic <- test_statistic / expected
  return(test_statistic)
}

#' Calculate the proportion funnel point value for a specific population based
#' on a population average value
#'
#' Returns a value equivalent to the higher/lower funnel plot point based on the
#' input population and probability
#'
#' @param p numeric (between 0 and 1); probability to calculate funnel plot
#'   point (will normally be either 0.975 or 0.999)
#' @param population numeric; the population for the area
#' @param average_proportion numeric; the average proportion for all the areas
#'   included in the funnel plot (the sum of the numerators divided by the sum
#'   of the denominators)
#' @param side string; "low" or "high" to determine which funnel to calculate
#' @param multiplier  numeric; the multiplier used to express the final values
#'   (eg 100 = percentage); default 100
#' @return returns a value equivalent to the specified funnel plot point for the
#'   input population
#'
#' @noRd
#'
#' @author Sebastian Fox, \email{sebastian.fox@@phe.gov.uk}
#'

sigma_adjustment <- function(p, population, average_proportion, side, multiplier) {
  first_part <- average_proportion * (population /
                                        qnorm(p)^2 + 1)

  adj <- sqrt((-8 * average_proportion * (population /
                                            qnorm(p)^2 + 1))^2 - 64 *
                (1 / qnorm(p)^2 + 1 / population) *
                average_proportion * (population *
                                        (average_proportion * (population /
                                                                 qnorm(p)^2 + 2) - 1) +
                                        qnorm(p)^2 *
                                        (average_proportion - 1)))

  last_part <- (1 / qnorm(p)^2 + 1 /
                  population)

  if (side == "low") {
    adj_return <- (first_part - adj / 8) / last_part
  } else if (side == "high") {
    adj_return <- (first_part + adj / 8) / last_part
  }
  adj_return <- (adj_return /
                   population) * multiplier
  return(adj_return)
}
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
  if (any(is.na(years)) || !identical((min(years):max(years)), as.integer(years))) {
    error <- "years must be a single numeric value or a sequence in the format minyear:maxyear"
    return(error)
  }
  error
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
  if (length(required_area) != 1 || !is.character(required_area) || is.na(required_area)) {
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

    if (identical(statistic_field_error, "") && !is.numeric(data[[statistic]])) {
      statistic_field_error <- "statistic field must be numeric"
    }
  } else {
    statistic_field_error <- ""
  }

  # check data frame has data in relevant columns, i.e. not all NAs - only
  # if fields are identified
  if (numerator_field_error == "" & denominator_field_error == "" & statistic_field_error == "") {
    no_data_error <- check_df_data(data, value_type, numerator, denominator, statistic)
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
#______________________________________________________________________________#

