usethis::use_package("stats")
usethis::use_mit_license()

#' number of observations
#' @export
n = length(w_list)

#' Time Periods
#' @export
t = 50

#######################
# Functions
#######################

#' Simulate a time-series
#'
#' A standard time-series generator with a target mean, mu, and inferred alpha.
#'
#' @param n number of observations
#' @param mu target long-run mean of the time series
#' @param phi single-lag auto-regressive memory
#' @param alpha mu*(1-phi)
#' @param theta single-lag moving-average memory
#' @param sigma standard deviation of innovations
#' @param burn_in throwaway observations allowing for anomalies to dissipate
#' @return A time-series object with ARMA characteristics
#' @importFrom stats ts rnorm
#' @export
arma_simulator <- function(
    n = 1000,
    mu = 0.03,
    phi = 0.8,
    alpha = mu*(1-phi),
    theta = 0.99,
    sigma = 0.01,
    burn_in = 20) {
  p <- length(phi)
  q <- length(theta)
  total <- burn_in + n
  eps <- rnorm(total, mean = 0, sd = sigma)
  y <- numeric(total)

  for (t in seq_len(total)) {
    ar_part <- 0
    if (p > 0 && t > p) {
      ar_part <- sum(phi * y[(t - 1):(t - p)])
    }
    ma_part <- 0
    if (q > 0 && t > q) {
      ma_part <- sum(theta * eps[(t - 1):(t - q)])
    }
    y[t] <- alpha + ar_part + ma_part + eps[t]
  }

  ts(y[(burn_in + 1):total])
}

#' Simulate a non-negative time-series
#'
#' A standard time-series generator with a target mean, mu, and inferred alpha, clipping negative values
#'
#' @param n number of observations
#' @param mu target long-run mean of the time series
#' @param phi single-lag auto-regressive memory
#' @param alpha mu*(1-phi)
#' @param theta single-lag moving-average memory
#' @param sigma standard deviation of innovations
#' @param burn_in throwaway observations allowing for anomalies to dissipate
#' @return A non-negative time-series object with ARMA characteristics
#' @importFrom stats ts rnorm
#' @export
arma_simulator_pos <- function(
    n = 1000,
    mu = 0.03,
    phi = 0.8,
    alpha = mu*(1-phi),
    theta = 0.99,
    sigma = 0.01,
    burn_in = 20) {
  p <- length(phi)
  q <- length(theta)
  total <- burn_in + n
  eps <- rnorm(total, mean = 0, sd = sigma)
  y <- numeric(total)

  for (t in seq_len(total)) {
    ar_part <- 0
    if (p > 0 && t > p) {
      ar_part <- sum(phi * y[(t - 1):(t - p)])
    }
    ma_part <- 0
    if (q > 0 && t > q) {
      ma_part <- sum(theta * eps[(t - 1):(t - q)])
    }
    y[t] <- max(alpha + ar_part + ma_part + eps[t],0)
  }
  ts(y[(burn_in + 1):total])
}

# Setting global settings to remove sci notation
options(scipen = 999)

#' Millions
#'
#' Multiplies a number by 1 million
#'
#' @param number number
#' @return a number
#' @export
millions <- function(number = 1){
  number * 1000000
}

#' Billions
#'
#' Multiplies a number by 1 billion
#'
#' @param number number
#' @return a number
#' @export
billions <- function(number = 1){
  number * 1000000 * 1000
}

#' Trillions
#'
#' Multiplies a number by 1 trillion
#'
#' @param number number
#' @return a number
#' @export
trillions <- function(number = 1){
  number * 1000000 * 1000000
}

#######################
# Wealth Generation
#######################
#' Wealth Generator
#'
#' Generates a matrix of wealth growth over time
#'
#' @param data a vector of initial wealth values
#' @param periods a number specifying the number of time periods (default values understood to be annual)
#' @param impact a vector of length(data) specifying the impact of the overall market on each individual
#' @param market a time series of length(periods) specifying annual market shifts
#' @param individual a matrix with identical dimensions as w, specifying individual's annual independent wealth shifts
#' @return a vector selected by "output" of each observation's tax bracket, total tax paid, or after-tax wealth in the stated year
#' @export
wealthGen <- function(
    data = w_list,
    periods = t,
    impact = imp,
    market = mar,
    individual = ind
) {
  w <- matrix(NA_real_, nrow = n, ncol = periods)
  w[,1] <- data

  for(j in 2:periods) {
    w[,j] <- w[,j-1] * (1 + (imp * mar[j]) + ((1-imp) * ind[,j]))
  }
  w
}

#######################
# Tax
#######################
#' Wealth Tax
#'
#' Generates a matrix of different tax metrics given an initial vector of wealth values
#'
#' @param data a vector of initial wealth values
#' @param year a number from 1:t specifying the time period
#' @param bracket a matrix specifying the inflation-adjusted lower-bound of each taxable bracket
#' @param taxes_ub a matrix specifying the inflation-adjusted tax-burden at the top of each bracket
#' @param rate a vector specifying the marginal tax rates for each bracket
#' @param output a selector parameter taking any of "bracket", "tax", or "atw"
#' @return a vector selected by "output" of each observation's tax bracket, total tax paid, or after-tax wealth in the stated year
#' @export
wealthTax <- function(
    data = w_list,
    year = 1,
    bracket = breaks,
    taxes_ub = ub_taxes,
    rate = tax_rate,
    output = c("bracket", "tax", "atw")
) {

  output <- match.arg(output)
  w_tx <- matrix(NA_real_, nrow = length(data), ncol = 4)
  w_tx[,1] <- data

  for(i in 1:n) {
    w_tx[i,2] <- findInterval(w_tx[i], bracket[,year])
    w_tx[i,3] <- sum(
      taxes_ub[1:w_tx[i,2],year],
      rate[w_tx[i,2]+1] * (w_tx[i,1] - bracket[w_tx[i,2],year]))
    w_tx[i,4] <- w_tx[i,1] - w_tx[i,3]
  }
  w_out <- switch(
    output,
    bracket = w_tx[,2],
    tax = w_tx[,3],
    atw = w_tx[,4]
  )
}
