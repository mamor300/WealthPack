
#' Initial wealth values
#'
#' Randomly generated wealth values intended to represent the top 10% of American households by wealth.
#'
#' @format A vector with 13,128 numbers representing wealth of that many households
#' \describe{
#'   \item{w_list}{simulated observations}
#' }
w_list <- as.matrix(read.csv("data/w_list.csv"))

#' number of observations
n = length(w_list)

#' Time Periods
t = 50

#' The market-wide wealth shifts
#'
#' A simulated time-series using an ARMA structure intended to represent 100 years of market shifts based on performance of the past 100 years of the S&P 500
#'
#' @format A vector of length 100
#' \describe{
#'   \item{x}{simulated annual shifts in market value}
#' }
mar <- as.matrix(read.csv("data/mar.csv"))

#' The individual wealth shifts
#'
#' A series of simulated time-series using an ARMA structure intended to represent the annual shifts in individual wealth, independent of market shifts
#'
#' @format A matrix of length 13128 and width 100
#' \describe{
#'   \item{V1:V100}{simulated annual shifts in individual wealth}
#' }
ind <- as.matrix(read.csv("data/ind.csv"))

#' The impact of market shifts on individuals' wealth
#'
#' A randomly generated set of values from 0:1 representing each individual's exposure to market shifts
#'
#' @format A vector of length 13128
#' \describe{
#'   \item{imp}{impact of market shifts}
#' }
imp <- as.vector(read.csv("data/imp.csv")[,1])

#' The break points of tax brackets
#'
#' The lower bound of each taxable bracket, for each year
#'
#' @format A matrix of length 6 and width of 100
#' \describe{
#'   \item{V1:V100}{annual tax bracket thresholds}
#' }
breaks <- as.matrix(read.csv("data/breaks.csv"))

#' The taxes paid at the upper bound of each bracket
#'
#' Used to sum up total taxes owed, and dependent on inflation and breaks, sums total taxes paid at each rate
#'
#' @format A matrix of length 6 and width of 100
#' \describe{
#'   \item{V1:V100}{inflation-adjusted maximum taxes paid at each rate}
#' }
ub_taxes <- as.matrix(read.csv("data/ub_taxes.csv"))

#' Tax rates
#'
#' A series of values used to calculate marginal tax rates. This default sequence is progressive and taxes the wealthiest faster than growth
#'
#' @format A vector of length 7
#' \describe{
#'   \item{tax_rate}{7 values}
#' }
tax_rate <- as.matrix(read.csv("data/tax_rate.csv"))
