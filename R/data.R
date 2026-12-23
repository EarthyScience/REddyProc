#' Eddy covariance data from Tharandt, Germany
#'
#' The data frame 'EddyData.F' contains half-hourly eddy covariance measurements from Tharandt of the year 1998.
#' @format For each column, the attributes 'varnames' for the variable names and 'units' for the variable units are provided. \cr
#'   \describe{
#'   \item{Time stamp}{Year - Year provided with century 1998. \cr DoY - Day of year provided as 1 to 365 (or 1 to 366 in leap years). \cr Hour - Hour provided as decimal 0.0 to 23.5.}
#'   \item{Flux measurements}{NEE, LE, H}
#'   \item{Meteo measurements}{Rg, Tair, Tsoil, rH, VPD, Ustar}
#'   }
#' For processing of the example data see \href{../doc/useCase.html}{useCase vignette}.
#' @source The data originates from the CARBODATA CD.
#' @seealso \code{\link{REddyProc-package}}
#' @docType data
#' @usage data(Example_DETha98)
#' @keywords dataset
"Example_DETha98"

#' Eddy covariance data from Gebesee crop site, Germany
#'
#' The data frame 'DEGebExample' contains half-hourly eddy covariance measurements from Gebesee of the years 2004 to 2006.
#' @format For each column, the attributes 'varnames' for the variable names and 'units' for the variable units are provided. \cr
#'   \describe{
#'   \item{Time stamp}{ DateTime: POSIXct-time of the end of the half-hour period, Use as.POSIXlt(DateTime)$year to get hour, day of year, ...}
#'   \item{Flux measurements}{NEE}
#'   \item{Meteo measurements}{Rg, Tair, rH, VPD, Ustar}
#'   }
#' For processing of the example data see \code{vignette("DEGebExample")}.
#' @details DISCLAIMER: This example dataset should only be used for test purposes of the REddyProc R package.
#' For other uses, the data is openly available through the European Fluxes Database
#' (http://www.europe-fluxdata.eu/home/site-details?id=3)
#' and upon registration the current version can be downloaded there.
#' @source The data was downloaded from \code{http://www.europe-fluxdata.eu} at date 2016-01-25.
#' @seealso \code{\link{REddyProc-package}}
#' @docType data
#' @usage data(DEGebExample)
#' @keywords dataset
"DEGebExample"
