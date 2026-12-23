#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+++ R script with functions to convert and check data +++
#+++ Dependencies: <none>
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' help DateTimes
#'
#' Overview of functions helping with Timestamps and Dates
#' @details Functions helping with preparing and subsetting timestamps:
#' \itemize{
#' \item Convert different time formats to POSIX:
#' \code{\link{fConvertTimeToPosix}}
#' \item Convert JulianDate format used in Berkeley release to POSIXct:
#' \code{\link{BerkeleyJulianDateToPOSIXct}}
#' \item Return the first timestamp at (end_of_first_record_in_day) and the
#' last at midnight:
#' \code{\link{get_day_boundaries}}
#' \item Omit records before the start of the first full day and the end of
#' the last full day:
#' \code{\link{filter_entire_days}}
#' \item Subset data.frame to given years respecting the end-of-period
#' convention: \code{\link{filter_years_eop}}
#' }
#'
#' Back to \link{REddyProc-package}.
#' @author TW
#' @export
help_DateTimes <- function(
){
  "type ?help_DateTimes"
}

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+++ Time format conversion to POSIX
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' fConvertTimeToPosix
#'
#' Convert different time formats to POSIX
#' @details The different time formats are converted to POSIX (GMT) and a 'TimeDate'
#' column is prefixed to the data frame
#'
#' Implemented time formats:
#' \describe{
#' \item{YDH}{ year, day of year, hour in decimal
#' (e.g. 1998, 1, 10.5).
#' The day (of year) format is (1-365 or 1-366 in leap years).
#' The hour format is decimal time (0.0-23.5).
#' }
#' \item{YMDH}{year, month, day of month, hour in decimal
#' (e.g. 1998, 1, 1, 10.5)
#' The month format is (1-12)
#' The day (of month) format is (1-31).
#' }
#' \item{YMDHM}{year, month, day of month, integer hour, minute
#' (e.g. 1998, 1, 1, 10, 30)
#' The hour format is (0-23)
#' The minute format is (0-59)
#' }
#' }
#' @param Data.F Data frame with time columns to be converted
#' @param TFormat Abbreviation for implemented time formats,
#' see details
#' @param Year Column name of year
#' @param Month Column name of month
#' @param Day Column name of day
#' @param Hour Column name of hour
#' @param Min Column name of min
#' @param TName Column name of new column
#' @param TFormat.s deprecated
#' @param Year.s deprecated
#' @param Month.s deprecated
#' @param Day.s deprecated
#' @param Hour.s deprecated
#' @param Min.s deprecated
#' @param TName.s deprecated
#' @param tz timezone used to store the data. Advised to keep
#' GMT to avoid daytime shifting issues
#' @return Data frame with prefixed POSIX time column.
#' @seealso \code{\link{help_DateTimes}}
#'
#' \code{\link{REddyProc-package}}
#' @author AMM, TW
#' @examples
#' # See unit test in test_fConvertTimeToPosix for example
#' @export
fConvertTimeToPosix <- function(
  Data.F
  , TFormat = TFormat.s
  , Year = if (!missing(Year.s)) Year.s else 'none'
  , Month = if (!missing(Month.s)) Month.s else 'none'
  , Day = if (!missing(Day.s)) Day.s else 'none'
  , Hour = if (!missing(Hour.s)) Hour.s else 'none'
  , Min = if (!missing(Min.s)) Min.s else 'none'
  , TName = if (!missing(TName.s)) TName.s else 'DateTime'
  , TFormat.s
  , Year.s
  , Month.s
  , Day.s
  , Hour.s
  , Min.s
  , TName.s
  , tz = 'GMT'
){
  varNamesDepr <- c(
    "TFormat.s","Year.s","Month.s","Day.s","Hour.s","Min.s","TName.s")
  varNamesNew <- c(
    "TFormat","Year","Month","Day","Hour","Min","TName")
  iDepr = which(!c(
    missing(TFormat.s),missing(Year.s),missing(Month.s),missing(Day.s)
    ,missing(Hour.s),missing(Min.s),missing(TName.s)))
  if (length(iDepr)) warning(
    "Argument names ",varNamesDepr[iDepr]," have been deprecated."
    ," Please, use instead ", varNamesNew[iDepr])
  #!Attention with MDS pwwave output file: Do not use YDH since julday (day of year)
  # is 366 but year is already the next year, use YMDHM instead!
  #
  #Check if specified columns exist and are in data frame, with 'none' as dummy
  NoneCols.b <- c(Year, Month, Day, Hour, Min) %in% 'none'
  fCheckColNames(Data.F, c(Year, Month, Day, Hour, Min)[!NoneCols.b]
                 , 'fConvertTimeToPosix')
  fCheckColNum(Data.F, c(Year, Month, Day, Hour, Min)[!NoneCols.b]
               , 'fConvertTimeToPosix')
  if (TFormat == 'YDH') {
    if (any(c(Year, Day, Hour) == 'none') ) stop(
      'With time format \'YDH\' year, day of year (DoY), and hour '
      , 'need to be specified!')
    fCheckOutsideRange(
      Data.F, Year, c('<', 1000, '|', '>', 3000), 'fConvertTimeToPosix')
    fCheckOutsideRange(
      Data.F, Day, c('<', 1, '|', '>', 366), 'fConvertTimeToPosix')
    ## 366d-correction and 24h-correction to the first day in next year,
    ## see unit test in test_fConvertTimeToPosix.R for details.
    lYear.V.n <- Data.F[, Year]
    lDoY.V.n <- Data.F[, Day]
    lHour.V.n <- Data.F[, Hour] %/% 1
    lMin.V.n <- 60 * Data.F[, Hour] %% 1
    #Check time format
    #Important to set time zone to GMT to avoid problems
    # with daylight savings timeshifts
    # twutz 200316: the following caused chrashes instead of NA on leap years
    # Professor Ripley: As it will cause corruption in R 3.x, you must not call
    # strptime() with these particular invalid values.
    # lTime.V.p <- strptime(
    #   paste(lYear.V.n, lDoY.V.n, lHour.V.n, lMin.V.n, sep = '-')
    #   , format = '%Y-%j-%H-%M', tz = tz)
    #24h-correction: strptime will be NA for hour 24.0
    #(needs to be before 366d-correction since DoY changes!)
    #Hour24.b <- is.na(lTime.V.p) & (lHour.V.n == 24.0)
    Hour24.b <- (lHour.V.n == 24.0)
    lDoY.V.n[Hour24.b] <- 1 + lDoY.V.n[Hour24.b] #succeding day
    lHour.V.n[Hour24.b] <- 0.0
    #Recheck time format (twutz2003: errors on non-correct format)
    # lTime.V.p <- strptime(
    #   paste(lYear.V.n, lDoY.V.n, lHour.V.n, lMin.V.n, sep = '-')
    #   , format = '%Y-%j-%H-%M', tz = tz)
    #366d-correction: strptime will be NA for day 366 (or 367 in leap years)
    # DoY366.b <- is.na(lTime.V.p) &
    #   (lDoY.V.n == 366 | lDoY.V.n == 367) & (lHour.V.n == 0.0)
    max_doy <- ifelse(is_leap_year(lYear.V.n), 366, 365)
    DoY366.b <- (lDoY.V.n == max_doy+1) & (lHour.V.n == 0.0)
    lYear.V.n[DoY366.b] <- 1 + lYear.V.n[DoY366.b] #succeding year
    lDoY.V.n[DoY366.b] <- 1 #first day
    # check doy after correction for 24 hour leap year and next year
    max_doy <- ifelse(is_leap_year(lYear.V.n), 366, 365)
    is_invalid_doy <- lDoY.V.n < 1 | lDoY.V.n > max_doy
    if (sum(is_invalid_doy) > 0) {
      warning('fConvertTimeToPosix day of year outside (plausible) ',
              'range (1,365) or (1,366) for ',
              sum(is_invalid_doy),' cases! Invalid values with column \'', Day)
      lYear.V.n[is_invalid_doy] <- NA
    }
    #Set time format
    lTime.V.p <- strptime(
      paste(lYear.V.n, lDoY.V.n, lHour.V.n, lMin.V.n, sep = '-')
      , format = '%Y-%j-%H-%M', tz = tz)
    if (sum(is.na(lTime.V.p)) > 0)
      stop(
        sum(is.na(lTime.V.p))
        , ' errors in convert YDH to timestamp in rows: '
        , which(is.na(lTime.V.p)))
  } else if (TFormat == 'YMDH') {
    if (any(c(Year, Month, Day, Hour) == 'none') ) stop(
      'With time format \'YMDH\' year, month, day, and hour need to be specified!')
    ## YMDH - year, month, day of month, hour in decimal (e.g. 1998, 1, 1, 10.5)
    fCheckOutsideRange(
      Data.F, Year, c('<', 1000, '|', '>', 3000), 'fConvertTimeToPosix')
    ## The month format is (1-12)
    fCheckOutsideRange(
      Data.F, Month, c('<', 1, '|', '>', 12), 'fConvertTimeToPosix')
    ## The day format is day of month (1-31).
    fCheckOutsideRange(
      Data.F, Day, c('<', 1, '|', '>', 31), 'fConvertTimeToPosix')
    ## The hour format is decimal time (0.0-23.5)
    fCheckOutsideRange(
      Data.F, Hour, c('<', 0.0, '|', ' >= ', 24.0)
      , paste0('fConvertTimeToPosix (For format \'YMDH\' no 24h correction '
               ,'in old R versions (2.13 and below))'))
    ## No extra corrections.
    lYear.V.n <- Data.F[, Year]
    lMonth.V.n <- Data.F[, Month]
    lDay.V.n <- Data.F[, Day]
    lHour.V.n <- Data.F[, Hour] %/% 1
    lMin.V.n <- 60 * Data.F[, Hour] %% 1
    #Set time format, important to set time zone to GMT to avoid problems
    #with daylight savings timeshifts
    lTime.V.p <- strptime(
      paste(lYear.V.n, lMonth.V.n, lDay.V.n, lHour.V.n, lMin.V.n, sep = '-')
      , format = '%Y-%m-%d-%H-%M', tz = tz)
    if (sum(is.na(lTime.V.p)) > 0) stop(
      sum(is.na(lTime.V.p)), ' errors in convert YDH to timestamp in rows: '
      , which(is.na(lTime.V.p)))

  } else if (TFormat == 'YMDHM') {
    if (any(c(Year, Month, Day, Hour, Min) == 'none') ) stop(
      'With time format \'YMDHM\' year, month, day, hour and min '
      , 'need to be specified!')
    ## YMDHM - year, month, day of month, integer hour, minute (e.g. 1998, 1, 1, 10, 30)
    fCheckOutsideRange(
      Data.F, Year, c('<', 1000, '|', '>', 3000), 'fConvertTimeToPosix')
    ## The month format is (1-12)
    fCheckOutsideRange(
      Data.F, Month, c('<', 1, '|', '>', 12), 'fConvertTimeToPosix')
    ## The day format is day of month (1-31).
    fCheckOutsideRange(
      Data.F, Day, c('<', 1, '|', '>', 31), 'fConvertTimeToPosix')
    ## The hour format is (0-23)
    fCheckOutsideRange(
      Data.F, Hour, c('<', 0, '|', '>', 23)
      , 'fConvertTimeToPosix(YMDH no 24h correction)')
    ## The minute format is (0-59)
    fCheckOutsideRange(
      Data.F, Min, c('<', 0, '|', '>', 59)
      , 'fConvertTimeToPosix(YMDH no 24h correction)')
    ## No extra corrections.
    lYear.V.n <- Data.F[, Year]
    lMonth.V.n <- Data.F[, Month]
    lDay.V.n <- Data.F[, Day]
    lHour.V.n <- Data.F[, Hour]
    lMin.V.n <- Data.F[, Min]
    #Set time format, important to set time zone to GMT to avoid problems
    # with daylight savings timeshifts
    lTime.V.p <- strptime(
      paste(lYear.V.n, lMonth.V.n, lDay.V.n, lHour.V.n, lMin.V.n, sep = '-')
      , format = '%Y-%m-%d-%H-%M', tz = tz)
    if (sum(is.na(lTime.V.p)) > 0) stop(
      sum(is.na(lTime.V.p)), ' errors in convert YDH to timestamp in rows: '
      , which(is.na(lTime.V.p)))
  } else {
    stop('Unknown time format ', TFormat, '!')
  }
  #POSIXlt converted to POSIXct in data.frame... !
  Data.F <- cbind(lTime.V.p, Data.F)
  names(Data.F)[1] <- TName
  attr(Data.F[, TName], 'units') <- 'POSIXDate Time'
  attr(Data.F[, TName], 'varnames') <- TName
  message(
    'Converted time format \'', TFormat, '\' to POSIX with column name \''
    , TName, '\'.')
  Data.F
}

is_leap_year_of_date <- function(d){
  y <- as.POSIXlt(d)$year + 1900
  is_leap_year(y)
}

is_leap_year <- function (y){
  # https://r.789695.n4.nabble.com/Count-days-of-current-year-td875319.html
  y%%4 == 0 & (y%%100 != 0 | y%%400 == 0)
}

#' getTZone
#'
#' extracts the timezone attribute from POSIXct with default on missing
#' @param x POSIXct vector
#' @param default time zone returned,
#' if x has not timezone associated or attribute is the zero string
#' @seealso \code{\link{REddyProc-package}}
#' @examples
#' getTZone(as.POSIXct("2010-07-01 16:00:00", tz = "etc/GMT-1") )
#' getTZone(as.POSIXct("2010-07-01 16:00:00") )
#' # printed with local time zone, but actually has no tz attribute
#' getTZone(Sys.time())
#' @export
getTZone <- function(
  x
  , default = "GMT"
) {
  tzone <- attr(x, "tzone")
  if (length(tzone) && nzchar(tzone)) tzone else default
}

#' Get the timestep in fractional hours
#'
#' Get the timestep in fractional hours
#'
#' @param x Vector of POSIX timestamps of at least length 2.
#' @return Numeric scalar of the time difference of the first two entries
#'   in fraction hours.
#' @seealso \code{\link{REddyProc-package}}
#' @export
get_timestep_hours <- function(x){
  as.numeric(difftime(x[2],x[1], units = "hours"))
}

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' fCheckHHTimeSeries
#'
#' Check half-hourly time series data
#' @details The number of steps per day can be 24 (hourly) or 48 (half-hourly).
#'
#' The time stamp needs to be provided in POSIX time format,
#'
#' equidistant half-hours,
#'
#' and stamped on the half hour.
#'
#' The sEddyProc procedures require at least three months of data.
#'
#' Full days of data are preferred: the total amount of data rows should be
#' a multiple of the daily time step, and
#'
#' in accordance with FLUXNET standards, the dataset is spanning from the
#' end of the first (half-)hour (0:30 or 1:00, respectively) and
#' to midnight (0:00).
#' @param Time Time vector in POSIX format
#' @param DTS Number of daily time steps (24 or 48)
#' @param CallFunction Name
#' of function called from
#' @param Time.V.p deprecated
#' @param DTS.n deprecated
#' @param CallFunction.s deprecated
#' @return Function stops on errors.
#' @seealso \code{\link{REddyProc-package}}
#' @author AMM
#' @export
fCheckHHTimeSeries <- function(
  Time = Time.V.p
  , DTS = DTS.n
  , CallFunction = if (!missing(CallFunction.s)) CallFunction.s else ''
  , Time.V.p
  , DTS.n
  , CallFunction.s
) {
  varNamesDepr <- c("Time.V.p","DTS.n","CallFunction.s")
  varNamesNew <- c("Time","DTS","CallFunction")
  iDepr = which(!c(missing(Time.V.p),missing(DTS.n),missing(CallFunction.s)))
  if (length(iDepr)) warning(
    "Argument names ",varNamesDepr[iDepr]," have been deprecated."
    ," Please, use instead ", varNamesNew[iDepr])
  if (DTS != 24 && DTS != 48) stop(
    CallFunction, ':::fCheckHHTimeSeries::: Daily time step need to be '
    , 'hourly (24) or half-hourly (48). The following value is not valid: '
    , DTS, '!')
  if (!inherits(Time, 'POSIXt') ) stop(
    CallFunction, ':::fCheckHHTimeSeries::: Provided time stamp data not '
    , 'in POSIX time format!')
  NotDistHH.b <- as.numeric(Time[2:length(Time)]) -
    as.numeric(Time[1:(length(Time) - 1)]) != (24 / DTS * 60 * 60)
  NotDistHH.i <- sum(NotDistHH.b)
  if (NotDistHH.i > 0) stop(
    CallFunction, ':::fCheckHHTimeSeries::: Time stamp is not equidistant '
    , '(half-)hours in rows: ', paste(which(NotDistHH.b), collapse = ", "))
  NotOnHH.i <- sum(as.numeric(Time) %% (24 / DTS * 60 * 60) != 0)
  if (NotOnHH.i > 0) stop(
    CallFunction, ':::fCheckHHTimeSeries::: Time step is not stamped at '
    , 'half-hours in rows: '
    , which(as.numeric(Time) %% (24 / DTS * 60 * 60) != 0))
  if (length(Time) < (3 * 30 * DTS) ) stop(
    CallFunction, ':::fCheckHHTimeSeries::: Time series is shorter than '
    , '90 days (three months) of data: '
    , 3 * 30 - length(Time) / DTS, ' days missing!')
  Residual.i <- length(Time) %% DTS
  if (Residual.i != 0) warning(
    CallFunction, ':::fCheckHHTimeSeries::: Data not provided in full '
    , 'days (multiple of daily time step). One day only has '
    , Residual.i , ' (half-)hours!')
  if (DTS == 48 &&
      !(as.POSIXlt(Time[1])$hour == 0 &&
        as.POSIXlt(Time[1])$min == 30) )
    warning(
      CallFunction, ':::fCheckHHTimeSeries::: Time stamp of first data row '
      , 'is not at the end of the first half-hour: '
      , format(Time[1], '%H:%M'), ' instead of 00:30!')
  if (DTS == 24 &&
      !(as.POSIXlt(Time[1])$hour == 1 &&
        as.POSIXlt(Time[1])$min == 00) )
    warning(
      CallFunction, ':::fCheckHHTimeSeries::: Time stamp of first data '
      , 'row is not at the end of the first hour: '
      , format(Time[1], '%H:%M'), ' instead of 01:00!')
  if (!(as.POSIXlt(Time[length(Time)])$hour == 0 &&
        as.POSIXlt(Time[length(Time)])$min == 0) )
    warning(
      CallFunction, ':::fCheckHHTimeSeries::: The last time '
      , 'stamp is not midnight: 0:00!')
}

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' fFullYearTimeSteps
#' Generate vector with (half-)hourly time steps of full year, stamped in the
#' center of time unit
#' @param Year.i Data frame to be converted
#' @param DTS.n Daily time steps
#' @param CallFunction.s Name of function called from
#' @param tz timezone used to store the data. Advised to keep
#' GMT to avoid daytime shifting issues
#' @return Vector with time steps of full year in POSIX format
#' @author AMM
#' @noRd
fFullYearTimeSteps <- function(
  Year.i
  , DTS.n
  , CallFunction.s = ''
  #TEST: Year.i <- 2008; DTS.n <- 48
  , tz = 'GMT'
)
{
  if (DTS.n == 48) {
    TimeStart.n <- strptime(paste(Year.i, 1, 1, 0, 15, sep = '-'), format = '%Y-%m-%d-%H-%M', tz = tz)
    TimeEnd.n <- strptime(paste(Year.i, 12, 31, 23, 45, sep = '-'), format = '%Y-%m-%d-%H-%M', tz = tz)
  } else if (DTS.n == 24) {
    TimeStart.n <- strptime(paste(Year.i, 1, 1, 0, 30, sep = '-'), format = '%Y-%m-%d-%H-%M', tz = tz)
    TimeEnd.n <- strptime(paste(Year.i, 12, 31, 23, 30, sep = '-'), format = '%Y-%m-%d-%H-%M', tz = tz)
  } else {
    stop(CallFunction.s, ':::fFullYearTimeSteps::: Only implemented for 24 or 48 daily time steps, not ', DTS.n , '!')
  }
  #DateTime vector with (half-)hourly time stamps
  #Time.F.p <- data.frame(sDateTime = seq(TimeStart.n, TimeEnd.n, (24 / DTS.n * 60 * 60)))
  FullTime.V.p <- seq(TimeStart.n, TimeEnd.n, (24 / DTS.n * 60 * 60))
  FullTime.V.p
}

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' fExpandToFullYear
#' Generate vector with (half-)hourly time steps of full year, stamped in
#' the middle of time unit
#' @details Function to expand vectors to full year, e.g. to plot in correct time format
#' @param Time.V.p Time stamp in POSIX time format
#' @param Data.V.n Data vector to be expanded
#' @param Year.i Year (e.g. to plot)
#' @param DTS.n Daily time steps
#' @param CallFunction.s Name of function called from
#' @param tz timezone used, advised to keep default
#' @return Expanded time and data vector as data frame
#' @author AMM
#' @noRd
fExpandToFullYear <- function(
  Time.V.p
  , Data.V.n
  , Year.i
  , DTS.n
  , CallFunction.s = ''
  #TEST: Time.V.p <- sDATA$sDateTime; DTS.n <- 48
  , tz = getTZone(Time.V.p)
)
{
  # Check if year within time span of data set
  if (sum(Year.i == as.numeric(format(Time.V.p, '%Y'))) == 0)
    stop(CallFunction.s, ':::fExpandToFullYear::: Year ', Year.i
         , ' not within time span of this dataset!')
  SubCallFunc.s <- paste(CallFunction.s, 'fExpandToFullYear', sep = ':::')
  FullYear.V.p <- fFullYearTimeSteps(Year.i, DTS.n, SubCallFunc.s, tz = tz)
  TimeYear.V.p <- Time.V.p[(Year.i == as.numeric(format(Time.V.p, '%Y')))]
  DataYear.V.n <- Data.V.n[(Year.i == as.numeric(format(Time.V.p, '%Y')))]

  if (sum(!is.na(DataYear.V.n)) == 0) {
    ExpData.F.n <- data.frame(DateTime = FullYear.V.p, Data = rep(NA_real_, length(FullYear.V.p)))
    warning(CallFunction.s, ':::fExpandToFullYear::: Variable \'', attr(Data.V.n, 'varnames'), '\' contains no data for year ', Year.i, '!')
  } else if (length(TimeYear.V.p) != length(FullYear.V.p)) {
    ExpData.F.n <- tmp1 <- left_join(
      data.frame(DateTime = FullYear.V.p), data.frame(DateTime = TimeYear.V.p, Data = DataYear.V.n),
      by = "DateTime")
  } else {
    ExpData.F.n <- tmp2 <- data.frame(DateTime = TimeYear.V.p, Data = DataYear.V.n)
  }
  # convert to tzone as if parsed from string without timezone (changes absolute time)
  ExpData.F.n$DateTime <- force_tz(ExpData.F.n$DateTime, tzone = tz)
  attr(ExpData.F.n$Data, 'varnames') <- attr(Data.V.n, 'varnames')
  attr(ExpData.F.n$Data, 'units') <- attr(Data.V.n, 'units')

  ExpData.F.n
}

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' fGetBeginOfEddyPeriod
#' Get the begin time of a half-hour period, that is denoted by its end time.
#' @details The timestamp of an Eddy record denotes the end of a half-hour period.
#' This function gets the time, half an hour before
#' @param Time.V.p Time stamp in POSIXct time format
#' @param DTS.n Daily time steps
#' @return integer vector of length(Time.V.p): of times shifted by half an hour.
#' @author TW
#' @noRd
fGetBeginOfEddyPeriod <- function(
  Time.V.p
  , DTS.n = 48L
  #TEST: fGetBeginOfEddyPeriod(as.POSIXct(strptime(c("2015-01-01 00:00:00", "2015-01-01 00:30:00"), format = "%Y-%m-%d %H:%M:%S")) )
)
{
  #
  # substract halv hour, i.e. 1800seconds, to get start of period
  Time.V.p-as.integer(24L / DTS.n * 60L * 60L)
}

#' fGetEndOfEddyPeriod
#' Get the end time of a half-hour period, that is denoted by its beginning time
#' @param Time.V.p Time stamp in POSIXct time format
#' @param DTS.n Daily time steps
#' @return integer vector of length(Time.V.p): of times shifted by half an hour.
#' @author TW
#' @noRd
fGetEndOfEddyPeriod <- function(
  Time.V.p
  , DTS.n = 48L
  #TEST: fGetEndOfEddyPeriod(as.POSIXct(strptime(c("2014-12-31 23:00:00", "2014-12-31 23:30:00"), format = "%Y-%m-%d %H:%M:%S")) )
)
{
  # add halv hour, i.e. period in seconds, to get start of period
  Time.V.p + as.integer(24L / DTS.n * 60L * 60L)
}

#' fGetYearOfEddyPeriod
#' get the Year from a POSIXct, with new Year (1.1. 00:00) belongs to the old year.
#' @details The timestamp of an Eddy record denotes the end of a half-hour period.
#' If the end is NewYear, e.g. 1.1.2015 00:00) the half hour period is still in the old year.
#' @param Time.V.p Time stamp in POSIXct time format
#' @param DTS.n Daily time steps
#' @return integer vector of length(Time.V.p): of calendar years
#' @author TW
#' @noRd
fGetYearOfEddyPeriod <- function(
  Time.V.p
  , DTS.n = 48L
  #TEST: fGetYearOfEddyPeriod(as.POSIXct(strptime(c("2015-01-01 00:00:00", "2015-01-01 00:30:00"), format = "%Y-%m-%d %H:%M:%S")) )
)
{
  #
  year <- 1900L + as.POSIXlt(fGetBeginOfEddyPeriod(Time.V.p, DTS.n))$year
  year
}

#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+++ Gap / NA conversion
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' fConvertGapsToNA
#' Converts all gap flags to NA
#' @param Data.F Data frame to be converted
#' @param GapFlag.n Flag value used for gaps, defaults to -9999.0
#' @return Data frame with NAs instead of gaps.
#' @author AMM
#' @noRd
fConvertGapsToNA <- function(
  Data.F
  , GapFlag.n =-9999.0
  #TEST: Data.F <- ResultData.D
)
{
  Gaps.i <- sum(Data.F == GapFlag.n, na.rm = T)
  Data.F[Data.F == GapFlag.n] <- NA_real_
  message('Number of \'', GapFlag.n, '\' convertered to NA: ', Gaps.i)

  Data.F
}

#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' fConvertNAsToGap
#' Converts all NAs to gap flag
#' @param Data.F Data frame to be converted
#' @param GapFlag.n Flag value used for gaps, defaults to -9999.0
#' @return Data frame with gap value instead of NAs.
#' @author AMM
#' @noRd
fConvertNAsToGap <- function(
  Data.F
  , GapFlag.n =-9999.0
  #TEST: Data.F <- ResultData.D
)
{
  Gaps.i <- sum(is.na(Data.F))
  Data.F[is.na(Data.F)] <- GapFlag.n
  message('Number of NA convertered to \'', GapFlag.n, '\': ', Gaps.i)

  Data.F
}

#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' fCalcLengthOfGaps
#' Calculate length of gaps (with flag NA) in specified vector
#' @param Data.V.n Numeric vector with gaps (missing values, NAs)
#' @return An integer vector with length of gap since start of gap.
#' @author AMM
#' @noRd
fCalcLengthOfGaps <- function(
  Data.V.n
)
  # TEST: Data.V.n <- sDATA$NEE
{
  Data.V.b <- is.na(Data.V.n)
  #Determine cumulative sums of gaps
  CumSum.V.n <- cumsum(Data.V.b)
  #Calculate sum from start of gap
  LenGaps.V.n <- CumSum.V.n-cummax((!Data.V.b) * CumSum.V.n)

  LenGaps.V.n
}

#' fInterpolateGaps
#' Interpolate linearly between gaps, with constant values at beginning / end
#' @param Data.V.n Numeric vector with gaps (missing values, NAs)
#' @return Numeric with NAs linearly interpolated.
#' @author AMM
#' @noRd
fInterpolateGaps <- function(
  Data.V.n
)
  # TEST: Data.V.n <- sDATA$NEE
{
  # Fill in both ends to have constant interpolation with first / last value
  Data.V.n[1] <- Data.V.n[which(!is.na(Data.V.n))[1]]
  Data.V.n[length(Data.V.n)] <- Data.V.n[rev(which(!is.na(Data.V.n)))[1]]
  # Linear interpolation between all points
  Filled.V.n <- approx(seq_along(Data.V.n)[!is.na(Data.V.n)], Data.V.n[!is.na(Data.V.n)], xout = seq_along(Data.V.n))$y
  Filled.V.n
}
.tmp.f <- function(){
  # Nice plot to see interpolation
  plot(seq_along(Data.V.n), Data.V.n)
  points(Filled.V.n, col = 2, pch = " * ")
}

#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' Check and set quality flag
#'
#' Generate new vector from data and quality flag column.
#' @param Data.F Data frame
#' @param Var.s Variable to be filtered
#' @param QFVar.s Quality flag of variable to be filtered
#' @param QFValue.n Numeric value of quality flag for _good_ data, other data is set to missing
#' @param CallFunction.s Name of function called from
#' @details Quality flag will be applied to variable - unless quality flag variables is called 'none' (dummy).
#' @return Numeric vector with _good_ data.
#' @author AMM
#' @noRd
fSetQF <- function(
  Data.F
  , Var.s
  , QFVar.s
  , QFValue.n
  , CallFunction.s = ''
)
  # TEST: Data.F <- EddyData.F; Var.s <- 'NEE'; QFVar.s <- 'QF'; QFValue.n <- 0; CallFunction.s = 'dummy'
{
  # Check if specified columns exist and are numeric
  SubCallFunc.s <- paste(CallFunction.s, 'fSetQF', sep = ':::')
  fCheckColNames(Data.F, c(Var.s, QFVar.s), SubCallFunc.s)
  fCheckColNum(Data.F, c(Var.s, QFVar.s), SubCallFunc.s)

  if (QFVar.s != 'none') {
    # Check quality flag value
    if (fCheckValNum(QFValue.n) != T)
      stop(CallFunction.s, ':::fSetQF::: Quality flag \'', QFVar.s, '\' has a non-numeric value: ', QFValue.n, '!')
    # Only use data values when good data (quality flag is equal to flag value)
    Var.V.n <- ifelse(Data.F[, QFVar.s] == QFValue.n, Data.F[, Var.s], NA_real_)
    if (sum(!is.na(Var.V.n)) == 0)
      warning(CallFunction.s, ':::fSetQF::: Variable \'', Var.s, '\' contains no data after applying quality flag \'', QFVar.s, '\' with value ', QFValue.n, '!')
  } else {
    # Use all data
    Var.V.n <- Data.F[, Var.s]
    if (sum(!is.na(Var.V.n)) == 0)
      warning(CallFunction.s, ':::fSetQF::: Variable \'', Var.s, '\' contains no data!')
  }
  # Add units
  attr(Var.V.n, 'units') <- attr(Data.F[[Var.s]], 'units')
  attr(Var.V.n, 'varnames') <- if (QFVar.s == 'none') { paste(Var.s, sep = '')
  } else { paste(Var.s, '.', QFVar.s, '_', round(QFValue.n, digits = 3), sep = '') }

  Var.V.n
}

#' fFilterAttr
#' filter, i.e. subset rows, a data.frame with keeping attributes (e.g. units) of the columns
#' @param x data frame to filter
#' @param isFiltered.v boolean vector specifying which rows to keep
#' @return \code{x[, isFiltered.v]} with column attributes preserved
#' @noRd
fFilterAttr <- function(
  x
  , isFiltered.v
) {
  if (!is.data.frame(x)) stop("fFilterAttr error: expected first argument to be a data.frame, but was ", class(x))
  ans <- x[isFiltered.v, ]
  for (i in 1:ncol(x) ) {
    attributes(ans[[i]]) <- attributes(x[[i]])
  }
  ans
}

#' fKeepColumnAttributes
#'
#' Copy column attributes after processing a data.frame
#' @details The columns of the resulting data.frame that match a column name in x
#' will get the same attributes as in x.
#' @param x data.frame to be processed
#' @param FUN \code{function(x::data.frame, ...) -> data.frame} to be applied
#' @param ... additional arguments to FUN
#' @return result of \code{function(x, ...)} with column attributes preserved
#' @seealso \code{\link{REddyProc-package}}
#' @export
fKeepColumnAttributes <- function(
  x,
  FUN,
  ...
) {
  if (!is.data.frame(x)) stop(paste0(
    "fKeepColumnAttributes: expected first argument to be a data.frame, ",
    "but was ", class(x)))
  ans <- FUN(x, ...)
  for (i in names(x) ) {
    if (!is.null(attributes(ans[[i]]))) attributes(ans[[i]]) <- attributes(x[[i]])
  }
  ans
}

#---------------------------------------------
#' detect runs of equal values
#'
#' @param x vector to check for runs
#' @param minNRunLength minimum run length to report
#' @return data.frame with columns
#' \item{index}{starting index of runs}
#' \item{nRep}{length of the run}
#' @noRd
.runLength <- function(
  x
  , minNRunLength = 2
){
  #TODO implement na.rm = TRUE to not interreput runs by NA
  # problems, with na.omit() indices are hard to transfer back
  # with fillNAFoward, NAs after a value are counted as repeats, even if
  # the value after NA is different
  rl <- rle(x)$lengths
  rlc <- cumsum(rl) + 1 - rl
  iiRun <- which(rl >= minNRunLength)
  iRun <- rlc[iiRun]
  data.frame(
    index = iRun
    , nRep = rl[iiRun]
  )
}

#' filterLongRunsInVector
#'
#' replace runs of numerically equal values by NA
#' @param x vector in which to replace long runs
#' @param minNRunLength minimum length of a run to replace.
#' Defaults to 4 hours in half-hourly spaced data.
#' @param replacement value replacing the original values in long run
#' @param na.rm set to FALSE if NA values interrupt runs
#' @return vector \code{x} with long runs replaced by NA
#' @seealso \code{\link{REddyProc-package}}
#' @export
filterLongRunsInVector <- function(
  x
  , minNRunLength = 8
  , replacement = NA
  , na.rm = TRUE
){
  y <- if (isTRUE(na.rm)) x[!is.na(x)] else x
  if (!length(y)) return(x)
  rl <- .runLength(y, minNRunLength = minNRunLength)
  if (!nrow(rl)) return(x)
  for (iRow in 1:nrow(rl)) {
    ind <- rl$index[iRow] - 1 + (1:rl$nRep[iRow])
    y[ind] <- replacement
  }
  ans <- if (isTRUE(na.rm)) {
    ans <- x
    ans[!is.na(x)] <- y
    ans
  } else y
  ans
}

#' filterLongRuns
#'
#' replace runs, i.e sequences of numerically equal values, by NA
#' @details Longer runs, i.e. sequences of numerically identical values,
#' in a series of measurements hint to
#' problems during a noisy measurement, e.g. by sensor malfunction due to
#' freezing.
#' This function, replaces such values in such runs to indicate missing values.
#' @param data data.frame with columns to filter
#' @param colNames string vector of names indicating which columns to filter
#' @param ... further arguments to \code{\link{filterLongRunsInVector}}
#' such as \code{minNRunLength}.
#' @return data.frame \code{ans} with long runs in specified columns replaced by NA
#' @seealso \code{\link{REddyProc-package}}
#' @export
filterLongRuns <- function(
  data
  , colNames
  , ...
){
  ans <- data %>% mutate_at( colNames, filterLongRunsInVector, ...)
  ans
}

#' get day boundaries
#'
#' Return the first timestamp at (end_of_first_record_in_day) and the last at midnight
#' @param dt vector of equidistant POSIXt timestamps with several records a day, usually 48
#' @seealso \code{\link{help_DateTimes}}, \code{\link{filter_entire_days}}
#'
#' \code{\link{REddyProc-package}}
#' @export
get_day_boundaries <- function(
    dt
    ) {
  #daily time steps
  DTS <- 24/as.numeric(difftime(dt[2],dt[1], units="hours"))
  dts_start = head(dt, DTS)
  dt_daystart = dts_start[which(
    as.POSIXlt(dts_start)$hour + as.POSIXlt(dts_start)$min/60 == 24/DTS)]
  dts_end = tail(dt, DTS)
  dt_dayend =  dts_end[which(
    as.POSIXlt(dts_end)$hour + as.POSIXlt(dts_end)$min/60 == 0)]
  c(dt_daystart, dt_dayend)
}

#' filter entire days
#'
#' Omit records before the start of the first full day and the end of the last full day
#' @details Column attributes such as 'units' are kept.
#' @param df data.frame with column col_time of equidistant
#' @param col_time Name of the column with the equidistant timesteps
#' @seealso \code{\link{help_DateTimes}}, \code{\link{get_day_boundaries}}
#' \code{\link{fKeepColumnAttributes}}
#'
#' \code{\link{REddyProc-package}}
#' @export
filter_entire_days <- function(
  df
  , col_time = "DateTime"
) {
  daybounds = get_day_boundaries(df[[col_time]])
  fKeepColumnAttributes(df, function(df){
    df[between(df[[col_time]], daybounds[1], daybounds[2]),]
  })
}

#' filter years eop
#'
#' Subset data.frame to given years respecting the end-of-period convention
#' @details The end-of-period (usually end-of-half-hour) convention
#' in the Fluxnet community results in midnight
#' and new-year being the last record of the previous day or the year respectively,
#' although POSIXt function will report the next day or year respectively.
#'
#' Column attributes such as 'units' are kept.
#' @param df data.frame with column col_time of equidistant
#' @param years integer vector of years of the form \code{c(1998, 1998)}
#' @param col_time Name of the column with the equidistant timesteps
#' @seealso \code{\link{help_DateTimes}}, \code{\link{filter_entire_days}}
#' \code{\link{fKeepColumnAttributes}}
#'
#' \code{\link{REddyProc-package}}
#' @export
filter_years_eop <- function(
  df
  , years
  , col_time = "DateTime"
) {
  # shift time-stamp by 1 minute to the past to move midnight to previous day
  fKeepColumnAttributes(df, function(df){
    df %>% filter((as.POSIXlt(.data[[col_time]]-1*60)$year+1900) %in% years)
  })
}

