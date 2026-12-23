#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+++ R script with sEddyProc R5 reference class definition and methods +++
#+++ Dependencies: DataFunctions.R, package 'methods' for R5 reference class
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+++ sEddyProc class: Initialization
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' sEddyProc
#'
#' create an instance of class \code{\link{sEddyProc-class}}
#' @param ... not used.
#' @seealso \code{\link{REddyProc-package}}
#' @author (Department for Biogeochemical Integration at MPI-BGC, Jena, Germany)
#' @name sEddyProc
#' @usage sEddyProc(...)
NULL

# documented as a NULL block, not attached to setRefClass, so that roxygen
# does not add a second Methods section from the R5 method docstrings
#' Class \code{"sEddyProc"}
#'
#' R5 reference class for processing of site-level half-hourly eddy data
#' @section Extends:
#' All reference classes extend and inherit methods from \code{"\linkS4class{envRefClass}"}.
#' @section Fields:
#' private, not to be accessed directly:
#'   \describe{
#'     \item{\code{sID}:}{Object of class \code{character} with Site ID }
#'     \item{\code{sDATA}:}{Object of class \code{data.frame}  with (fixed) site data }
#'     \item{\code{sINFO}:}{Object of class \code{list}  with site information }
#'     \item{\code{sLOCATION}:}{Object of class \code{list}  with site location information }
#'     \item{\code{sTEMP}:}{Object of class \code{data.frame} of (temporary) result data }
#'     \item{\code{sUSTAR_DETAILS}:}{Object of class \code{list} with results from uStar Threshold estimation }
#'     \item{\code{sUSTAR}:}{Object of class \code{data.frame} with uStar thresholds per aggregation mode and season }
#'     \item{\code{sUSTAR_SCEN}:}{Object of class \code{data.frame} with uStar thresholds per season }
#'   }
#' @section Methods:
#'   Setup, import and export
#'   \describe{
#'     \item{For creating the sEddyProc instance, see \code{\link{sEddyProc_initialize}(ID.s, Data.F, ColNames.V.s, ColPOSIXTime.s, DTS.n, ColNamesNonNumeric.V.s, Lat_deg.n, Long_deg.n, TimeZone_h.n, ...)}}{}
#'     \item{\code{\link{sEddyProc_sSetLocationInfo}(Lat_deg.n, Long_deg.n, TimeZone_h.n)}}{}
#'     \item{\code{\link{sEddyProc_sExportResults}(isListColumnsExported)}}{}
#'     \item{\code{\link{sEddyProc_sExportData}()}}{}
#'     \item{\code{\link{sEddyProc_sGetData}()}}{}
#'   }
#'
#'   uStar threshold estimation
#'   \describe{
#'     \item{\code{\link{sEddyProc_sSetUStarSeasons}(seasonFactor)}}{}
#'     \item{\code{\link{sEddyProc_sEstimateUstarScenarios}(ctrlUstarEst, ctrlUstarSub, UstarColName, NEEColName, TempColName, RgColName, ..., seasonFactor, nSample, probs, isVerbose, suppressWarningsAfterFirst)}}{}
#'     \item{\code{\link{sEddyProc_sGetEstimatedUstarThresholdDistribution}()}}{}
#'     \item{\code{\link{sEddyProc_sGetUstarSuffixes}()}}{}
#'     \item{\code{\link{sEddyProc_useAnnualUStarThresholds}()}}{}
#'     \item{\code{\link{sEddyProc_useSeasonalUStarThresholds}()}}{}
#'     \item{\code{\link{sEddyProc_sGetUstarScenarios}()}}{}
#'     \item{\code{\link{sEddyProc_sSetUstarScenarios}(uStarTh, uStarSuffixes)}}{}
#'     \item{\code{\link{sEddyProc_sPlotNEEVersusUStarForSeason}(season.s, Format.s, Dir.s, UstarColName, NEEColName, TempColName, WInch, HInchSingle, ...)}}{}
#'     \item{private:}{
#'      \describe{
#'        \item{\code{\link{sEddyProc_sEstUstarThresholdDistribution}(ctrlUstarEst.l, ctrlUstarSub.l, UstarColName, NEEColName, TempColName, RgColName, ..., seasonFactor, seasonFactorsYear, nSample, probs, verbose.b)}}{}
#'        \item{\code{\link{sEddyProc_sEstUstarThold}(UstarColName, NEEColName, TempColName, RgColName, ...)}}{}
#'        \item{\code{\link{sEddyProc_sEstUstarThreshold}(UstarColName, NEEColName, TempColName, RgColName, ..., isWarnDeprecated)}}{}
#'        \item{\code{\link{sEddyProc_update_ustarthreshold_columns}()}}{}
#'      }
#'     }
#'   }
#'
#'   Gapfilling
#'   \describe{
#'     \item{\code{\link{sEddyProc_sCalcPotRadiation}(useSolartime.b)}}{}
#'     \item{\code{\link{sEddyProc_sMDSGapFillUStarScens}(...)}}{
#'      \describe{
#'        \item{\code{\link{sEddyProc_sMDSGapFill}(Var.s, QFVar.s, QFValue.n, V1.s, T1.n, V2.s, T2.n, V3.s, T3.n, FillAll.b, Verbose.b, Suffix.s)}}{}
#'        \item{\code{\link{sEddyProc_sMDSGapFillAfterUStarDistr}(..., UstarThres.df, UstarSuffix.V.s)}}{}
#'        \item{\code{\link{sEddyProc_sMDSGapFillAfterUstar}(FluxVar.s, UstarVar.s, UstarThres.df, UstarSuffix.s, FlagEntryAfterLowTurbulence.b, isFilterDayTime, swThr, RgColName, ...)}}{}
#'      }
#'     }
#'     \item{private:}{
#'      \describe{
#'        \item{\code{\link{sEddyProc_sFillMDC}(WinDays.i, Verbose.b)}}{}
#'        \item{\code{\link{sEddyProc_sFillLUT}(WinDays.i, V1.s, T1.n, V2.s, T2.n, V3.s, T3.n, V4.s, T4.n, V5.s, T5.n, Verbose.b)}}{}
#'        \item{\code{\link{sEddyProc_sFillInit}(Var.s, QFVar.s, QFValue.n, FillAll.b)}}{}
#'      }
#'     }
#'   }
#'
#'   Flux partitioning
#'   \describe{
#'     \item{\code{\link{sEddyProc_sFillVPDFromDew}(...)}}{}
#'     \item{\code{\link{sEddyProc_sMRFluxPartitionUStarScens}(..., uStarScenKeep)}}{
#'      \describe{
#'        \item{\code{\link{sEddyProc_sMRFluxPartition}(FluxVar.s, QFFluxVar.s, QFFluxValue.n, TempVar.s, QFTempVar.s, QFTempValue.n, RadVar.s, Lat_deg.n, Long_deg.n, TimeZone_h.n, T_ref.n, Suffix.s, debug.l, parsE0Regression)}}{}
#'      }
#'     }
#'     \item{\code{\link{sEddyProc_sGLFluxPartitionUStarScens}(..., isWarnReplaceColumns, warnOnOtherErrors, controlGLPart)}}{
#'      \describe{
#'        \item{\code{\link{sEddyProc_sGLFluxPartition}(..., debug.l, isWarnReplaceColumns)}}{}
#'      }
#'     }
#'     \item{\code{\link{sEddyProc_sTKFluxPartitionUStarScens}(..., uStarScenKeep)}}{
#'      \describe{
#'        \item{\code{\link{sEddyProc_sTKFluxPartition}(..., controlGLPart)}}{}
#'      }
#'     }
#'   }
#'
#'   Plotting
#'   \describe{
#'     \item{\code{\link{sEddyProc_sPlotDailySums}(Var.s, VarUnc.s, Format.s, Dir.s, unit.s, ...)}}{}
#'     \item{\code{\link{sEddyProc_sPlotDailySumsY}(Var.s, VarUnc.s, Year.i, timeFactor.n, massFactor.n, unit.s)}}{}
#'     \item{\code{\link{sEddyProc_sPlotHHFluxes}(Var.s, QFVar.s, QFValue.n, Format.s, Dir.s)}}{}
#'     \item{\code{\link{sEddyProc_sPlotHHFluxesY}(Var.s, QFVar.s, QFValue.n, Year.i)}}{}
#'     \item{\code{\link{sEddyProc_sPlotDiurnalCycle}(Var.s, QFVar.s, QFValue.n, Format.s, Dir.s)}}{}
#'     \item{\code{\link{sEddyProc_sPlotFingerprint}(Var.s, QFVar.s, QFValue.n, Format.s, Dir.s, ...)}}{}
#'     \item{\code{\link{sEddyProc_sPlotFingerprintY}(Var.s, QFVar.s, QFValue.n, Year.i, Legend.b, Col.V, valueLimits)}}{}
#'   }
#'
#' @note for examples see \href{../doc/useCase.html}{useCase vignette}
#' @seealso \code{\link{REddyProc-package}}
#' @author AMM, TW
#' @keywords classes
#' @name sEddyProc-class
#' @docType class
#' @import methods
#' @export sEddyProc
#' @exportClass sEddyProc
NULL

sEddyProc <- setRefClass('sEddyProc', fields = list(
  sID = 'character'
  , sDATA = 'data.frame'
  , sINFO = 'list'
  , sLOCATION = 'list'
  , sTEMP = 'data.frame'
  , sUSTAR_DETAILS = 'list'
  , sUSTAR = 'data.frame'
  , sUSTAR_SCEN = 'data.frame'
))

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' sEddyProc initialize
#'
#' Initializing sEddyProc class during \code{sEddyProc$new}.
#' @details The time stamp must be provided in POSIX format, see also
#' \code{\link{fConvertTimeToPosix}}.
#' For required properties of the time series, see \code{\link{fCheckHHTimeSeries}}.
#'
#' Internally the half-hour time stamp is shifted to the middle of the
#' measurement period (minus 15 minutes or 30 minutes).
#'
#' All other columns may only contain numeric data.
#' Please use NA as a gap flag for missing data or low quality data not to
#' be used in the processing.
#' The columns are also checked for plausibility with warnings if outside range.
#'
#' There are several fields initialized within the class.
#'
#' sID is a string for the site ID.
#'
#' sDATA is a data frame with site data.
#'
#' sTEMP is a temporal data frame with the processing results.
#'
#' sINFO is a list containing the time series information:\describe{
#' \item{DIMS}{Number of data rows}
#' \item{DTS}{Number of daily time steps (24 or 48)}
#' \item{Y.START}{Starting year}
#' \item{Y.END}{Ending year}
#' \item{Y.NUMS}{Number of years}
#' \item{Y.NAME}{Name for years}
#' }
#'
#' \code{sUSTAR_SCEN} a data.frame 	with first column the season, and other
#' columns different uStar threshold estimates, as returned by
#' \code{\link{usGetAnnualSeasonUStarMap}}
#'
#' sLOCATION is a list of information on site location and timezone
#' (see \code{\link{sEddyProc_sSetLocationInfo}}).
#'
#' sTEMP is a data frame used only temporally.
#' @param ID String with site ID
#' @param Data Data frame with at least three month
#' of (half-)hourly site-level eddy data
#' @param ColNames Vector with
#' selected column names, the fewer columns the faster the processing.
#' The default specifies column names assumed in further processing.
#' @param ColPOSIXTime Column name with POSIX time stamp
#' @param DTS Daily time steps
#' @param ColNamesNonNumeric Names of columns that should not
#' be checked for numeric type, e.g. season column
#' @param LatDeg Latitude
#' in (decimal) degrees (-90 to + 90)
#' @param LongDeg Longitude
#' in (decimal) degrees (-180 to + 180)
#' @param TimeZoneHour Time
#' zone: hours shift to UTC, e.g. 1 for Berlin
#' @param ID.s deprecated
#' @param Data.F deprecated
#' @param ColNames.V.s deprecated
#' @param ColPOSIXTime.s deprecated
#' @param DTS.n deprecated
#' @param ColNamesNonNumeric.V.s deprecated
#' @param Lat_deg.n deprecated
#' @param Long_deg.n deprecated
#' @param TimeZone_h.n deprecated
#' @param ... ('...' required for initialization of class fields)
#' @return Initialized fields of sEddyProc.
#' @seealso \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @author AMM
#' @export
sEddyProc_initialize <- function(
  ID = ID.s
  , Data = Data.F
  , ColNames = c('NEE','Rg','Tair','VPD', 'Ustar')
  , ColPOSIXTime = 'DateTime'
  , DTS = if (!missing(DTS.n)) DTS.n else 48
  , ColNamesNonNumeric = character(0)
  , LatDeg = NA_real_
  , LongDeg = if (!missing(Long_deg.n)) Long_deg.n else NA_real_
  , TimeZoneHour = if (!missing(TimeZone_h.n)) TimeZone_h.n else NA_integer_
  , ID.s
  , Data.F
  , ColNames.V.s
  , ColPOSIXTime.s
  , DTS.n
  , ColNamesNonNumeric.V.s
  , Lat_deg.n
  , Long_deg.n
  , TimeZone_h.n
  , ...
) {
  if (!missing(ColNames.V.s)) ColNames <- ColNames.V.s
  if (!missing(ColNamesNonNumeric.V.s)) ColNamesNonNumeric <- ColNamesNonNumeric.V.s
  if (!missing(ColPOSIXTime.s)) ColPOSIXTime <- ColPOSIXTime.s
  if (!missing(Lat_deg.n)) LatDet <- Lat_deg.n
  varNamesDepr <- c(
    "ID.s","Data.F","ColNames.V.s","ColPOSIXTime.s","DTS.n"
    ,"ColNamesNonNumeric.V.s","Lat_deg.n","Long_deg.n","TimeZone_h.n")
  varNamesNew <- c(
    "ID","Data","ColNames","ColPOSIXTime","DTS"
    ,"ColNamesNonNumeric","LatDeg","LongDeg","TimeZoneHour")
  iDepr = which(!c(
    missing(ID.s),missing(Data.F),missing(ColNames.V.s),missing(ColPOSIXTime.s)
    ,missing(DTS.n),missing(ColNamesNonNumeric.V.s),missing(Lat_deg.n)
    ,missing(Long_deg.n),missing(TimeZone_h.n)))
  if (length(iDepr)) warning(
    "Argument names ",varNamesDepr[iDepr]," have been deprecated."
    ," Please, use instead ", varNamesNew[iDepr])
  # Check entries
  if (!fCheckValString(ID) || is.na(ID) )
    stop('For ID, a character string must be provided!')
  fCheckColNames(Data, c(ColPOSIXTime, ColNames), 'fNewSData')

  fCheckHHTimeSeries(Data[[ColPOSIXTime]], DTS = DTS, 'sEddyProc.initialize')

  #half-period time offset in seconds
  Time.V.p <- Data[[ColPOSIXTime]] - (0.5 * 24 / DTS * 60 * 60)

  fCheckColNum(
    Data, setdiff(ColNames, union(ColPOSIXTime,ColNamesNonNumeric)), 'sEddyProc.initialize')
  fCheckColPlausibility(Data, ColNames, 'sEddyProc.initialize')

  sID <<- ID
  sDATA <<- cbind(sDateTime = Time.V.p, as.data.frame(Data[, ColNames, drop = FALSE]))
  sTEMP <<- data.frame(sDateTime = Time.V.p)
  # initialized column season in sTEMP, if it was specified with data
  if (!is.null(sDATA$season)) sTEMP$season <<- sDATA$season
  #Initialization of site data information from POSIX time stamp.
  YStart.n <- as.numeric(format(sDATA$sDateTime[1], '%Y'))
  YEnd.n <- as.numeric(format(sDATA$sDateTime[length(sDATA$sDateTime)], '%Y'))
  YNums.n <- (YEnd.n - YStart.n + 1)
  if (YNums.n > 1) {
    YName.s <- paste(substr(YStart.n, 3, 4), '-', substr(YEnd.n, 3, 4), sep = '')
  } else {
    YName.s <- as.character(YStart.n)
  }

  sINFO <<- list(
    DIMS = length(sDATA$sDateTime)
    , DTS = DTS
    , Y.START = YStart.n
    , Y.END = YEnd.n
    , Y.NUMS = YNums.n
    , Y.NAME = YName.s
  )

  sUSTAR_SCEN <<- data.frame()

  .self$sSetLocationInfo( LatDeg , LongDeg , TimeZoneHour)

  #Initialize class fields
  message('New sEddyProc class for site \'', ID, '\'')

  # Required for initialization of class fields as last call of function
  callSuper(...)
}
sEddyProc$methods( initialize = sEddyProc_initialize)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#+++ sEddyProc class: Data handling functions
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' sEddyProc sSetLocationInfo
#'
#' set Location and time Zone information to sLOCATION
#' @param LatDeg Latitude
#' in (decimal) degrees (-90 to + 90)
#' @param LongDeg Longitude
#' in (decimal) degrees (-180 to + 180)
#' @param TimeZoneHour Time
#' zone: hours shift to UTC, e.g. 1 for Berlin
#' @param Lat_deg.n deprecated
#' @param Long_deg.n deprecated
#' @param TimeZone_h.n deprecated
#' @seealso \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @author TW
#' @export
sEddyProc_sSetLocationInfo <- function(
  LatDeg = if (!missing(Lat_deg.n)) Lat_deg.n else NA_real_
  , LongDeg = if (!missing(Long_deg.n)) Long_deg.n else NA_real_
  , TimeZoneHour = if (!missing(TimeZone_h.n)) TimeZone_h.n else NA_integer_
  , Lat_deg.n
  , Long_deg.n
  , TimeZone_h.n
) {
  varNamesDepr <- c("Lat_deg.n","Long_deg.n","TimeZone_h.n")
  varNamesNew <- c("LatDeg","LongDeg","TimeZoneHour")
  iDepr = which(!c(missing(Lat_deg.n),missing(Long_deg.n),missing(TimeZone_h.n)))
  if (length(iDepr)) warning(
    "Argument names ",varNamesDepr[iDepr]," have been deprecated."
    ," Please, use instead ", paste(varNamesNew[iDepr], collapse = ","))
  # The information is used at several places (e.g. MRPartitioning, GLPartitioning)
  # and therefore should be stored with the class, instead of passed each time.
  if (!is.na(LatDeg) & (LatDeg < -90 | LatDeg > 90)) stop(
    "Latitude must be in interval -90 to + 90")
  if (!is.na(LongDeg) & (LongDeg < -180 | LongDeg > 180)) stop(
    "Longitude must be in interval -180 to + 180")
  if (!is.na(TimeZoneHour) &
      (TimeZoneHour < -12 | TimeZoneHour > +12 |
       TimeZoneHour != as.integer(TimeZoneHour))) stop(
         "Timezone must be an integer in interval -12 to 12")
  sLOCATION <<- list(
    LatDeg = LatDeg
    , LongDeg = LongDeg
    , TimeZoneHour = TimeZoneHour
  )
}
sEddyProc$methods(sSetLocationInfo = sEddyProc_sSetLocationInfo)

#' sEddyProc sSetUstarScenarios
#'
#' set uStar processing scenarios
#' @param uStarTh data.frame as returned by
#' \code{\link{usGetAnnualSeasonUStarMap}} or
#' \code{\link{usGetSeasonalSeasonUStarMap}}:
#' First column, season names, and remaining columns different estimates of
#' uStar Threshold.
#' If \code{uStarTh} has only one row, then each uStar threshold estimate is
#' applied to the entire dataset.
#' Entries in first column must match levels in argument \code{seasonFactor}
#' of \code{\link{sEddyProc_sEstUstarThresholdDistribution}}
#' @param uStarSuffixes the suffixes appended to result column names
#' by default the column names of uStarTh unless its first season column
#' @seealso \code{\link{sEddyProc_sGetUstarScenarios}}
#'
#' \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @export
sEddyProc_sSetUstarScenarios <- function(
  uStarTh
  , uStarSuffixes =
    colnames(uStarTh)[-1]
) {
  ## The eddy covariance method does not work with low turbulence conditions.
  ## Hence the periods with low turbulence
  ## indicated by a low friction velocity u* needs to be filtered out and
  ## gapfilled (see \code{\link{sEddyProc_sMDSGapFill}}).
  ## The threshold value of a sufficient u* causes one of the largest
  ## uncertainty components within the gap-filled data.
  ## Hence, it is good practice to compare derived quantities based on
  ## gap-filled data using different u* threshold values.
  ##
  ## For example a user could provide the the following columns in argument
  ## \code{uStarTh}
  ## \itemize{
  ## \item season: identifier for which season this row is used.
  ## \item Ustar: estimate on original series
  ## \item U05: 5% of bootstrap
  ## \item U50: median of bootstrap
  ## \item U95: 95% of bootstrap)
  ## }
  ## Usually, Scenarios are retrieved from resuls of estimating the
  ## distribution by \code{\link{sEddyProc_sEstUstarThresholdDistribution}}
  ## and then taking either
  ## \itemize{
  ## \item annually aggregated value for all seasons
  ##   (\code{\link{usGetAnnualSeasonUStarMap}}) or
  ## \item seasonal estimates (\code{\link{usGetSeasonalSeasonUStarMap}}).
  ## }
  ##
  ## The following functions apply a processing step to all of the
  ## scenarios.
  ## \itemize{
  ## \item \code{\link{sEddyProc_sMDSGapFillUStarScens}}: gap-filling
  ## \item \code{\link{sEddyProc_sMRFluxPartitionUStarScens}}: flux-partitioning
  ## }
  ## The generated output columns are distinguished by appending a suffix
  ## to the respective column name.
  ## Then the spread across those columns is an estimate of the uncertainty
  ## introduced by not knowing the exact value of the u* threshold.
  #
  if (!("season" %in% colnames(sTEMP)) ) stop(
    "Seasons not defined yet. Add column 'season' to dataset with entries"
    , " matching column season in UstarThres.df, e.g. by calling"
    , " yourEddyProcClass$sSetUStarSeasons(...)")
  if (!all(is.finite(as.matrix(uStarTh[, -1])))) warning(
    "Provided non-finite uStarThreshold for some periods."
    ," All values in corresponding period will be marked as gap.")
  if (nrow(uStarTh) == 1L) {
    uStarTh <- cbind(data.frame(
      season = levels(.self$sTEMP$season)), uStarTh[, -1], row.names = NULL)
  }
  iMissing <- which( !(levels(.self$sTEMP$season) %in% uStarTh[[1]]))
  if (length(iMissing)) stop(
    "Need to provide uStar threshold for all seasons, but was missing for seasons"
    , paste(levels(.self$sTEMP$season)[iMissing], collapse = ","))
  nEstimates <- ncol(uStarTh) - 1L
  uStarSuffixes <- unique(uStarSuffixes)
  if (length(uStarSuffixes) != nEstimates) stop(
    "umber of unique suffixes must correspond to number of uStar-thresholds"
    ,", i.e. number of columns in uStarTh - 1.")
  sUSTAR_SCEN <<- uStarTh
  colnames(sUSTAR_SCEN)[-1] <<- uStarSuffixes
}
sEddyProc$methods(sSetUstarScenarios = sEddyProc_sSetUstarScenarios)

#' sEddyProc useSeasonalUStarThresholds
#'
#' use seasonal estimates of uStar thresholds
#' @seealso \code{\link{sEddyProc_sSetUstarScenarios}},
#' \code{\link{sEddyProc_useAnnualUStarThresholds}}
#'
#' \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @export
sEddyProc_useSeasonalUStarThresholds <- function(
) {
  uStarThAgg <- .self$sGetEstimatedUstarThresholdDistribution()
  uStarMap <- usGetSeasonalSeasonUStarMap(uStarThAgg)
  .self$sSetUstarScenarios(uStarMap)
}
sEddyProc$methods(useSeasonalUStarThresholds = sEddyProc_useSeasonalUStarThresholds)
# backward compatibiity to former typo
sEddyProc$methods(useSeaonsalUStarThresholds = sEddyProc_useSeasonalUStarThresholds)

#' sEddyProc useAnnualUStarThresholds
#'
#' use seasonal estimates of uStar thresholds
#' @seealso \code{\link{sEddyProc_sSetUstarScenarios}},
#' \code{\link{sEddyProc_useSeasonalUStarThresholds}}
#'
#' \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @export
sEddyProc_useAnnualUStarThresholds <- function(
) {
  uStarThAgg <- .self$sGetEstimatedUstarThresholdDistribution()
  uStarMap <- usGetAnnualSeasonUStarMap(uStarThAgg)
  .self$sSetUstarScenarios(uStarMap)
}
sEddyProc$methods(useAnnualUStarThresholds = sEddyProc_useAnnualUStarThresholds)

#' sEddyProc sGetUstarScenarios
#'
#' get the current uStar processing scenarios
#' @details the associated suffixes can be retrieved by
#' \code{colnames(myClass$sGetUstarScenarios())[-1]}
#' @return a data.frame with first column listing each season and
#' other column a scenario of uStar thresholds.
#' @seealso \code{\link{sEddyProc_sSetUstarScenarios}}
#'
#' \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @export
sEddyProc_sGetUstarScenarios <- function(
) {
  if (!nrow(.self$sUSTAR_SCEN)) {
    warning("uStar scenarios not set yet. Setting to annual mapping.")
    .self$useAnnualUStarThresholds()
  }
  .self$sUSTAR_SCEN
}
sEddyProc$methods(sGetUstarScenarios = sEddyProc_sGetUstarScenarios)

#' sEddyProc sGetUstarSuffixes
#'
#' get the current uStar suffixes
#' @return a character vector of suffixes.
#' If no uStar thresholds have been estimated, returns character(0)
#' @seealso \code{\link{sEddyProc_sGetUstarScenarios}}
#'
#' \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @export
sEddyProc_sGetUstarSuffixes <- function(
){
  if (nrow(.self$sUSTAR_SCEN) == 0) return(character(0))
  names(.self$sGetUstarScenarios())[-1L]
}
sEddyProc$methods(sGetUstarSuffixes = sEddyProc_sGetUstarSuffixes)

#' sEddyProc sGetData
#'
#' Get class internal sDATA data frame
#' @return Return data frame sDATA.
#' @seealso \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @author AMM
#' @export
sEddyProc_sGetData <- function(
) {
  'Get class internal sDATA data frame'
  sDATA
}
sEddyProc$methods( sGetData = sEddyProc_sGetData)

#' Add columns reporting the uStar threshold for each scenario to sDATA
#'
#' Add columns reporting the uStar threshold for each scenario to sDATA
#'
#' @return side effect in .self$sDATA new columns Ustar_Thresh_<ustarsuffix>
#' @seealso \code{\link{sEddyProc_sGetUstarScenarios}}
#'
#' \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @export
sEddyProc_update_ustarthreshold_columns <- function(){
  uStarScen <- .self$sGetUstarScenarios()
  prefix <- "Ustar_Thresh_"
  names(uStarScen)[-1] <- paste0(prefix, names(uStarScen)[-1])
  .self$sTEMP <- .self$sTEMP %>% select(-grep(paste0("^",prefix), names(.self$sTEMP)))
  .self$sTEMP <- left_join(.self$sTEMP, uStarScen, by = "season")
  invisible(.self)
}
sEddyProc$methods(update_ustarthreshold_columns =
                    sEddyProc_update_ustarthreshold_columns)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' sEddyProc sExportData
#'
#' Export class internal sDATA data frame
#' @return Return data frame sDATA with time stamp shifted back to original.
#' @seealso \code{\link{help_export}}
#'
#' \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @author AMM, TW
#' @export
sEddyProc_sExportData <- function()
{
  lDATA <- sDATA
  lDATA$sDateTime <- lDATA$sDateTime + (15L * 60L)
  colnames(lDATA) <- c('DateTime', colnames(lDATA)[-1])
  lDATA
}
sEddyProc$methods( sExportData = sEddyProc_sExportData)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#' sEddyProc sExportResults
#'
#' Export class internal sTEMP data frame with result columns
#' @param isListColumnsExported if TRUE export list columns in addition
#' to numeric columns,
#' such as the covariance matrices of the the day-time-partitioning LRC fits
#' @return Return data frame sTEMP with results.
#' @seealso \code{\link{help_export}}
#'
#' \code{\link{sEddyProc-class}}, \code{\link{REddyProc-package}}
#' @author AMM
#' @export
sEddyProc_sExportResults <- function(
  isListColumnsExported = FALSE
) {
  'Export class internal sTEMP data frame with result columns'
  iListColumns <- which(sapply(sTEMP, is.list) )
  iOmit <- if (isListColumnsExported) c(1L) else c(1L, iListColumns)
  sTEMP[, -iOmit]
}
sEddyProc$methods(sExportResults = sEddyProc_sExportResults)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

#' sEddyProc$sPrintFrames - Print internal sDATA and sTEMP data frame
#'
#' Print class internal sDATA and sTEMP data frame
#' @param nRows Number of rows to print
#' @param NumRows.i deprecated
#' @return Print the first rows of class internal sDATA and sTEMP data frame.
#' @author AMM
#' @seealso \code{\link{sEddyProc-class}}
#' @noRd
sEddyProc_sPrintFrames <- function(
  nRows = if (!missing(NumRows.i)) NumRows.i else 100
  , NumRows.i = 100
)
{
  'Print class internal sDATA data frame'
  nRows <- min(nrow(sDATA), nrow(sTEMP), nRows)

  print(cbind(sDATA, sTEMP[, -1])[1:nRows, ])
}
sEddyProc$methods(sPrintFrames = sEddyProc_sPrintFrames)

#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
sEddyProc_sUpdateMethod <- function(x){
  # https://stackoverflow.com/a/22845207/17096551
  # EProc$sUpdateMethod('sExportData')
  selfEnv <- as.environment(.self)
  .class <- as.character(class(.self))
  for (e in x){
    v <- get(e,eval(parse(text=sprintf("%s@generator$def@refMethods",.class))))
    assign(e,v,envir=selfEnv)
  }
}
sEddyProc$methods(sUpdateMethod = sEddyProc_sUpdateMethod)

# removed 2401 because of check note of unsave code unlockBinding in newMethod
# see test_gapfilling.R
# sEddyProc$methods(newMethod = function(...) {
#   # https://stackoverflow.com/a/26130789/17096551
#   env <- asNamespace("REddyProc")
#   on.exit({
#     lockBinding(classMetaName("sEddyProc"), env)
#     lockBinding(".__global__", env)
#     rlang::env_lock(env)
#   })
#   unlockBinding(classMetaName("sEddyProc"), env)
#   unlockBinding(".__global__", env)
#   rlang::env_unlock(env)
#   #
#   .call <- match.call()
#   .call[[1]] <- quote(sEddyProc$methods)
#   eval(.call, envir = parent.frame(2)) # function defined outside this function
#   DTS = 24/(diff(as.numeric(head(.self$sDATA$sDateTime,2)))/3600)
#   data = .self$sExportData()
#   sEddyProc$new(
#     .self$sID, data, colnames(data),
#     LatDeg=.self$sLOCATION$LatDeg, LongDeg=.self$sLOCATION$LongDeg,
#     TimeZoneHour=.self$sLOCATION$TimeZoneHour)
# })

