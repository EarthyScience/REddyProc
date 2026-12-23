# sEddyProc.example moved to different vignettes
# see vignettes/*.Rmd

##+++++++++++++++++  Downloading and caching example files ++++++++++++++++++
#' getExamplePath
#'
#' checks if example filename is existing and if not tries to download it.
#' @details Example input text data files are not distributed with the package, because
#' it exceeds allowed package size.
#' Rather, the example files will be downloaded when required from github
#' by this function.
#'
#' The remoteDir (github) must be reachable, and the writing directory
#' must be writeable.
#' @param filename the name of the example file
#' @param isTryDownload scalar logical whether to try
#' downloading the file to package or tmp directory.
#' Because of CRAN checks, need to explicitly set to TRUE
#' @param exampleDir directory where examples are
#' looked up and downloaded to
#' @param remoteDir the URL do download from
#' @return the full path name to the example data or if not available
#' an zero-length character.
#' Allows to check for \code{if (length(getExamplePath()) ) ... }
#' @seealso \code{\link{REddyProc-package}}
#' @export
getExamplePath <- function(
    filename = "Example_DETha98.txt"
    , isTryDownload = FALSE
    , exampleDir = getREddyProcExampleDir()
    , remoteDir = ""
) {
  # set default remoteDir inside function instead of argument default,
  # because it screws function signature
  if (!nzchar(remoteDir) ) remoteDir <-
      "https://raw.githubusercontent.com/EarthyScience/REddyProc/master/examples"
  fullname <- file.path(exampleDir, filename)
  if (file.exists(fullname) ) return(fullname)
  if (isTRUE(isTryDownload) ) {
    if (file.access(exampleDir, mode = 2) != 0) stop(
      "target example directory ", exampleDir, " is not writeable.")
    url <- file.path(remoteDir, filename)
    retCode <- suppressWarnings(try(
      download.file(url, fullname, quiet = TRUE)
      , silent = TRUE))
    # on Windows may fail because of root certificates, retry with curl
    if (inherits(retCode, "try-error"))
        retCode <- suppressWarnings(try(
          download.file(url, fullname, quiet = TRUE, method = "curl")
          , silent = TRUE))
    if (!inherits(retCode, "try-error") && retCode == 0) return(fullname)
  }
  return(character(0) )
}

#' getREddyProcExampleDir
#'
#' get the example directory inside temporary directory
#' @details If \code{isPreferParentDir = FALSE} (the default),
#' the examples will be downloaded again for
#' each new R-session in a session specific directory as given by
#' \code{\link{tempdir}}. This corresponds to CRAN policy.
#' IF TRUE, the parent of \code{\link{tempdir}} will be used, so that
#' downloads of examples are preserved across R-sessions.
#' This is the default if
#' environment variable "NOT_CRAN" is defined,
#' when running from testthat::\code{\link{check}}.
#' @param isPreferParentDir logical scalar, whether to prefer
#' temp parent directory instead of the R-session temp-Directory.
#' See details.
#' @param subDir the name of the subdirectory inside the
#' tmp directory, where examples are stored
#' @seealso \code{\link{getExamplePath}}
#'
#' \code{\link{REddyProc-package}}
#' @export
getREddyProcExampleDir <- function(
  isPreferParentDir =
      identical(Sys.getenv("NOT_CRAN"), "true")
  , subDir = 'REddyProcExamples'
) {
  tmpDir <- tempdir()
  if (!dir.exists(tmpDir) ) dir.create(tmpDir)
  # dirname on a directory returns the parent directory
  if (isPreferParentDir) tmpDir <- dirname(tmpDir)
  # If the directory inside packageDir is not yet existing, create it
  exampleDir <- file.path(tmpDir, subDir)
  if (!dir.exists(exampleDir) ) dir.create(exampleDir)
  exampleDir
}

.tmp.f <- function() {
  # do not put to example, because it creates dir in /tmp
  # R session specific
  getREddyProcExampleDir()
  # outside R-session specific
  getREddyProcExampleDir(TRUE)
}

#' getFilledExampleDETha98Data
#'
#' Get or create the gapfilled version of the Example_DETha98 example data
#' @param exampleDir the directory where the
#' cached filled example data is stored
#' @return example data.frame Example_DETha98 processed by gapfilling.
#' @seealso \code{\link{REddyProc-package}}
#' @export
getFilledExampleDETha98Data <- function(
  exampleDir = getREddyProcExampleDir()
) {
  exampleBaseName <- "Example_DETha98_Filled.RData"
  examplePath <- getExamplePath(exampleBaseName, exampleDir = exampleDir)
  if (!length(examplePath) ) {
    # Example_DETha98 is a lazyData object of REddyProc
    # nee to prefix package name here, to satisfy R CMD CHECK
    Example_DETha98_Date <- REddyProc::Example_DETha98 %>%
      filterLongRuns(c("NEE","H","LE")) %>%
      fConvertTimeToPosix('YDH', Year = 'Year', Day = 'DoY', Hour = 'Hour')
    Example_DETha98_sDate <- cbind(
      sDateTime = Example_DETha98_Date$DateTime - 15 * 60,  Example_DETha98_Date)
    EProc <- sEddyProc$new(
      'DE-Tha', Example_DETha98_sDate
      , c('NEE', 'Rg', 'Tair', 'VPD', 'Ustar'))
    EProc$sSetLocationInfo(LatDeg = 51.0, LongDeg = 13.6, TimeZoneHour = 1)
    EProc$sCalcPotRadiation()
    EProc$sMDSGapFill('NEE', FillAll = TRUE)
    EProc$sMDSGapFill('Rg', FillAll = FALSE)
    EProc$sMDSGapFill('Tair', FillAll = FALSE)
    EProc$sMDSGapFill('VPD', FillAll = FALSE)
    Example_DETha98_Filled <- cbind(Example_DETha98_sDate, EProc$sExportResults() )
    save(Example_DETha98_Filled, file = file.path(exampleDir, exampleBaseName))
    examplePath <- getExamplePath(exampleBaseName)
  }
  ans <- local({load(examplePath); get(ls()[1])})
}

