#' RectangularLRCFitter
#'
#' Constructs an instance of class \code{\link{RectangularLRCFitter-class}}
#' @param ... not used.
#' @seealso \code{\link{REddyProc-package}}
#' @author (Department for Biogeochemical Integration at MPI-BGC, Jena, Germany)
#' @name RectangularLRCFitter
#' @usage RectangularLRCFitter(...)
NULL

#' Class \code{"RectangularLRCFitter"}
#'
#' Common rectangular hyperbolic light-response curve fitting.
#' @section Extends:
#' Class \code{"\linkS4class{LightResponseCurveFitter}"}, directly.
#'
#' All reference classes extend and inherit methods from \code{"\linkS4class{envRefClass}"}.
#' @section Methods:
#' \describe{
#'     \item{\code{computeGPPGradient(Rg, Amax, alpha)}:}{ ~~ }
#'     \item{\code{predictGPP(Rg, Amax, alpha)}:}{ ~~ }
#'   }
#'
#' The following methods are inherited (from the corresponding class):
#' predictGPP ("LightResponseCurveFitter"), getParameterNames ("LightResponseCurveFitter"), fitLRC ("LightResponseCurveFitter"), getPriorLocation ("LightResponseCurveFitter"), getPriorScale ("LightResponseCurveFitter"), getParameterInitials ("LightResponseCurveFitter"), optimLRCBounds ("LightResponseCurveFitter"), getOptimizedParameterPositions ("LightResponseCurveFitter"), optimLRCOnAdjustedPrior ("LightResponseCurveFitter"), isParameterInBounds ("LightResponseCurveFitter"), optimLRC ("LightResponseCurveFitter"), computeCost ("LightResponseCurveFitter"), predictLRC ("LightResponseCurveFitter"), computeLRCGradient ("LightResponseCurveFitter")
#' @seealso \code{\link{REddyProc-package}}
#' @author TW, MM
#' @keywords classes
#' @name RectangularLRCFitter-class
#' @docType class
#' @import methods
#' @export RectangularLRCFitter
#' @exportClass RectangularLRCFitter
NULL

RectangularLRCFitter <- setRefClass('RectangularLRCFitter'
                                    , contains = 'LightResponseCurveFitter'
)

#' RectangularLRCFitter predictGPP
#'
#' Rectangular hyperbolic Light Response function for GPP
#' @param Rg ppfd [numeric] -> photosynthetic flux density
#' [mumol / m2 / s] or Global Radiation
#' @param Amax vector of length(Rg): saturation (beta parameter) adjusted
#' for effect of VPD for each line of Rg
#' @param alpha numeric scalar or vector of length(Rg): alpha parameter:
#' slope at Rg = 0
#' @return numeric vector of length(Rg) of GPP
#' @seealso \code{\link{LightResponseCurveFitter_predictGPP}}
#'
#' \code{\link{REddyProc-package}}
#' @export
RectangularLRCFitter_predictGPP  <- function(
		Rg
		, Amax
		, alpha
) {
	#details<< \code{GPP <- (Amax * alpha * Rg) / (alpha * Rg + Amax)}
	GPP <- (Amax * alpha * Rg) / (alpha * Rg + Amax)
}
RectangularLRCFitter$methods(predictGPP = RectangularLRCFitter_predictGPP)

#' RectangularLRCFitter_computeGPPGradient
#' Logistic Sigmoid Light Response function for GPP
#' @param Rg ppfd [numeric] -> photosynthetic flux density
#' [mumol / m2 / s] or Global Radiation
#' @param Amax vector of length(Rg): saturation (beta parameter) adjusted
#' for effect of VPD for each line of Rg
#' @param alpha numeric scalar or vector of length(Rg): alpha parameter:
#' slope at Rg = 0
#' @return numeric matrix (length(Rg), 2) of gradients of predicted GPP
#' to Amax and alpha
#' @noRd
RectangularLRCFitter_computeGPPGradient  <- function(
  Rg
  , Amax
  , alpha
) {
	#ex <- expression( (Amax * alpha * Rg) / (alpha * Rg + Amax) );
	# deriv(ex, c("Amax", "alpha"))
	.expr2 <- Amax * alpha * Rg
	.expr3 <- alpha * Rg
	.expr4 <- .expr3 + Amax
	.expr7 <- .expr4^2
	.value <- .expr2 / .expr4
	.grad <- array(0, c(length(.value), 2L), list(NULL, c("Amax", "alpha")))
	.grad[, 1L] <- .expr3 / .expr4 - .expr2 / .expr7
	.grad[, 2L] <- Amax * Rg / .expr4 - .expr2 * Rg / .expr7
	.grad
}
RectangularLRCFitter$methods(computeGPPGradient =
                               RectangularLRCFitter_computeGPPGradient)

#-------------------- CVersion
#' RectangularLRCFitterCVersion
#'
#' Constructs an instance of class \code{\link{RectangularLRCFitterCVersion-class}}
#' @param ... not used.
#' @seealso \code{\link{REddyProc-package}}
#' @author (Department for Biogeochemical Integration at MPI-BGC, Jena, Germany)
#' @name RectangularLRCFitterCVersion
#' @usage RectangularLRCFitterCVersion(...)
NULL

#' Class \code{"RectangularLRCFitterCVersion"}
#'
#' Common rectangular hyperbolic light-response curve fitting, implemented with faster C-based cost function.
#'
#' It overrides method \code{computeCost} of \code{\link{RectangularLRCFitter-class}}
#' by a C-version (\code{\link{RHLightResponseCostC}}).
#' @section Extends:
#' Class \code{"\linkS4class{RectangularLRCFitter}"}, directly.
#' Class \code{"\linkS4class{LightResponseCurveFitter}"}, by class "RectangularLRCFitter", distance 2.
#'
#' All reference classes extend and inherit methods from \code{"\linkS4class{envRefClass}"}.
#' @section Methods:
#' \describe{
#'     \item{\code{computeCost(thetaOpt, theta, iOpt, flux, sdFlux, parameterPrior, sdParameterPrior, ..., VPD0, fixVPD)}:}{ ~~ }
#'   }
#'
#' The following methods are inherited (from the corresponding class):
#' computeCost ("LightResponseCurveFitter"), computeLRCGradient ("LightResponseCurveFitter"), predictGPP ("RectangularLRCFitter"), predictLRC ("LightResponseCurveFitter"), optimLRC ("LightResponseCurveFitter"), isParameterInBounds ("LightResponseCurveFitter"), optimLRCOnAdjustedPrior ("LightResponseCurveFitter"), getOptimizedParameterPositions ("LightResponseCurveFitter"), optimLRCBounds ("LightResponseCurveFitter"), getParameterInitials ("LightResponseCurveFitter"), getPriorScale ("LightResponseCurveFitter"), getPriorLocation ("LightResponseCurveFitter"), fitLRC ("LightResponseCurveFitter"), getParameterNames ("LightResponseCurveFitter"), predictGPP ("LightResponseCurveFitter"), computeGPPGradient ("RectangularLRCFitter")
#' @seealso \code{\link{REddyProc-package}}
#' @keywords classes
#' @name RectangularLRCFitterCVersion-class
#' @docType class
#' @import methods
#' @export RectangularLRCFitterCVersion
#' @exportClass RectangularLRCFitterCVersion
NULL

RectangularLRCFitterCVersion <- setRefClass('RectangularLRCFitterCVersion',
                                            contains = 'RectangularLRCFitter'
)

#' RectangularLRCFitterCVersion_computeCost
#' Computing residual sum of squares for predictions vs. data of NEE
#' @param thetaOpt parameter vector with components of theta0 that are optimized
#' @param theta parameter vector with positions as in argument of
#' \code{\link{LightResponseCurveFitter_getParameterNames}}
#' @param iOpt position in theta that are optimized
#' @param flux numeric: NEP (-NEE) or GPP time series [umolCO2 / m2 / s],
#' should not contain NA
#' @param sdFlux numeric: standard deviation of Flux [umolCO2 / m2 / s],
#' should not contain NA
#' @param parameterPrior numeric vector along theta: prior estimate of
#' parameter (range of values)
#' @param sdParameterPrior standard deviation of parameterPrior
#' @param ... other arguments to
#' \code{\link{LightResponseCurveFitter_predictLRC}}, such as VPD0, fixVPD
#' @param VPD0 VPD0 [hPa] -> Parameters VPD0 fixed to 10 hPa according
#' to Lasslop et al 2010
#' @param fixVPD boolean scalar or vector of nrow theta:fixVPD
#' if TRUE the VPD effect is not considered and VPD is not
#' part of the computation
#' @noRd
RectangularLRCFitterCVersion_computeCost <- function(
  thetaOpt
  , theta
  , iOpt
  , flux
  , sdFlux
  , parameterPrior
  , sdParameterPrior
    #, weightMisfitPar2000 = NA	##<< weight of misfit of difference between
    ## saturation and prediction at PAR = 2000
  , ...
	, VPD0 = 10
	, fixVPD = (k == 0)
) {
	theta[iOpt] <- thetaOpt
	k <- theta[1]	# here k and fixVPD is only a scalar
	RHLightResponseCostC(
	  theta, flux, sdFlux, parameterPrior, sdParameterPrior
	  , ..., VPD0 = VPD0, fixVPD = fixVPD)
}
RectangularLRCFitterCVersion$methods(computeCost =
                                       RectangularLRCFitterCVersion_computeCost)

