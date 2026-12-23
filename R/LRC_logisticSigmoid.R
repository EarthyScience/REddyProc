#' LogisticSigmoidLRCFitter
#'
#' Constructs an instance of class \code{\link{LogisticSigmoidLRCFitter-class}}
#' @param ... not used
#' @seealso \code{\link{REddyProc-package}}
#' @author (Department for Biogeochemical Integration at MPI-BGC, Jena, Germany)
#' @name LogisticSigmoidLRCFitter
#' @usage LogisticSigmoidLRCFitter(...)
NULL

#' Class \code{"LogisticSigmoidLRCFitter"}
#'
#' Logistic sigmoid light-response curve fitting.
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
#' @author TW
#' @keywords classes
#' @name LogisticSigmoidLRCFitter-class
#' @docType class
#' @import methods
#' @export LogisticSigmoidLRCFitter
#' @exportClass LogisticSigmoidLRCFitter
NULL

LogisticSigmoidLRCFitter <- setRefClass('LogisticSigmoidLRCFitter'
                                        , contains = 'LightResponseCurveFitter'
)

#' LogisticSigmoidLRCFitter predictGPP
#'
#' Logistic Sigmoid Light Response function for GPP
#' @details \code{GPP <- Amax * tanh(alpha * Rg / Amax)}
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
LogisticSigmoidLRCFitter_predictGPP  <- function(
  Rg
  , Amax
  , alpha
) {
	GPP <- Amax * tanh(alpha * Rg / Amax)
}
LogisticSigmoidLRCFitter$methods(predictGPP =
                                   LogisticSigmoidLRCFitter_predictGPP)

#' LogisticSigmoidLRCFitter_computeGPPGradient
#' Logistic Sigmoid Light Response function for GPP
#' @param Rg ppfd [numeric] -> photosynthetic flux density
#' [mumol / m2 / s] or Global Radiation
#' @param Amax vector of length(Rg): saturation (beta parameter) adjusted
#' for effect of VPD for each line of Rg
#' @param alpha numeric scalar or vector of length(Rg): alpha parameter:
#' slope at Rg = 0
#' @return numeric matrix (length(Rg), 2) of gradients of predicted
#' GPP to Amax and alpha
#' @noRd
LogisticSigmoidLRCFitter_computeGPPGradient  <- function(
  Rg
  , Amax
  , alpha
) {
	#ex <- expression(  Amax * tanh(alpha * Rg / Amax) ); deriv(ex, c("Amax", "alpha"))
	.expr1 <- alpha * Rg
	.expr2 <- .expr1 / Amax
	.expr3 <- tanh(.expr2)
	.expr8 <- cosh(.expr2)^2
	.value <- Amax * .expr3
	.grad <- array(0, c(length(.value), 2L), list(NULL, c("Amax", "alpha")))
	.grad[, 1L] <- .expr3 - Amax * (.expr1 / Amax^2 / .expr8)
	.grad[, 2L] <- Amax * (Rg / Amax / .expr8)
	.grad
}
LogisticSigmoidLRCFitter$methods(computeGPPGradient =
                                   LogisticSigmoidLRCFitter_computeGPPGradient)
