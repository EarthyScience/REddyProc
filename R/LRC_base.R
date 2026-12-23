#' LightResponseCurveFitter
#'
#' Constructs an instance of class \code{\link{LightResponseCurveFitter-class}}.
#' However, better construct specialized descendants.
#' @param ... not used
#' @seealso \code{\link{REddyProc-package}}
#' @author (Department for Biogeochemical Integration at MPI-BGC, Jena, Germany)
#' @name LightResponseCurveFitter
#' @usage LightResponseCurveFitter(...)
NULL

#' Class \code{"LightResponseCurveFitter"}
#'
#' @description
#' Base class for fitting parameters to light response curves (LRC)
#'
#' Concrete classes for the following LRC functions are available:
#' \itemize{
#' \item common rectangular hyperbolic light-response: \code{\link{RectangularLRCFitter-class}}
#' \item nonrectangular hyperbolic light-response: \code{\link{NonrectangularLRCFitter-class}}
#' \item logistic sigmoid light-response: \code{\link{LogisticSigmoidLRCFitter-class}}
#' }
#'
#' They mostly differ in their prediction of GPP by method \code{\link{LightResponseCurveFitter_predictGPP}}.
#' @section Extends:
#' All reference classes extend and inherit methods from \code{"\linkS4class{envRefClass}"}.
#' @section Methods:
#' \describe{
#'     \item{\code{\link{LightResponseCurveFitter_computeLRCGradient}(theta, Rg, VPD, Temp, VPD0, fixVPD, TRef)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_predictGPP}(Rg, ...)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_predictLRC}(theta, Rg, VPD, Temp, VPD0, fixVPD, TRef)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_computeCost}(thetaOpt, theta, iOpt, flux, sdFlux, parameterPrior, sdParameterPrior, ...)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_optimLRC}(theta, iOpt, sdParameterPrior, ..., ctrl, isUsingHessian)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_isParameterInBounds}(theta, sdTheta, RRefNight, ctrl)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_optimLRCOnAdjustedPrior}(theta, iOpt, dsDay, parameterPrior, ctrl, ...)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_getOptimizedParameterPositions}(isUsingFixedVPD, isUsingFixedAlpha)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_optimLRCBounds}(theta0, parameterPrior, ..., lastGoodParameters, ctrl)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_getParameterInitials}(thetaPrior)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_getPriorScale}(thetaPrior, medianRelFluxUncertainty, nRec, ctrl)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_getPriorLocation}(NEEDay, RRefNight, E0)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_fitLRC}(dsDay, E0, sdE0, RRefNight, controlGLPart, lastGoodParameters)}:}{  }
#'     \item{\code{\link{LightResponseCurveFitter_getParameterNames}()}:}{  }
#'   }
#' @seealso \code{\link{REddyProc-package}}
#' @author TW
#' @keywords classes
#' @name LightResponseCurveFitter-class
#' @docType class
#' @import methods
#' @export LightResponseCurveFitter
#' @exportClass LightResponseCurveFitter
NULL

LightResponseCurveFitter <- setRefClass('LightResponseCurveFitter')

#' LightResponseCurveFitter getParameterNames
#'
#' return the parameter names used by this Light Response Curve Function
#' @return string vector of parameter names. Positions are important.
#' \item{k}{VPD effect}
#' \item{beta}{saturation of GPP at high radiation}
#' \item{alpha}{initial slope}
#' \item{RRef}{basal respiration (units of provided NEE,
#' usually mumol CO2 m-^-2 s^-2)}
#' \item{E0}{temperature sensitivity estimated
#' from night-time data (K)
#' }
#' @seealso \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_getParameterNames <- function(
) {
	# if this method is adjusted in subclass
	# , then also adjust getPriorLocation, getPriorScale
	c(k = "k"
	, beta = "beta"
	, alpha = "alpha"
	, RRef = "RRef"
	, E0 = "E0")
}
LightResponseCurveFitter$methods(getParameterNames =
                                   LightResponseCurveFitter_getParameterNames)

#' LightResponseCurveFitter fitLRC
#'
#' Optimize rectangular hyperbolic light response curve in one window
#' @details Optimization is performed for three initial parameter sets that differ
#' by \code{beta0 (* 1.3, * 0.8)}.
#' From those three, the optimization result is selected that yielded
#' the lowest misfit.
#' Starting values are: \code{k = 0},
#' \code{beta = interpercentileRange(0.03, 0.97)} of
#' respiration, \code{alpha = 0.1}, \code{R_ref}
#' from nightTime estimate.
#' \code{E0} is fixed to the night-time estimate, but varies for estimating
#' parameter uncertainty.
#'
#' If \code{controlGLPart$nBootUncertainty == 0L} then the
#' covariance matrix of the
#' parameters is estimated by the Hessian of the LRC curve at optimum.
#' Then, the additional uncertainty and covariance with uncertainty E0
#' is neglected.
#'
#' If \code{controlGLPart.l$nBootUncertainty > 0L} then the
#' covariance matrix of the
#' parameters is estimated by a bootstrap of the data.
#' In each draw, E0 is drawn from N ~ (E_0, sdE_0).
#'
#' If there are no estimates for more than 20\% of the
#' bootstrapped samples
#' The an NA-result with convergence code 1001L is returned.
#' @param dsDay data.frame with columns NEE, Rg, Temp_C, VPD, and no NAs in NEE
#' @param E0 temperature sensitivity of respiration
#' @param sdE0 standard deviation of E_0.n
#' @param RRefNight basal respiration estimated from night time data
#' @param controlGLPart further default parameters
#' (see \code{\link{partGLControl}})
#' @param lastGoodParameters numeric vector returned
#' by last reasonable fit
#' @return a list, If none of the optimizations from different starting
#' conditions converged, the parameters are NA.
#' \item{thetaOpt}{numeric vector of optimized parameters
#' including the fixed ones and E0}
#' \item{iOpt}{index of parameters that have been
#' optimized, here including E0, which has been optimized prior to
#' this function.}
#' \item{thetaInitialGuess}{the initial guess from data}
#' \item{covParms}{numeric matrix of the covariance matrix
#' of parameters, including E0}
#' \item{convergence}{integer code specifying
#' convergence problems: \\
#' 0: good convergence \\
#' , 1-1000: see \code{\link{optim}} \\
#' , 1001: too few bootstraps converged \\
#' , 1002: fitted parameters were outside reasonable bounds \\
#' , 1003: too few valid records in window \\
#' , 1004: near zero covariance in bootstrap indicating bad fit \\
#' , 1005: covariance from curvature of fit yielded negative variances
#' indicating bad fit \\
#' , 1006: prediction of highest PAR in window was far from saturation
#' indicating insufficient data to constrain LRC \\
#' , 1010: no temperature-respiration relationship found \\
#' , 1011: too few valid records in window
#' (from different location: partGLFitLRCOneWindow) \\
#' }
#' @seealso \code{partGLFitLRCWindows}
#'
#' \code{\link{LightResponseCurveFitter_optimLRCBounds}}
#'
#' \code{\link{REddyProc-package}}
#' @author TW, MM
#' @export
LightResponseCurveFitter_fitLRC <- function(
		dsDay
		, E0
		, sdE0
		, RRefNight
		, controlGLPart = partGLControl()
		, lastGoodParameters = rep(NA_real_, 7L)
) {
	#
	# Definition of initial guess theta, theta2 and theta3.
	#Three initial guess vectors are defined according to Lasslop et al., 2010
	parNames <- .self$getParameterNames()  	# hook method from derived classes
	nPar <- length(parNames)
	parameterPrior <-  .self$getPriorLocation(dsDay$NEE, RRefNight = RRefNight
	                                                                  , E0 = E0)
	thetaInitials <- .self$getParameterInitials(parameterPrior)
	#
	resOpt3 <- apply(thetaInitials, 1, function(theta0) {
				resOpt <- .self$optimLRCBounds(theta0, parameterPrior, dsDay = dsDay
				  , ctrl = controlGLPart
					, lastGoodParameters = lastGoodParameters)
			})
	iValid <- which(sapply(resOpt3, function(resOpt) { is.finite(resOpt$theta[1]) }))
	resOpt3Valid <- resOpt3[iValid]
	optSSE <- sapply(resOpt3Valid, "[[", "value")
	getNAResult <- function(convergenceCode) {
		list(
				thetaOpt = structure(rep(NA_real_, nPar), names = colnames(thetaInitials) )
				, iOpt = integer(0)
				, thetaInitialGuess =
						thetaInitials[1, ]
				, covParms = matrix(NA_real_, nPar, nPar, dimnames = list(
				    colnames(thetaInitials), colnames(thetaInitials)))
				, convergence = convergenceCode
		)}
	if (sum(!is.na(optSSE)) == 0L) {
		return(getNAResult(resOpt3[[1]]$convergence) )
	} else {
		resOpt <- resOpt3Valid[[iBest <- which.min(optSSE)]] # select lowest cost
		thetaOpt<- resOpt$theta
		if (controlGLPart$nBootUncertainty == 0L) {
			#seParmsHess <- seParmsHess0 <- sqrt(abs(diag(solve(resOpt$hessian))))
		  covParmsLRC <- try(if ( (resOpt$hessian[1L, 1L] < 1e-8) ) {
		    # case where k = 0 and not varying: cov(k, :) = cov(:, ) = 0
		    covParmsLRC <- structure(diag(0, nrow = nrow(resOpt$hessian))
		                             , dimnames = dimnames(resOpt$hessian))
		    covParmsLRC[-1L, -1L] <- solve(resOpt$hessian[-1L, -1L])
		    covParmsLRC
		  } else {
		    solve(resOpt$hessian)
		  }, silent = TRUE)
		  if (inherits(covParmsLRC, "try-error")) {
		    return(getNAResult(1006L)) # count not invert the Hessian
		  }
		  covParms <- structure(diag(0, nrow = length(resOpt$theta))
			                      , dimnames = list(parNames, parNames))
			covParms[5L, 5L] <- sdE0^2
			covParms[resOpt$iOpt, resOpt$iOpt] <- covParmsLRC
			if (any(diag(covParms) < 0)) {
				#ggplot(dsDay, aes(Rg, -NEE, color = Temp)) + geom_point()
				return(getNAResult(1005L) )
			}
		} else {
			# #seealso<< \code{\link{.bootStrapLRCFit}}
			resBoot  <- .bootStrapLRCFit(resOpt$theta, resOpt$iOpt, dsDay, sdE0
			                     , parameterPrior, controlGLPart, lrcFitter = .self)
			iFiniteRows <- which(is.finite(resBoot[, 1L]))
			if (length(iFiniteRows)  < 0.8 * nrow(resBoot))
				return(getNAResult(1001L) )
			covParms <- cov(resBoot[iFiniteRows, ])
			if (covParms[2, 2] < 1e-8) getNAResult(1004L)
		}
	}
	# further parameter checking after parameter uncertainty has been computed
	# (before here, other parameter checking is done in optimLRCBounds)
	sdTheta <- thetaOpt; sdTheta[] <- NA
	sdTheta[resOpt$iOpt] <- sqrt(diag(covParms)[resOpt$iOpt])
	if (!.self$isParameterInBounds(thetaOpt, sdTheta, RRefNight = RRefNight
	                                  , ctrl = controlGLPart) )
		return(getNAResult(1002L))
	# debugging: tracing specific LRC fits:
	ans <- list(
			thetaOpt = thetaOpt
			, iOpt = c(resOpt$iOpt, 5L)
			, thetaInitialGuess =
					thetaInitials[1, ]
			, covParms = covParms
			, convergence = resOpt$convergence
				)
}
LightResponseCurveFitter$methods(fitLRC = LightResponseCurveFitter_fitLRC)

#' LightResponseCurveFitter getPriorLocation
#'
#' return the prior distribution of parameters
#' @param NEEDay numeric vector of daytime NEE
#' @param RRefNight numeric scalar of basal respiration estimated
#' from night-time data
#' @param E0 numeric scalar of night-time estimate of temperature sensitivity
#' @return a numeric vector with prior estimates of the parameters
#' @seealso \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_getPriorLocation <- function(
		NEEDay
		, RRefNight
		, E0
) {
	parameterPrior <- c(
			k = 0.05
			#, beta = as.vector(abs(quantile(NEEDay, 0.03)-quantile(NEEDay, 0.97)))
			, beta = as.vector(abs(quantile(NEEDay, 0.03, na.rm = TRUE) -
			                         quantile(NEEDay, 0.97, na.rm = TRUE)))
			, alpha = 0.1
			#, RRef = mean(NEENight.V.n, na.rm = T)
			, RRef = if (is.finite(RRefNight) ) as.vector(RRefNight) else stop(
			  "must provide finite RRefNight") #mean(NEENight.V.n, na.rm = T)
			, E0 = as.vector(E0)
	)
}
LightResponseCurveFitter$methods(getPriorLocation =
                                   LightResponseCurveFitter_getPriorLocation)

#' LightResponseCurveFitter getPriorScale
#'
#' return the prior distribution of parameters
#' @details The beta parameter is quite well defined. Hence use a prior with
#' a standard deviation. The specific results are sometimes a bit sensitive
#' to the uncertainty of the beta prior. This uncertainty is set
#' corresponding to 20 times the median relative flux uncertainty. The prior
#' is weighted n times the observations in the cost. Hence, overall it is
#' using a weight of 1 / 20 of the weight of all observations.
#'
#' However, its not well defined if PAR does not reach saturation. Need to
#' check before applying this prior
#' @param thetaPrior numeric vector of location of priors
#' @param medianRelFluxUncertainty numeric scalar: median across the
#' relative uncertainty of the flux values, i.e. sdNEE / NEE
#' @param nRec integer scalar: number of finite observations
#' @param ctrl list of further controls, with entry
#' \code{isLasslopPriorsApplied}
#' @return a numeric vector with prior estimates of the parameters
#' @seealso \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_getPriorScale <- function(
		thetaPrior
		, medianRelFluxUncertainty
		, nRec
		, ctrl
) {
	sdParameterPrior <- if (ctrl$isLasslopPriorsApplied) {
	      #twutz: changed to no prior for logitconv
				c(k = 50, beta = 600, alpha = 10, RRef = 80, E0 = NA)
			} else {
				sdBetaPrior <- 20 * medianRelFluxUncertainty * thetaPrior[2] / sqrt(nRec)
				c(k = NA, beta = as.vector(sdBetaPrior), alpha = NA, RRef = NA, E0 = NA)
			}
}
LightResponseCurveFitter$methods(getPriorScale = LightResponseCurveFitter_getPriorScale)

#' LightResponseCurveFitter getParameterInitials
#'
#' return the prior distribution of parameters
#' @param thetaPrior numeric vector prior estimate of parameters
#' @return a numeric matrix (3, nPar) of initial values for fitting parameters
#' @seealso \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_getParameterInitials <- function(
		thetaPrior
) {
	# only beta (second parameter)  is varied between different initial guesses
	thetaInitials <- matrix(rep(thetaPrior, each = 3), 3, length(thetaPrior)
	                        , dimnames = list(NULL, names(thetaPrior)))
	thetaInitials [2, 2] <- thetaPrior[2] * 1.3
	thetaInitials [3, 2] <- thetaPrior[2] * 0.8
	thetaInitials
}
LightResponseCurveFitter$methods(getParameterInitials =
                            LightResponseCurveFitter_getParameterInitials)

#' LightResponseCurveFitter optimLRCBounds
#'
#' Optimize parameters with refitting with some fixed parameters if outside bounds
#' @details If parameters alpha or k are outside bounds (Table A1 in Lasslop 2010),
#' refit with some parameters fixed
#' to values from fit of previous window.
#'
#' No parameters are reported if alpha<0 or RRef < 0 or beta0 < 0
#' or beta0 > 250
#'
#' Not parameters are reported if the data did not contain records that
#' are near light saturation.
#' This is checked by comparing the prediction at highest PAR with the
#' beta parameter
#' @param theta0 initial parameter estimate
#' @param parameterPrior prior estimate of model parameters
#' @param ... further parameters to \code{.optimLRC},
#' @param dsDay argument to \code{.optimLRC}, here checked
#' for occurrence of high VPD
#' @param lastGoodParameters parameters vector of last successful fit
#' @param ctrl list of further controls, such as
#' \code{isNeglectVPDEffect = TRUE}
#' @return list result of optimization as of
#' \code{\link{LightResponseCurveFitter_optimLRCOnAdjustedPrior}} with entries
#' \item{theta}{ numeric parameter vector that includes the fixed components}
#' \item{iOpt}{ integer vector of indices of the vector that have been optimized}
#' \item{convergence}{ scalar integer indicating bad conditions on fitting
#' (see \code{\link{LightResponseCurveFitter_fitLRC}}) }
#' @seealso \code{\link{LightResponseCurveFitter_fitLRC}}
#'
#' \code{\link{REddyProc-package}}
#' @author TW, MM
#' @export
LightResponseCurveFitter_optimLRCBounds <- function(
		theta0
		, parameterPrior
		, ...
		, dsDay
		, lastGoodParameters
		, ctrl
) {
	# twutz 161014: default alpha
	if (!is.finite(lastGoodParameters[3L]) ) lastGoodParameters[3L] <- 0.22
	isNeglectVPDEffect <- isTRUE(ctrl$isNeglectVPDEffect)
	VPD0 = 10
	isUsingFixedVPD <- isNeglectVPDEffect ||
	  (sum(dsDay$VPD >= VPD0, na.rm = TRUE) == 0)
	isUsingFixedAlpha <- FALSE
	getIOpt <- .self$getOptimizedParameterPositions
	theta0Adj <- theta0	# initial estimate with some parameters adjusted to bounds
	if (isNeglectVPDEffect) theta0Adj[1] <- 0
	resOpt <- resOpt0 <- .self$optimLRCOnAdjustedPrior(theta0Adj, iOpt =
        getIOpt(isUsingFixedVPD, isUsingFixedAlpha)
        , parameterPrior = parameterPrior, ctrl, dsDay = dsDay, ...)
	#dsDay <- list(ctrl, ...)$dsDay
	if (is.na(resOpt$theta[1L]) || (resOpt$theta[1L] < 0) ) { #k
		isUsingFixedVPD <- TRUE
		theta0Adj[1L] <- 0
		resOpt <- .self$optimLRCOnAdjustedPrior(theta0Adj, iOpt = getIOpt(
		    isUsingFixedVPD, isUsingFixedAlpha)
		    , parameterPrior = parameterPrior, ctrl, dsDay = dsDay, ...)
		# check alpha, in case refit with fixed alpha of last window
		if ( (is.na(resOpt$theta[3L]) || (resOpt$theta[3L] > 0.22)) &&
		     is.finite(lastGoodParameters[3L]) ) {
			isUsingFixedAlpha <- TRUE
			theta0Adj[3L] <- lastGoodParameters[3L]
			resOpt <- .self$optimLRCOnAdjustedPrior(theta0Adj, iOpt = getIOpt(
			  isUsingFixedVPD, isUsingFixedAlpha)
			  , parameterPrior = parameterPrior, ctrl, dsDay = dsDay, ...)
		}
	} else {
		# check alpha, if gt 0.22 estimate parameters with fixed alpha of last window
		# if not last window exists, let alpha > 0.22
		if ( (is.na(resOpt$theta[3L]) || (resOpt$theta[3L] > 0.22))
		     && is.finite(lastGoodParameters[3L]) ) {
			isUsingFixedAlpha <- TRUE
			theta0Adj[3L] <- lastGoodParameters[3L]
			resOpt <- .self$optimLRCOnAdjustedPrior(theta0Adj, iOpt = getIOpt(
			    isUsingFixedVPD, isUsingFixedAlpha)
				, parameterPrior = parameterPrior, ctrl, dsDay = dsDay, ...)
			# check k, if less than zero estimate parameters without VPD effect
			# and with fixed alpha of last window
			if (is.na(resOpt$theta[1L]) || (resOpt$theta[1L] < 0)) {
				isUsingFixedVPD <- TRUE
				theta0Adj[1L] <- 0
				resOpt <- .self$optimLRCOnAdjustedPrior(theta0Adj, iOpt = getIOpt(
				  isUsingFixedVPD, isUsingFixedAlpha)
				  , parameterPrior = parameterPrior, ctrl, dsDay = dsDay, ...)
			}
		}
	}
	# positions in theta0: "k"     "beta0" "alpha"  "RRef"    "E0"
	if (resOpt$convergence != 0) {
		resOpt$theta <- NA
	}
	if (!is.na(resOpt$theta[1L]) && ((resOpt$theta[3L] < 0) ||
	    (resOpt$theta[4L] < 0) || (resOpt$theta[2L] < 0) ||
	    (resOpt$theta[2L] >= 250))
	) {
		# TODO estimate RRef from daytime data?
		#LloydT_E0fix
		#stop("case with alpha or beta < 0")
		resOpt$theta[] <- NA
		resOpt$convergence <- 1002
	}
	if (is.finite(resOpt$theta[1]) & !isTRUE(ctrl$isUsingLasslopQualityConstraints) &
	    is.finite(ctrl$minPropSaturation)
	) {
		dsDay <- list(...)$dsDay
		iMaxRg <- which.max(dsDay$Rg)
		dsDayMax <- dsDay[iMaxRg, ,drop = FALSE]
		# compute prediction at maximum observed PAR and and PAR = 2000 and
		# compare how close its to saturation
		predMaxGPP <- .self$predictLRC(theta = resOpt$theta,
				, Rg = c(dsDayMax$Rg, 2000)
				, VPD = 0 #dsDayMax$VPD
				, Temp = NA#dsDayMax$Temp
				#, VPD0 = 10 			# TODO: think of providing VPD0 and TRef to function
				#, TRef = 15
		)$GPP
		if (predMaxGPP[1] < ctrl$minPropSaturation * predMaxGPP[2]) {
			#plot(-NEE ~ Rg, dsDay)
			resOpt$theta[] <- NA
			resOpt$convergence <- 1006
		}
	}
	# Further checks are done, after parameter uncertainty has been determined,
	# by call from fitLRC to isParameterInBounds
	#
	resOpt
}
LightResponseCurveFitter$methods(optimLRCBounds =
                                   LightResponseCurveFitter_optimLRCBounds)

#' LightResponseCurveFitter getOptimizedParameterPositions
#'
#' get the positions of the parameters to optimize for given Fixed
#' @details If subclasses extend the parameter vector, they need
#' to override this method.
#' @param isUsingFixedVPD boolean scalar: if TRUE,
#' VPD effect set to zero and is not optimized
#' @param isUsingFixedAlpha boolean scalar: if TRUE,
#' initial slope is fixed and is not optimized
#' @return integer vector of positions in parameter vector
#' @seealso \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_getOptimizedParameterPositions <- function(
		isUsingFixedVPD
		, isUsingFixedAlpha
) {
	iOpt <-
			if (!isUsingFixedVPD & !isUsingFixedAlpha) c(1:4) else
			if ( isUsingFixedVPD & !isUsingFixedAlpha) 2:4 else
			if (!isUsingFixedVPD &  isUsingFixedAlpha) c(1L, 2L, 4L) else
			if ( isUsingFixedVPD &  isUsingFixedAlpha) c(2L, 4L)
	iOpt
}
LightResponseCurveFitter$methods(getOptimizedParameterPositions =
                  LightResponseCurveFitter_getOptimizedParameterPositions)

#' LightResponseCurveFitter optimLRCOnAdjustedPrior
#'
#' Lower bound flux uncertainty and adjust prior uncertainty before calling optimLRC
#' @details Only those records are used for optimization where both NEE
#' and sdNEE are finite.
#' In larger settings, already filtered at
#'
#' Optimization of LRC parameters takes into account the uncertainty
#' of the flux values. In order to avoid very strong leverage, values with a
#' very low uncertainty (< a lower quantile) are assigned the lower quantile is
#' assigned. This procedure downweighs records with a high uncertainty, but does
#' not apply a large leverage for records with a very low uncertainty. Avoid
#' this correction by setting \code{ctrl$isBoundLowerNEEUncertainty =
#' FALSE}
#'
#' The uncertainty of the prior, that maybe derived from fluxes)  is allowed to
#' adapt to the uncertainty of the fluxes.
#' This is done in \code{link{LightResponseCurveFitter_getPriorScale}}
#' @param theta numeric vector of starting values
#' @param iOpt integer vector: positions of subset of parameters
#' that are optimized
#' @param dsDay dataframe of NEE, sdNEE and predictors Rg, VPD and Temp
#' @param parameterPrior numeric vector of prior parameter estimates
#' (corresponding to theta) # TODO rename to thetaPrior
#' @param ctrl list of further controls
#' @param ... further arguments to
#' \code{\link{LightResponseCurveFitter_optimLRC}}
#' (passed to \code{\link{LightResponseCurveFitter_computeCost}})
#' @return result of \code{\link{LightResponseCurveFitter_optimLRC}} with
#' items theta, iOpt and convergence
#' @seealso \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_optimLRCOnAdjustedPrior = function(
		theta
		, iOpt
		, dsDay
		, parameterPrior
		, ctrl
		, ...
) {
  if (!all(is.finite(theta))) stop("need to provide finite starting values.")
  dsDayFinite <- dsDay[is.finite(dsDay$NEE) & is.finite(dsDay$sdNEE), ]
  if (nrow(dsDayFinite) < ctrl$minNRecInDayWindow) {
    stop("inspect too few records, should be already filtered "
         ,"in partGLFitLRCOneWindow")
    return(list(
      theta = {theta[] <- NA; theta}
      , iOpt = integer(0)
      , convergence = 1003L
    ))
  }
  minUnc <- quantile(dsDayFinite$sdNEE, 0.3)
  if (minUnc == 0) stop(
    "Too many zeros in uncertainty of NEE.",
    " This cannot be handled in daytime partitioning.")
  Fc_unc <- if (isTRUE(ctrl$isBoundLowerNEEUncertainty) ) {
    #twutz: avoid excessive weights by small uncertainties (of 1 / unc^2)
    pmax(dsDayFinite$sdNEE, minUnc )
  } else {
    dsDayFinite$sdNEE
  }
  #plot(Fc_unc ~ dsDayFinite$sdNEE)
  medianRelFluxUncertainty <- abs(median(Fc_unc / dsDayFinite$NEE))
  sdParameterPrior <- .self$getPriorScale(parameterPrior, medianRelFluxUncertainty
                                          , nrow(dsDayFinite), ctrl = ctrl)
  sdParameterPrior[-iOpt] <- NA
  isUsingHessian <- (ctrl$nBootUncertainty == 0L)
  .self$optimLRC(theta
                 , iOpt = iOpt
                 , flux = -dsDayFinite$NEE
                 , sdFlux = Fc_unc
                 , sdParameterPrior = sdParameterPrior
                 , parameterPrior = parameterPrior
                 , Rg = dsDayFinite$Rg
                 , VPD = dsDayFinite$VPD
                 , Temp = dsDayFinite$Temp
                 , isUsingHessian = isUsingHessian
                 , ctrl = ctrl
  )
}
LightResponseCurveFitter$methods(optimLRCOnAdjustedPrior =
                                   LightResponseCurveFitter_optimLRCOnAdjustedPrior)

#' LightResponseCurveFitter isParameterInBounds
#'
#' Check if estimated parameter vector is within reasonable bounds
#' @details check the Beta bounds that depend on uncertainty:
#' outside if (beta > 100 and sdBeta >= beta)
#' @param theta estimate of parameter
#' @param sdTheta estimate of uncertainty of the parameter
#' @param RRefNight numeric scalar: night-time based estimate of
#' basal respiration
#' @param ctrl list of further controls
#' @return FALSE if parameters are outside reasonable bounds, TRUE otherwise
#' @seealso \code{\link{REddyProc-package}}
#' @author TW, MM
#' @export
LightResponseCurveFitter_isParameterInBounds <- function(
  theta
		, sdTheta
		, RRefNight
		, ctrl
) {
	#
	if (!is.finite(theta[2]) ) return(FALSE)
	if (isTRUE(as.vector( (theta[2] > 100) && (sdTheta[2] >= theta[2]) )))
	  return(FALSE)
	return(TRUE)
}
LightResponseCurveFitter$methods(isParameterInBounds =
                              LightResponseCurveFitter_isParameterInBounds)

#' LightResponseCurveFitter optimLRC
#'
#' call the optimization function
#' @param theta numeric vector: starting parameters
#' @param iOpt integer vector: positions of parameters to optimize
#' @param sdParameterPrior numeric vector: prior uncertainty
#' @param ... further arguments to the cost function
#' @param ctrl list of further controls
#' @param isUsingHessian scalar boolean: set to TRUE to compute
#' Hessian at optimum
#' @return list of result of \code{\link{optim}} amended with list
#' \item{theta}{numeric vector: optimized parameter
#' vector including the fixed components}
#' \item{iOpt}{integer vector: position of
#' parameters that have been optimized
#' }
#' @seealso \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_optimLRC <- function(
		theta
		, iOpt
		, sdParameterPrior
		, ...
		, ctrl
		, isUsingHessian
) {
	thetaOrig <- theta
	resOptim <- optim(thetaOrig[iOpt], .self$computeCost
			#resOptim <- optim(theta, .partGLRHLightResponseCost
			#tmp <- .partGLRHLightResponseCost(theta[iOpt]
			, theta = thetaOrig
			, iOpt = iOpt
			, sdParameterPrior = sdParameterPrior
			, ...
			, control = list(reltol = ctrl$LRCFitConvergenceTolerance)
			, method = "BFGS", hessian = isUsingHessian)
	thetaOpt <- theta; thetaOpt[iOpt] <- resOptim$par
	ans <- list(
			theta = thetaOpt
			, iOpt = iOpt
	)
	c(resOptim, ans)
}
LightResponseCurveFitter$methods(optimLRC = LightResponseCurveFitter_optimLRC)

#' LightResponseCurveFitter computeCost
#'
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
#' @seealso \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_computeCost <- function(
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
) {
	theta[iOpt] <- thetaOpt
	#print(theta)
	resPred <- .self$predictLRC(theta, ...)
	NEP_mod <- resPred$NEP
	#if (is.na(mean(NEP_mod)) == TRUE) {
	#  recover()
	#}
	misFitPrior <- (((theta - parameterPrior)) / (sdParameterPrior))^2
	misFitObs <- sum(((NEP_mod-flux) / sdFlux)^2)
	RSS <- misFitObs + sum(misFitPrior, na.rm = TRUE)
	#if (!is.finite(RSS) ) recover()	# debugging the fit
	RSS
}
LightResponseCurveFitter$methods(computeCost =
                                   LightResponseCurveFitter_computeCost)

#' LightResponseCurveFitter predictLRC
#'
#' Light Response Function
#' @details Predict ecosystem fluxes (Reco, GPP, NEP = GPP-Reco) for given parameters
#' and environmental conditions.
#'
#' The VPD effect is included according to Lasslop et al., 2010.
#'
#' If theta is a matrix, a different row of parameters is used for different
#' entries of other inputs
#' @param theta numeric vector of parameters
#' @param Rg ppfd [numeric] -> photosynthetic flux density
#' [umol / m2 / s] or Global Radiation
#' @param VPD VPD [numeric] -> Vapor Pressure Deficit [hPa]
#' @param Temp Temp [degC] -> Temperature [degC]
#' @param VPD0 VPD0 [hPa] -> Parameters VPD0 fixed to 10 hPa
#' according to Lasslop et al 2010
#' @param fixVPD boolean scalar or vector of nrow theta:
#' fixVPD if TRUE the VPD effect is not considered and VPD is not part
#' of the computation
#' @param TRef numeric scalar of Temperature (degree Celsius) for
#' reference respiration RRef
#' @seealso \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_predictLRC <- function(
		theta
		, Rg
		, VPD
		, Temp
		, VPD0 = 10
		, fixVPD = (k == 0)
		, TRef = 15
) {
	if (is.matrix(theta) ) {
		k <- theta[, 1]
		beta <- theta[, 2]
		alpha <- theta[, 3]
		RRef <- theta[, 4]
		E0 <- theta[, 5]
	} else {
		k <- theta[1]
		beta <- theta[2]
		alpha <- theta[3]
		RRef <- theta[4]
		E0 <- theta[5]
	}
	if (length(fixVPD) != length(VPD) )
		if (length(fixVPD) == 1L) fixVPD <- rep(fixVPD, length(VPD) ) else
			stop("Length of vector argument fixVPD must correspond to rows in theta.")
	Amax <- ifelse(fixVPD, beta,
				#ifelse(is.finite(VPD) & (VPD > VPD0), beta * exp(-k * (VPD-VPD0)), beta)
				#deprecated: better filter for k: twutz: 170927: introduced pmin(1, ...)
				# after looking at pvWave code, can happen if k is negative
				ifelse((VPD > VPD0), beta * exp(-k * (VPD - VPD0)), beta)
			)
	Reco <- RRef * exp(E0 * (1 / ((273.15 + TRef) - 227.13) - 1 /
	                           (Temp + 273.15 - 227.13)))
	GPP <- .self$predictGPP(Rg, Amax = Amax, alpha = alpha)
	NEP <- GPP - Reco
	## a data.frame of length of Rg of computed
	ans <- list(
			NEP = NEP
			, Reco = Reco
			, GPP = GPP
	)
}
LightResponseCurveFitter$methods(	predictLRC = LightResponseCurveFitter_predictLRC)

#' LightResponseCurveFitter predictGPP
#'
#' Light Response function for GPP
#' @details This method must be be implemented by a specific subclass.
#' Currently there are several alternatives: \cr
#' \itemize{
#' \item Rectangular: \code{\link{RectangularLRCFitter_predictGPP}}
#' \item Nonrectangular: \code{\link{NonrectangularLRCFitter_predictGPP}}
#' \item Rectangular: \code{\link{LogisticSigmoidLRCFitter_predictGPP}}
#' }
#' @param Rg ppfd [numeric] -> photosynthetic flux density [mumol / m2 / s]
#' or Global Radiation
#' @param ... further parameters to the LRC
#' @return numeric vector of length(Rg) of GPP
#' @seealso \code{\link{partitionNEEGL}}
#'
#' \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_predictGPP  <- function(
		Rg
		, ...

) {
	#
	#
	stop("Abstract method. Need to define in derived LRC class.")
}
LightResponseCurveFitter$methods(predictGPP = LightResponseCurveFitter_predictGPP)

#' LightResponseCurveFitter computeLRCGradient
#'
#' Gradient of \code{\link{LightResponseCurveFitter_predictLRC}}
#' @param theta theta [numeric] -> parameter vector
#' (theta[1] = k (k), theta[2] = beta (beta), theta[3] = alpha,
#' theta[4] = RRef (rb), theta[4] = E0)
#' @param Rg ppfd [numeric] -> photosynthetic flux density
#' [umol / m2 / s] or Global Radiation
#' @param VPD VPD [numeric] -> Vapor Pressure Deficit [hPa]
#' @param Temp Temp [degC] -> Temperature [degC]
#' @param VPD0 VPD0 [hPa] -> Parameters VPD0 fixed to 10
#' hPa according to Lasslop et al 2010
#' @param fixVPD boolean scalar or vector of nrow(theta):
#' fixVPD if TRUE the VPD effect is not considered and VPD is not part
#' of the computation
#' @param TRef numeric scalar of Temperature (degree Celsius) for
#' reference respiration RRef
#' @seealso \code{\link{REddyProc-package}}
#' @export
LightResponseCurveFitter_computeLRCGradient <- function(
		theta
		, Rg
		, VPD
		, Temp
		, VPD0 = 10
		, fixVPD = (k == 0)
		, TRef = 15
) {
	if (is.matrix(theta) ) {
		k <- theta[, 1]
		beta <- theta[, 2]
		alpha <- theta[, 3]
		RRef <- theta[, 4]
		E0 <- theta[, 5]
	} else {
		k <- theta[1]
		beta <- theta[2]
		alpha <- theta[3]
		RRef <- theta[4]
		E0 <- theta[5]
	}
	if (length(fixVPD) != length(VPD) )
		if (length(fixVPD) == 1L) fixVPD <- rep(fixVPD, length(VPD) ) else
			stop("Length of vector argument fixVPD must correspond to rows in theta.")
	Amax <- ifelse(fixVPD, beta,
			#ifelse(is.finite(VPD) & (VPD > VPD0), beta * exp(-k * (VPD-VPD0)), beta)
			ifelse((VPD > VPD0), beta * exp(-k * (VPD - VPD0)), beta)
	)
	#ex <- expression(beta * exp(-k * (VPD - VPD0)) ); deriv(ex, c("beta", "k"))
	dAmax_dkVPD <- ifelse(fixVPD, 0,
				ifelse(VPD > VPD0, beta * -(VPD - VPD0) * exp(-k * (VPD - VPD0)), 0)
		)
	dAmax_dbeta0 <- ifelse(fixVPD, 0,
				ifelse(VPD > VPD0, exp(-k * (VPD - VPD0)), 1)
		)
	#Reco<- RRef * exp(E0 * (1 / ((273.15 + 10)-227.13)-1 / (Temp + 273.15-227.13)))
	#ex <- expression(RRef * exp(E0 * (1 / ((273.15 + TRef)-227.13)-1 /
	#  (Temp + 273.15-227.13))) ); deriv(ex, c("RRef", "E0"))
	.expr7 <- 1 / (273.15 + TRef - 227.13) - 1 / (Temp + 273.15 - 227.13)
	.expr9 <- exp(E0 * .expr7)
	gradReco <- matrix(0, ncol = 2L, nrow = length(.expr9), dimnames =
	                     list(NULL, c("RRef", "E0")))
	gradReco[, "RRef"] <- dReco_dRRef <- .expr9
	gradReco[, "E0"] <- dReco_dE0 <- RRef * (.expr9 * .expr7)
	#
	gradGPP <- array(0, c(nrow(gradReco), 3L), list(NULL, c("k", "beta", "alpha")))
	dGPP_dAMax <- .self$computeGPPGradient(Rg, Amax, alpha)
	gradGPP[, "beta"] <- dGPP_dAMax[, 1] * dAmax_dbeta0
	gradGPP[, "k"] <- dGPP_dAMax[, 1] * dAmax_dkVPD
	gradGPP[, "alpha"] <- dGPP_dAMax[, 2]
	#NEP <- GPP - Reco
	gradNEP <- cbind(gradGPP, -gradReco)
	## list with gradient matrices. For each record
	## (length(Rg)), c("k", "beta", "alpha", "RRef")
	ans <- list(
			NEP = gradNEP
			, Reco = gradReco
			, GPP = gradGPP
	)
}
LightResponseCurveFitter$methods(computeLRCGradient =
                                  LightResponseCurveFitter_computeLRCGradient)

