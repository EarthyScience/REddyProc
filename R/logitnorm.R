# random, percentile, density and quantile function of the logit-normal distribution
# and estimation of parameters from percentiles by Sum of Squares Newton optimization
#

#' logit
#' Transforming (0,1) to normal scale (-Inf Inf)
#' @details function \eqn{ logit(p)= log \left( \frac{p}{1-p} \right) = log(p) - log(1-p) }
#' @seealso \code{\link{invlogit}}
#' @noRd
logit <- function(
	p,...
){
	qlogis(p,...)
}

#' invlogit
#' Transforming (-Inf,Inf) to original scale (0,1)
#' @details function \eqn{f(z) = \frac{e^{z}}{e^{z} + 1} \! = \frac{1}{1 + e^{-z}} \!}
#' @seealso \code{\link{logit}}
#' @noRd
invlogit <- function(
	q,...
){
	plogis(q,...)
}

