# # This file registers all distributions when the package is loaded.
.onAttach <- function(libname, pkgname) {

	registerDistributions(list(
		dmnormLR = list(
			BUGSdist = "dmnormLR(mean, Q, tau, rank)",
			Rdist = "dmnormLR(mean, Q, tau, rank)",
			discrete = FALSE,
			types = c('value = double(1)',
								'mean = double(1)',
								'Q = double(2)',
								'tau = double(0)',
								'rank = double(0)'),
			mixedSizes = TRUE,
			pqAvail = FALSE)), verbose = F
	)

}

#' @title Calculate the rank of a square matrix
#' @param x A square matrix
#' @description
#' Return the integer rank of a nonnegative definite square matrix
#' @export
get_rank <- function(x){
	rc <- dim(x)
	if(rc[1]!=rc[2]) stop("Matrix is not square!")
	ev <- zapsmall(eigen(x)$values)
	if(any(ev < -1e-8)) stop("Matrix does not appear to be nonnegative definite!")
	return(sum(ev>0))
}
