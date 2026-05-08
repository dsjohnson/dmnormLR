# # This file registers all distributions when the package is loaded.
.onAttach <- function(libname, pkgname) {

	registerDistributions(list(
		dmnormLR = list(
			BUGSdist = "dmnormLR(mean, Q, tau, rank)",
			Rdist = "dmnormLR(mean, Q, tau, rank)",
			discrete = FALSE,
			types = c('value = double(0)',
								'mean = double(1)',
								'Q = double(2)',
								'tau = double(0)',
								'rank = double(0)'),
			mixedSizes = TRUE,
			pqAvail = FALSE)), verbose = F
	)

}
