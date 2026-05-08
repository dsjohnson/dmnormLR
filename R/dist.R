#' Custom Multivariate normal distributions for models where the precision matrix is not full rank
#'
#' @aliases dmnormLR rmnormLR
#'
#' @name dmnormLR
#' @param x variable
#' @param mean mean vector
#' @param Q Precision matrix, not necessarily full rank
#' @param tau Precision scale parameter
#' @param rank Q matrix rank
#' @param log Return log density
#' @param n Sample size (ignored)
#' @author Devin Johnson
#' @rdname dmnormLR
#' @import nimble
#' @export
dmnormLR <- nimbleFunction(
	run = function(x = double(1), mean = double(1),
								 Q = double(2), tau = double(0),
								 rank = double(0),
								 log = integer(0, default = 0)) {

		returnType(double(0))
		dev <- x - mean
		quadForm <- tau * sum(dev * (Q %*% dev))
		lp <- 0.5 * (rank * log(tau) - quadForm)
		if (log) return(lp) else return(exp(lp))
	}
)

# Fake random generator
#' @rdname dmnormLR
#' @export
rmnormLR <- nimbleFunction(
	run = function(n = integer(0), mean = double(1),
								 Q = double(2), tau = double(0), rank = double(0)) {
		returnType(double(1))
		return(rep(0, length(mean))) # Dummy return for MCMC
	}
)

# Here's a real rmnormLR if needed
# rMNormPrecisionSingularTau <- nimbleFunction(
# 	run = function(n = integer(0), mean = double(1),
# 								 Q = double(2), tau = double(0), rank = double(0)) {
#
# 		returnType(double(1))
# 		if(n != 1) print("Only n = 1 supported")
#
# 		# 1. Eigen-decomposition of Q
# 		# In a real model, you'd want to pre-calculate this!
# 		# NIMBLE's eigen() returns a list with 'values' and 'vectors'
# 		eig <- eigen(Q)
# 		evals <- eig$values
# 		evecs <- eig$vectors
#
# 		p <- length(mean)
# 		z <- rowvec(p)
#
# 		# 2. Sample in the 'rank' dimensions
# 		# We assume eigenvalues are sorted descending (standard for eigen())
# 		for(i in 1:p) {
# 			if(i <= rank) {
# 				# Scale by the precision (tau * eigenvalue)
# 				z[i] <- rnorm(1, 0, 1) / sqrt(tau * evals[i])
# 			} else {
# 				# These are the null-space dimensions (zero eigenvalues)
# 				z[i] <- 0
# 			}
# 		}
#
# 		# 3. Project back to the original space
# 		# x = V %*% z + mean
# 		res <- (evecs %*% as.col(z))[,1] + mean
#
# 		return(res)
# 	}
# )
