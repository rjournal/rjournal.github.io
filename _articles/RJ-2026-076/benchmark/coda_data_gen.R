## Compositional data generation for the deepImp benchmark.
## Ported verbatim from the 2020 study
## (dev-materials/sim-comparison-highdim/simulate_zeros_5_memory_load.R), with the
## keras/old-source baggage removed. Faithful to the design used in Templ (2021):
## a block of d1 uncorrelated parts and a block of d2 correlated parts, combined
## through balances, then mapped to the simplex via the inverse clr.

suppressMessages({
  library(geozoo)
  library(mvtnorm)
  library(robCompositions)
})

## Balance/contrast matrix for a (d1 uncorrelated)+(d2 correlated) block design.
constructY <- function(d1, d2) {
  dd <- d1 + d2 + 1
  Y <- matrix(1, nrow = dd + 1, ncol = dd)
  Y1 <- Y[1:(d1 + 1), 2:(d1 + 1)]
  Y2 <- Y[(d1 + 2):(d1 + d2 + 2), (d1 + 2):(d1 + d2 + 1)]
  Y1[lower.tri(Y1)] <- -1
  Y1[upper.tri(Y1)] <- 0
  Y2[lower.tri(Y2)] <- -1
  Y2[upper.tri(Y2)] <- 0
  Y <- matrix(0, nrow = dd + 1, ncol = dd)
  Y[, 1] <- c(rep(1, d1 + 1), rep(-1, d2 + 1))
  Y[1:(d1 + 1), 2:(d1 + 1)] <- Y1
  Y[(d1 + 2):(d1 + d2 + 2), (d1 + 2):(d1 + d2 + 1)] <- Y2
  Y <- data.frame(Y)
  names(Y) <- paste0("e", 1:(d1 + d2 + 1))
  Y
}

## Generate compositional data. Returns X (with first-coordinate variation) and
## X1 (the reference composition with the first coordinate set to zero), used as
## the ground truth for the error metrics. Full study: d1 = d2 = 49, n = 200.
gendata <- function(n = 1000, corbl = 0.5, sdfirst = 0.1, d1 = 2, d2 = 2) {
  res <- sphere.solid.random(p = d1, n = n)
  x1 <- res$points
  R2 <- matrix(corbl, d2, d2)
  diag(R2) <- rep(1, d2)
  x2 <- rmvnorm(n, mean = rep(0, d2), sigma = R2)
  Y <- constructY(d1, d2)
  pk <- apply(sign(Y) > 0, 2, sum)
  mk <- apply(sign(Y) < 0, 2, sum)
  V <- Y
  for (l in 1:nrow(V)) {
    for (k in 1:ncol(V)) {
      if (Y[l, k] > 0)      V[l, k] <-  1 / pk[k] * sqrt((pk[k] * mk[k]) / (pk[k] + mk[k]))
      else if (Y[l, k] < 0) V[l, k] <- -1 / mk[k] * sqrt((pk[k] * mk[k]) / (pk[k] + mk[k]))
    }
  }
  Z <- cbind(rnorm(nrow(x1), 0, sdfirst), x1, x2)
  X.clr <- Z %*% t(V)
  X <- cenLRinv(X.clr, useClassInfo = FALSE)
  Z1 <- cbind(rep(0, nrow(x1)), x1, x2)
  X1.clr <- Z1 %*% t(V)
  X1 <- cenLRinv(X1.clr, useClassInfo = FALSE)
  list(X = X, X1 = X1, Y = Y, V = V, d1 = d1, d2 = d2, Z = Z)
}

## Introduce rounded zeros: per column, set values below the p-quantile to 0 and
## return the per-column detection limits used.
add_zeros_cols <- function(X, p = 0.1) {
  X <- as.matrix(X)
  DL <- apply(X, 2, quantile, probs = p)
  for (j in seq_len(ncol(X))) X[X[, j] < DL[j], j] <- 0
  list(X = as.data.frame(X), DL = DL)
}
