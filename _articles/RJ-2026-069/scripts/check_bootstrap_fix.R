#############################################################################
# Reproducible numerical check: WMAP 1.3.2 bootstrap alignment + cross-fitting
#
# Small fixed dataset (N = 60), fixed seed. Verifies, for every bootstrap replicate produced by causal.estimate(..., B > 0):
#
#   (A) Resampling-index alignment:
#       the balancing weights used in the moment calculation for a replicate
#       are exactly the weights *estimated on that same replicate's sample*
#       (row for row), not weights estimated on one sample and applied to a
#       different one.
#
#   (B) Fold-by-observation assignment:
#       when fn.folds_by_observation() builds cross-fitting folds for a
#       bootstrap replicate, every duplicated copy of a resampled original
#       subject falls in exactly one fold (no unit both trains and
#       validates the propensity model within the same replicate).
#
#   (C) Cross-fitting parity:
#       fn.RF_ZFirst() is called, for every bootstrap replicate, with a
#       fixed nodesize AND non-NULL fold_ids -- i.e. it takes the
#       cross-fit branch (fn.RF_crossfit_once), not the old single
#       in-sample-fit branch (fn.RF_fit_single) used before.
#############################################################################

suppressPackageStartupMessages(library(WMAP))

cat("WMAP version:   ", as.character(packageVersion("WMAP")), "\n")

## Small fixed dataset (N = 60, J = 3 sites, K = 2 groups, p = 3 covariates) balanced across S x Z cells
set.seed(123)
N <- 60; J <- 3; K <- 2; p <- 3

S <- factor(rep(seq_len(J), each = N / J))
Z <- factor(rep(rep(seq_len(K), each = (N / J) / K), times = J))
stopifnot(length(S) == N, length(Z) == N)
X <- matrix(rnorm(N * p), nrow = N, ncol = p,
            dimnames = list(NULL, paste0("X", seq_len(p))))
Y <- matrix(rnorm(N), nrow = N, ncol = 1, dimnames = list(NULL, "Y"))

cat("Fixed dataset: N =", N, " J =", J, " K =", K, " p =", p, "\n")
cat("S x Z cell counts:\n"); print(table(Z, S)); cat("\n")

##  Spy on balancing.weights() / fn.Stage2()  -> check (A)
##  Spy on fn.folds_by_observation()          -> check (B)
##  Spy on fn.RF_ZFirst()                     -> check (C)
calls <- new.env(parent = emptyenv())
calls$estimated_from <- list()
calls$applied_to     <- list()

fold_calls <- list()
zfirst_calls <- list()

ns <- asNamespace("WMAP")

real_weights <- get("balancing.weights", envir = ns)
real_stage2  <- get("fn.Stage2", envir = ns)
real_folds   <- get("fn.folds_by_observation", envir = ns)
real_zfirst  <- get("fn.RF_ZFirst", envir = ns)

spy_weights <- function(S, Z, X, ...) {
  res <- real_weights(S, Z, X, ...)
  calls$estimated_from[[length(calls$estimated_from) + 1]] <<-
    list(S = S, Z = Z, X = X, wt = res$wt.v)
  res
}
spy_stage2 <- function(local_data, local_wt.v, ...) {
  calls$applied_to[[length(calls$applied_to) + 1]] <<-
    list(S = local_data$S, Z = local_data$Z, X = local_data$X, wt = local_wt.v)
  real_stage2(local_data, local_wt.v, ...)
}
spy_folds <- function(data, orig_idx, n_folds = 5L) {
  res <- real_folds(data, orig_idx, n_folds)
  fold_calls[[length(fold_calls) + 1]] <<- list(fold_ids = res, orig_idx = orig_idx)
  res
}
spy_zfirst <- function(data, svdCutoff, nodesize = NULL, fold_ids = NULL) {
  zfirst_calls[[length(zfirst_calls) + 1]] <<- list(
    nodesize_null = is.null(nodesize),
    fold_ids_null = is.null(fold_ids)
  )
  real_zfirst(data, svdCutoff, nodesize = nodesize, fold_ids = fold_ids)
}

unlockBinding("balancing.weights", ns);      assign("balancing.weights", spy_weights, envir = ns)
unlockBinding("fn.Stage2", ns);              assign("fn.Stage2", spy_stage2, envir = ns)
unlockBinding("fn.folds_by_observation", ns); assign("fn.folds_by_observation", spy_folds, envir = ns)
unlockBinding("fn.RF_ZFirst", ns);           assign("fn.RF_ZFirst", spy_zfirst, envir = ns)

## Run causal.estimate() with B = 4 bootstrap replicates, IC method
B <- 4
set.seed(321)
fit <- WMAP::causal.estimate(S, Z, X, Y, B = B, method = "IC", verbose = FALSE)

assign("balancing.weights", real_weights, envir = ns)
assign("fn.Stage2", real_stage2, envir = ns)
assign("fn.folds_by_observation", real_folds, envir = ns)
assign("fn.RF_ZFirst", real_zfirst, envir = ns)
lockBinding("balancing.weights", ns)
lockBinding("fn.Stage2", ns)
lockBinding("fn.folds_by_observation", ns)
lockBinding("fn.RF_ZFirst", ns)

cat("causal.estimate() completed with B =", B, "replicates.\n\n")

## ---------------------------------------------------------------------
## CHECK (A): weight/sample alignment for every bootstrap replicate
## ---------------------------------------------------------------------
cat("=== Check (A): resampling-index alignment ===\n")
stopifnot(length(calls$estimated_from) == B + 1)  # point estimate + B replicates
stopifnot(length(calls$applied_to)     == B + 1)

align_ok <- logical(B)
for (b in seq_len(B)) {
  idx <- b + 1  # index 1 is the point estimate
  est <- calls$estimated_from[[idx]]
  app <- calls$applied_to[[idx]]
  ok <- isTRUE(all.equal(app$X, est$X)) &&
        identical(app$S, est$S) &&
        identical(app$Z, est$Z) &&
        identical(app$wt, est$wt) &&
        (sd(app$wt) > 0) &&
        (length(app$wt) == nrow(app$X))
  align_ok[b] <- ok
  cat(sprintf("  replicate %d: weights applied to estimating sample = %s  (n=%d, sd(wt)=%.4f)\n",
              b, ok, length(app$wt), sd(app$wt)))
}
cat(sprintf("-> All %d replicates aligned: %s\n\n", B, all(align_ok)))

## ---------------------------------------------------------------------
## CHECK (B): fold assignment keeps duplicated units in one fold
## ---------------------------------------------------------------------
cat("=== Check (B): duplicated resampled units stay in a single fold ===\n")
stopifnot(length(fold_calls) == B)  # one fn.folds_by_observation() call per replicate

fold_ok <- logical(B)
for (b in seq_len(B)) {
  rec <- fold_calls[[b]]
  by_obs <- tapply(rec$fold_ids, rec$orig_idx, function(f) length(unique(f)))
  fold_ok[b] <- all(by_obs == 1)
  cat(sprintf("  replicate %d: %d resampled rows, %d distinct original units, all single-fold = %s\n",
              b, length(rec$fold_ids), length(by_obs), fold_ok[b]))
}
cat(sprintf("-> No duplicated unit split across folds on any replicate: %s\n\n", all(fold_ok)))

## ---------------------------------------------------------------------
## CHECK (C): fn.RF_ZFirst() takes the cross-fit branch for every bootstrap replicate, never the single in-sample-fit branch
## ---------------------------------------------------------------------
cat("=== Check (C): cross-fitting branch used in bootstrap propensity step ===\n")
stopifnot(length(zfirst_calls) == B + 1)  # point estimate + B replicates

boot_zfirst <- zfirst_calls[-1]  # call 1 is the point estimate (nodesize = NULL)
cat(sprintf("  point estimate call: nodesize supplied = %s (expected FALSE -> tunes)\n",
            !zfirst_calls[[1]]$nodesize_null))

branch_ok <- logical(B)
for (b in seq_len(B)) {
  rec <- boot_zfirst[[b]]
  branch_ok[b] <- (!rec$nodesize_null) && (!rec$fold_ids_null)
  cat(sprintf("  replicate %d: nodesize supplied = %s, fold_ids supplied = %s -> cross-fit branch = %s\n",
              b, !rec$nodesize_null, !rec$fold_ids_null, branch_ok[b]))
}
cat(sprintf("-> Cross-fit branch used on all %d bootstrap replicates (no single in-sample fits): %s\n\n",
            B, all(branch_ok)))

## ---------------------------------------------------------------------
## Overall verdict
## ---------------------------------------------------------------------
overall <- all(align_ok) && all(fold_ok) && all(branch_ok)

cat("=====================================================\n")
cat("OVERALL RESULT:", ifelse(overall, "PASS", "FAIL"), "\n")
cat("=====================================================\n")
