# =====================================================================
#  park-wang-xu.R -- reproduction script for the accepted article
#  R Journal submission 2025-105
#
#  The numerical methods, inputs, seeds, tables, and supplementary checks
#  are unchanged from the versions verified during review.
#
#  CHANGES FROM v1 (submitted version)
#
#  1. SEEDING (Reviewer 1; also requested by the Editor).
#     set.seed(1234) was previously called ONCE, immediately before each
#     apply() loop that fills an operating-characteristic table.  Because
#     apply() advances the RNG stream from row to row, only the FIRST row
#     of each table started from a known state; every later row depended
#     on how much randomness the preceding rows had consumed, so those
#     rows could not be reproduced.  The seed is now set INSIDE the
#     per-row evaluation, so that EVERY row starts from the same known
#     state.  design_table() does this internally.
#
#  2. UNIFIED INTERFACE (Reviewer 3, comment 45).
#     The expand.grid()/apply() idiom over the earlier interface, which
#     required unpacking unnamed vectors by position, is replaced by
#     design_table(), which sweeps tests and criteria and returns a named
#     data frame.  Individual designs use rule() and op().  The earlier
#     functions were deprecated in OptOTrials 1.0.3 and removed in 1.1.0;
#     this script requires 1.1.0 or later.
#
#  3. EN is computed from the simulated columns, never transcribed.
#
#  This script reproduces every table and quoted figure in the article.
# =====================================================================

library("OptOTrials")
## Install the package from CRAN if needed:  install.packages("OptOTrials")
## The unified interface requires version 1.1.0 or later. Version 1.1.1, the
## version described in the article, differs from 1.1.0 only in DESCRIPTION
## metadata (repository links), so the results are identical.
stopifnot(packageVersion("OptOTrials") >= "1.1.0")

SEED  <- 1234
nsim  <- 10000
alpha <- 0.05
beta  <- 0.2


### ------------------------------------------------------------------
### Example 1  (Barthel index, 6 ordered categories, OR = 3.06)
### ------------------------------------------------------------------
or <- 3.06
p1 <- c(0.075, 0.182, 0.319, 0.243, 0.015, 0.166)   # control
p2 <- p2_fun(p1, log(or))                           # experimental
p2

## Table: F designs, decision rules and operating characteristics.
## on_degenerate = "none" returns the raw optimum, so that the degenerate
## criterion-2 design is shown as it arises and discussed in the text.
ex1_table <- design_table(alpha, beta, p1, p2,
                          tests = c("S", "M"), criteria = 1:5,
                          stopping = "F", nsim = nsim, seed = SEED,
                          on_degenerate = "none", digits = 3)
ex1_table

## Companion table: interim stopping probabilities, futility and
## superiority reported separately (Reviewers 1 and 3).
ex1_stopping <- ex1_table[, c("test", "criterion",
                              "p_fut_H0", "p_sup_H0", "p_fut_Ha", "p_sup_Ha")]
ex1_stopping

## Criterion 2 is degenerate.  From version 1.1.0 rule() detects this and
## substitutes the single-stage design; this is the row labelled 2* in the
## article.
ex1_crit2_S <- rule(alpha, beta, p1, p2, test = "S", stopping = "F",
                    criterion = 2)                  # warns, falls back
ex1_crit2_S

## Single-stage designs used for comparison.
for (tt in c("S", "M")) {
  d <- rule(alpha, beta, p1, p2, test = tt, stopping = "none")
  print(d)
  print(op(d, nsim = nsim, seed = SEED))
}



### ------------------------------------------------------------------
### Example 2  (3 ordered categories, uniform control)
### ------------------------------------------------------------------
p1 <- c(1/3, 1/3, 1/3)
p2 <- c(1/2, 1/3, 1/6)

## The proportional odds assumption fails here.  From version 1.1.0 the
## function says so and warns; no if (is.na(...)) print(...) is needed
## (Reviewer 3, comment 38).
Proportional_odds_assumption(p1, p2)

ex2_table <- design_table(alpha, beta, p1, p2,
                          tests = c("M", "W"), criteria = 1:5,
                          stopping = "FS", nsim = nsim, seed = SEED,
                          on_degenerate = "none", digits = 3)
ex2_table

ex2_stopping <- ex2_table[, c("test", "criterion",
                              "p_fut_H0", "p_sup_H0", "p_fut_Ha", "p_sup_Ha")]
ex2_stopping

## Single-stage comparator for Example 2 (Reviewer 3, comment 39).
d_ss <- rule(alpha, beta, p1, p2, test = "M", stopping = "none")
d_ss
op(d_ss, nsim = nsim, seed = SEED)




### ------------------------------------------------------------------
### Computational performance  (Section "Computational performance")
### Reproduces the timings quoted in the manuscript.  Medians of 5 runs.
### ------------------------------------------------------------------
med <- function(f, k = 5)
  round(median(replicate(k, as.numeric(system.time(f())["elapsed"]))), 3)

p3 <- c(1/3, 1/3, 1/3); p3b <- c(1/2, 1/3, 1/6)
p8 <- rep(1/8, 8);      p8b <- p2_fun(p8, log(2))
pA <- c(0.075, 0.182, 0.319, 0.243, 0.015, 0.166); pB <- p2_fun(pA, log(3.06))

t_J3 <- med(function() for (cr in 1:5)
  rule(alpha, beta, p3, p3b, test = "M", stopping = "F", criterion = cr))
t_J8 <- med(function() for (cr in 1:5)
  rule(alpha, beta, p8, p8b, test = "M", stopping = "F", criterion = cr))
t_FS <- med(function()
  rule(alpha, beta, p3, p3b, test = "M", stopping = "FS", criterion = 1))
cat(sprintf("\nF design, 5 criteria, J=3 : %.2f s (%.2f s per criterion)\n", t_J3, t_J3/5))
cat(sprintf("F design, 5 criteria, J=8 : %.2f s (%.2f s per criterion)\n", t_J8, t_J8/5))
cat(sprintf("FS design, one criterion  : %.2f s\n", t_FS))

d_t <- rule(alpha, beta, pA, pB, test = "M", stopping = "F", criterion = 1)
tv <- numeric(0)
for (ns in c(1000, 10000, 100000)) {
  tt <- med(function() op(d_t, nsim = ns, seed = 1), 3); tv <- c(tv, tt)
  cat(sprintf("op(), nsim = %-6d   : %.2f s (%.1f us per replicate per hypothesis)\n",
              ns, tt, tt/ns/2*1e6))
}
cat(sprintf("scaling: 10000/1000 = %.1fx, 100000/10000 = %.1fx (exact linearity would be 10x)\n",
            tv[2]/tv[1], tv[3]/tv[2]))
t_tab <- med(function() suppressWarnings(
  design_table(alpha, beta, pA, pB, tests = c("S","M"), criteria = 1:5,
               stopping = "F", nsim = nsim, seed = SEED, on_degenerate = "none")), 3)
cat(sprintf("Example 1 table (8 non-degenerate designs) : %.2f s\n", t_tab))


### ------------------------------------------------------------------
### Small-sample assessment of the asymptotic approximation
### Empirical type I error of the asymptotic threshold at a nominal
### one-sided 0.05, from 50000 simulated trials per sample size.
### ------------------------------------------------------------------
## The variance kernels QR_fun(), V_S.over.nk() and W_W() are exported, so the
## asymptotic threshold at a fixed sample size can be computed directly here
## rather than through rule(), which returns the optimal size instead.
emp_alpha <- function(p1, n, lambda = 1, nsim = 50000, seed = 20260824) {
  set.seed(seed)
  J <- length(p1); n1 <- round(n/(1+lambda)); n2 <- n - n1
  za <- qnorm(0.05, lower.tail = FALSE)
  X <- rmultinom(nsim, n1, p1); Y <- rmultinom(nsim, n2, p1)
  cum <- function(m) rbind(0, apply(m, 2, cumsum)[-nrow(m), , drop = FALSE])
  Tm <- colSums((X/n1) * (cum(Y)/n2)) - colSums((Y/n2) * (cum(X)/n1))
  vM <- ((1+lambda)*QR_fun(p1,p1) + (1+1/lambda)*QR_fun(p1,p1)) / n
  mean(Tm > za*sqrt(vM))
}
cat("\nSmall-sample validity, empirical type I error (nominal 0.05, MCSE 0.001)\n")
cat("  Example 1 distribution (J = 6):\n")
for (n in c(10, 20, 28, 35, 100))
  cat(sprintf("    n = %3d : %.3f\n", n, emp_alpha(pA, n)))
cat("  Example 2 distribution (J = 3):\n")
for (n in c(10, 20, 28, 35))
  cat(sprintf("    n = %3d : %.3f\n", n, emp_alpha(p3, n)))


### ------------------------------------------------------------------
### Calibration summary  (Section "Monte Carlo error and calibration")
### ------------------------------------------------------------------
al <- c(ex1_table$alpha, ex2_table$alpha)
al <- al[!is.na(al)]
cat(sprintf("\nCalibration: %d of %d estimated type I error rates lie below 0.05",
            sum(al < 0.05), length(al)))
cat(sprintf("; Example 2 alone: %d of %d; maximum observed %.3f.\n",
            sum(ex2_table$alpha < 0.05, na.rm = TRUE),
            sum(!is.na(ex2_table$alpha)), max(al)))


### ------------------------------------------------------------------
### Equivalence of the three test statistics
### Reproduces the thresholds quoted at n = 28 and the statement that the
### three statistics are monotone transformations of one another.
### ------------------------------------------------------------------
n_eq <- 28; lam <- 1
za_eq <- qnorm(0.05, lower.tail = FALSE)
thr_S <- za_eq * sqrt(V_S.over.nk(pA, pA, lam) * n_eq)
thr_M <- za_eq * sqrt(((1+lam)*QR_fun(pA, pA) + (1+1/lam)*QR_fun(pA, pA)) / n_eq)
thr_W <- 0.5 + za_eq * sqrt(W_W(pA, pA, lam) / n_eq)
cat(sprintf("\nThresholds at n = %d for a nominal one-sided 0.05: S = %.3f, M = %.3f, W = %.3f\n",
            n_eq, thr_S, thr_M, thr_W))

set.seed(99)
J_eq <- length(pA); nc_eq <- ceiling(n_eq/(lam+1)); ne_eq <- n_eq - nc_eq
stat_S <- function(g1, g2) {
  L <- c(0, cumsum(g1[-J_eq])); U <- c(rev(cumsum(rev(g1[-1]))), 0)
  sum(g2 * (U - L)) / (sum(g1) + sum(g2))
}
stat_M <- function(g1, g2)
  (sum(g1[-1]*cumsum(g2[-J_eq])) - sum(g2[-1]*cumsum(g1[-J_eq]))) / (sum(g1)*sum(g2))
stat_W <- function(nc, ne, g1, g2)
  sum(outer(ne, nc, function(a, b) ifelse(a < b, 1, ifelse(a == b, 0.5, 0)))) /
  (sum(g1) * sum(g2))
N_eq <- 4000
S_v <- M_v <- W_v <- numeric(N_eq)
for (i in seq_len(N_eq)) {
  nc <- sample(seq_len(J_eq), nc_eq, TRUE, pA)
  ne <- sample(seq_len(J_eq), ne_eq, TRUE, pA)
  g1 <- tabulate(nc, J_eq); g2 <- tabulate(ne, J_eq)
  S_v[i] <- stat_S(g1, g2); M_v[i] <- stat_M(g1, g2); W_v[i] <- stat_W(nc, ne, g1, g2)
}
cat(sprintf("Sample correlations over %d simulated trials: cor(S,M) = %.6f, cor(S,W) = %.6f, cor(M,W) = %.6f\n",
            N_eq, cor(S_v, M_v), cor(S_v, W_v), cor(M_v, W_v)))
cat(sprintf("Disagreements in the reject/not-reject decision: S vs M %d, M vs W %d, out of %d\n",
            sum((S_v > thr_S) != (M_v > thr_M)), sum((M_v > thr_M) != (W_v > thr_W)), N_eq))


### ------------------------------------------------------------------
### External comparison with MAMS  (run LAST on purpose)
###
### MAMS attaches cli, and cli exports rule(), which masks
### OptOTrials::rule() for the rest of the session.  This block is
### therefore placed after all OptOTrials work is finished.  A user who
### needs both in one session should call OptOTrials::rule() explicitly.
###
### The ordinal endpoint requires ordinal.mams(), not the general mams()
### interface, and ufix = 100 gives the futility-only design.
### Verified under MAMS 3.0.3: 16 per arm per stage (n1 = 32, n2 = 64),
### l = (-2.3262, 1.6449) for obf and (-1.6448, 1.6448) for pocock.
### ------------------------------------------------------------------
p1 <- c(0.075, 0.182, 0.319, 0.243, 0.015, 0.166)
if (requireNamespace("MAMS", quietly = TRUE)) {
  for (sh in c("obf", "pocock")) {
    m <- MAMS::ordinal.mams(prob = p1, or = 3.06, or0 = 1, K = 1, J = 2,
                            alpha = alpha, power = 1 - beta,
                            r = c(1, 2), r0 = c(1, 2),
                            ushape = "fixed", ufix = 100, lshape = sh,
                            sample.size = TRUE)
    cat("\nMAMS", sh, ": n per arm per stage =", m$n,
        " => n1 =", 2 * m$n, ", n2 =", 4 * m$n,
        "\n  l =", round(m$l, 4), "\n")
  }
}


### ------------------------------------------------------------------
### Provenance
### ------------------------------------------------------------------
cat("\n--- provenance ---\n")
cat("OptOTrials version:", as.character(packageVersion("OptOTrials")), "\n")
cat("seed:", SEED, "  nsim:", nsim, "\n")
print(sessionInfo())
