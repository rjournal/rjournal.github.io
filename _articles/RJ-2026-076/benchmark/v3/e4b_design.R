## ---------------------------------------------------------------------------
## Evaluation v3, E4b design ("nl_strong"): inference when the analysis model
## contains interactions and curvature. Added 2026-11-18 after E4, declared as
## an addition (README § E4b); E4 is reported unchanged.
##
## Same eight variables as E4. The outcome models carry strong nonlinear terms
## at a higher signal-to-noise ratio than E4's "nl" DGP, and the analysis
## models are CORRECTLY specified (they contain those terms), so complete-data
## model-based CIs are valid and no sandwich SEs are needed:
##   lm(y ~ x1 * x3 + I(x1^2) + x2 + x4 + w)      y | . has sd 0.7
##   glm(b ~ x1 * x2 + x3, binomial)
## Estimands: the three nonlinear coefficients (x1:x3yes, x1^2, x1:x2 in the
## glm), the main effects of x1 in both models, the mean of y.
## Linear FCS (mice defaults) imputes y and b without these terms and should
## pull the nonlinear coefficients towards 0.
## Requires e4_design.R (ampute_e4, e4_ci_single/e4_ci_pool).
## ---------------------------------------------------------------------------

E4B_TERMS <- c("lm_x1x3", "lm_x1sq", "lm_x1", "glm_x1x2", "glm_x1", "mean_y")

gen_e4b <- function(n) {
  x1 <- stats::rnorm(n)
  x2 <- 0.5 * x1 + sqrt(0.75) * stats::rnorm(n)
  x3 <- factor(ifelse(stats::runif(n) < stats::plogis(-0.3 + 0.8 * x2), "yes", "no"),
               levels = c("no", "yes"))
  e4 <- cbind(0, 0.5 + 0.8 * x1, -0.5 - 0.6 * x2)
  pr <- exp(e4) / rowSums(exp(e4)); u <- stats::runif(n)
  x4 <- factor(c("a", "b", "c")[1L + (u > pr[, 1]) + (u > pr[, 1] + pr[, 2])],
               levels = c("a", "b", "c"))
  w  <- stats::rpois(n, exp(0.5 + 0.3 * x1))
  x3y <- as.numeric(x3 == "yes")
  y  <- 1 + x1 + 0.5 * x2 + 0.5 * x3y + 1.0 * x1 * x3y + 0.5 * x1^2 +
        0.3 * (x4 == "b") + 0.2 * w + stats::rnorm(n, sd = 0.7)
  lb <- -0.5 + 0.7 * x1 + 0.5 * x2 - 0.6 * x3y + 0.8 * x1 * x2
  b  <- factor(ifelse(stats::runif(n) < stats::plogis(lb), "yes", "no"), levels = c("no", "yes"))
  z  <- 0.6 * y + 0.8 * x3y + 0.8 * (b == "yes") + stats::rnorm(n, sd = 0.8)
  data.frame(y, x1, x2, x3, x4, w = as.integer(w), b, z)
}

e4b_fits <- function(d) {
  list(lm = stats::lm(y ~ x1 * x3 + I(x1^2) + x2 + x4 + w, data = d),
       glm = stats::glm(b ~ x1 * x2 + x3, data = d, family = stats::binomial()),
       mean_y = stats::lm(y ~ 1, data = d))
}
.e4b_pick <- list(lm = c(lm_x1x3 = "x1:x3yes", lm_x1sq = "I(x1^2)", lm_x1 = "x1"),
                  glm = c(glm_x1x2 = "x1:x2", glm_x1 = "x1"),
                  mean_y = c(mean_y = "(Intercept)"))

e4b_truth <- function(n_mc = 2e6) {
  f <- file.path(V3_DIR, "e4b_truth.rds")
  if (file.exists(f)) return(readRDS(f))
  set.seed(454545L)
  tr <- e4_estimates(gen_e4b(n_mc), fits = e4b_fits, pick = .e4b_pick)
  saveRDS(tr, f)
  tr
}
