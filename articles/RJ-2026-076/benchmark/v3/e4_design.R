## ---------------------------------------------------------------------------
## Evaluation v3, E4 design: data generation, MAR deletion, estimands, truth.
## Shared by e4_coverage.R. Design rationale in v3/README.md § E4.
##
## Eight variables (p = 8, all types the package handles):
##   y  numeric outcome of the linear analysis model
##   x1, x2 numeric; x3 binary (no/yes); x4 nominal (a/b/c); w count
##   b  binary outcome of the logistic analysis model (no/yes)
##   z  auxiliary variable, a proxy of y and b; drives the MAR deletion
## DGP "lin": every relation linear/additive on the link scale; the analysis
##   models are correctly specified except for omitted w in the y-model.
## DGP "nl": the same variables with nonlinear and interaction terms; the
##   analysis models stay linear/logistic, so the estimands are population
##   projections (the parameters the analyst's model converges to on full data).
## Truth for every estimand and DGP is computed once by Monte Carlo on
## 2e6 rows (cached in v3/e4_truth.rds); MC error < 0.002.
## ---------------------------------------------------------------------------

E4_TERMS <- c("lm_x1", "lm_x3yes", "glm_x1", "glm_x3yes", "mean_y", "prop_x4c")
E4_MODELS <- list(lm = y ~ x1 + x2 + x3 + x4, glm = b ~ x1 + x2 + x3)

gen_e4 <- function(n, dgp = c("lin", "nl")) {
  dgp <- match.arg(dgp)
  x1 <- stats::rnorm(n)
  if (dgp == "lin") {
    x2 <- 0.5 * x1 + sqrt(0.75) * stats::rnorm(n)
    p3 <- stats::plogis(-0.3 + 0.8 * x2)
    e4 <- cbind(0, 0.5 + 0.8 * x1, -0.5 - 0.6 * x2)
    lw <- 0.5 + 0.3 * x1
  } else {
    x2 <- 0.5 * x1 + 0.4 * (x1^2 - 1) + sqrt(0.75) * stats::rnorm(n)
    p3 <- stats::plogis(-0.3 + 0.8 * x2 + 0.8 * x1 * x2)
    e4 <- cbind(0, 0.5 + 0.8 * x1^2 - 0.8, -0.5 - 0.6 * x2 + 0.6 * x1 * x2)
    lw <- 0.5 + 0.4 * sin(1.5 * x1)
  }
  x3 <- factor(ifelse(stats::runif(n) < p3, "yes", "no"), levels = c("no", "yes"))
  pr <- exp(e4) / rowSums(exp(e4)); u <- stats::runif(n)
  x4 <- factor(c("a", "b", "c")[1L + (u > pr[, 1]) + (u > pr[, 1] + pr[, 2])],
               levels = c("a", "b", "c"))
  w  <- stats::rpois(n, exp(lw))
  x3y <- as.numeric(x3 == "yes")
  if (dgp == "lin") {
    y  <- 1 + x1 + 0.5 * x2 + 0.5 * x3y + 0.3 * (x4 == "b") + 0.2 * w + stats::rnorm(n)
    lb <- -0.5 + 0.7 * x1 + 0.5 * x2 - 0.6 * x3y
  } else {
    y  <- 1 + sin(1.5 * x1) + x1 + 0.5 * x2^2 + 0.5 * x3y + 0.5 * x1 * x3y +
          0.3 * (x4 == "b") + 0.2 * w + stats::rnorm(n)
    lb <- -0.5 + 0.7 * x1 + 0.5 * x2 - 0.6 * x3y + 0.6 * x1 * x2
  }
  b <- factor(ifelse(stats::runif(n) < stats::plogis(lb), "yes", "no"), levels = c("no", "yes"))
  z <- 0.6 * y + 0.8 * x3y + 0.8 * (b == "yes") + stats::rnorm(n, sd = 0.8)
  data.frame(y, x1, x2, x3, x4, w = as.integer(w), b, z)
}

## MAR, ~30 % per incomplete variable: y, x1, w driven by z; x3, b driven by x2
## (x2 and z complete); x4 MCAR 10 %. Intercepts are calibrated so that the
## expected rate is 30 % for a standardised driver (slope 1, logistic).
.e4_a30 <- local({
  zz <- stats::qnorm(seq(0.0005, 0.9995, by = 0.001))
  stats::uniroot(function(a) mean(stats::plogis(a + zz)) - 0.30, c(-5, 5))$root
})
ampute_e4 <- function(d, rate = 0.30) {
  n <- nrow(d); zs <- as.numeric(scale(d$z)); x2s <- as.numeric(scale(d$x2))
  a <- if (rate == 0.30) .e4_a30 else {
    zz <- stats::qnorm(seq(0.0005, 0.9995, by = 0.001))
    stats::uniroot(function(a) mean(stats::plogis(a + zz)) - rate, c(-6, 6))$root
  }
  del <- function(p) stats::runif(n) < p
  d$y [del(stats::plogis(a + zs))]  <- NA
  d$x1[del(stats::plogis(a + zs))]  <- NA
  d$w [del(stats::plogis(a - zs))]  <- NA
  d$x3[del(stats::plogis(a + x2s))] <- NA
  d$b [del(stats::plogis(a - x2s))] <- NA
  d$x4[del(rep(0.10, n))] <- NA
  d
}

## Complete-data fits of the six estimands on one frame; each is an lm/glm so
## that mice::pool() applies Rubin's rules with the right df.
e4_fits <- function(d) {
  d$x4c <- as.numeric(d$x4 == "c")
  list(lm = stats::lm(E4_MODELS$lm, data = d),
       glm = stats::glm(E4_MODELS$glm, data = d, family = stats::binomial()),
       mean_y = stats::lm(y ~ 1, data = d),
       prop_x4c = stats::lm(x4c ~ 1, data = d))
}
.e4_pick <- list(lm = c(lm_x1 = "x1", lm_x3yes = "x3yes"),
                 glm = c(glm_x1 = "x1", glm_x3yes = "x3yes"),
                 mean_y = c(mean_y = "(Intercept)"), prop_x4c = c(prop_x4c = "(Intercept)"))

## Point estimates only (truth computation).
e4_estimates <- function(d, fits = e4_fits, pick = .e4_pick) {
  f <- fits(d)
  unlist(lapply(names(pick), function(k) {
    v <- stats::coef(f[[k]])[pick[[k]]]; names(v) <- names(pick[[k]]); v
  }))
}

## CIs from one completed frame (naive complete-data inference).
e4_ci_single <- function(d, fits = e4_fits, pick = .e4_pick) {
  f <- fits(d)
  do.call(rbind, lapply(names(pick), function(k) {
    tm <- pick[[k]]
    ci <- if (k == "glm") suppressMessages(stats::confint.default(f[[k]]))
          else stats::confint(f[[k]])
    data.frame(term = names(tm), estimate = stats::coef(f[[k]])[tm],
               lower = ci[tm, 1], upper = ci[tm, 2], b = NA_real_, ubar = NA_real_,
               fmi = NA_real_, row.names = NULL)
  }))
}

## Rubin's rules over m completed frames. `fits`/`pick` default to E4; E4b passes its own.
e4_ci_pool <- function(dfs, fits = e4_fits, pick = .e4_pick) {
  fl <- lapply(dfs, fits)
  do.call(rbind, lapply(names(pick), function(k) {
    tm <- pick[[k]]
    p  <- mice::pool(mice::as.mira(lapply(fl, `[[`, k)))
    s  <- summary(p, conf.int = TRUE)
    s  <- s[match(tm, as.character(s$term)), ]
    pp <- p$pooled[match(tm, as.character(p$pooled$term)), ]
    data.frame(term = names(tm), estimate = s$estimate, lower = s[["2.5 %"]],
               upper = s[["97.5 %"]], b = pp$b, ubar = pp$ubar, fmi = pp$fmi,
               row.names = NULL)
  }))
}

e4_truth <- function(n_mc = 2e6) {
  f <- file.path(V3_DIR, "e4_truth.rds")
  if (file.exists(f)) return(readRDS(f))
  tr <- lapply(c(lin = "lin", nl = "nl"), function(g) {
    set.seed(if (g == "lin") 424242L else 434343L)
    e4_estimates(gen_e4(n_mc, g))
  })
  saveRDS(tr, f)
  tr
}
