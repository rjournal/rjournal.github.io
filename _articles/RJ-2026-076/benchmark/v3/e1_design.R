## ---------------------------------------------------------------------------
## Evaluation v3, E1 design (reduced core grid): data generation, deletion
## mechanisms and the E3 metrics. Shared by e1_core.R. Rationale and the
## hypotheses written down before the runs: v3/README.md § E1 + E2.
##
## DGP "lin" (linear-latent): the round-2 design (../mixed_data_gen.R) without
##   the copula package and with fixed margins. Ten columns from a latent normal
##   vector with exchangeable correlation 0.6: 4 continuous, 2 counts (Poisson
##   quantiles), 2 binary and 2 four-level nominal columns (thresholded).
## DGP "nl" (smooth nonlinear + interactions): Pilot B's gen_B, unchanged. Eight
##   columns; x4 is smooth in x1, x2; x5 and y carry interactions; the binary c1
##   and the three-level c2 come from logits with interactions.
## Two columns stay complete in each DGP (the MAR drivers).
## ---------------------------------------------------------------------------

E1_ROLES <- list(
  lin = list(drivers = c("cont1", "cont2"),
             targets = c("cont3", "cont4", "count1", "count2", "bin1", "bin2", "nom1", "nom2")),
  nl  = list(drivers = c("x1", "x3"),
             targets = c("y", "x2", "x4", "x5", "c1", "c2")))

gen_e1 <- function(n, dgp = c("lin", "nl")) {
  dgp <- match.arg(dgp)
  if (dgp == "lin") {
    rho <- 0.6; p <- 10L
    Z <- sqrt(rho) * stats::rnorm(n) + sqrt(1 - rho) * matrix(stats::rnorm(n * p), n, p)
    quart <- function(z) cut(z, stats::qnorm(c(0, 0.25, 0.5, 0.75, 1)),
                             labels = paste0("L", 1:4), include.lowest = TRUE)
    bin <- function(z, q) factor(as.integer(z > stats::qnorm(q)), levels = c(0, 1))
    return(data.frame(
      cont1 = Z[, 1], cont2 = 10 + 2 * Z[, 2], cont3 = -5 + 5 * Z[, 3], cont4 = 50 + 10 * Z[, 4],
      count1 = as.integer(stats::qpois(stats::pnorm(Z[, 5]), 3)),
      count2 = as.integer(stats::qpois(stats::pnorm(Z[, 6]), 6)),
      bin1 = bin(Z[, 7], 0.40), bin2 = bin(Z[, 8], 0.55),
      nom1 = quart(Z[, 9]), nom2 = quart(Z[, 10])))
  }
  x1 <- stats::rnorm(n); x2 <- 0.3 * x1 + sqrt(0.91) * stats::rnorm(n)
  x3 <- stats::runif(n, -2, 2)
  x4 <- sin(1.5 * x1) + 0.5 * x2^2 + stats::rnorm(n, sd = 0.3)
  x5 <- x1 * x2 + 0.5 * x3 + stats::rnorm(n, sd = 0.5)
  c1 <- factor(ifelse(stats::runif(n) < stats::plogis(1.5 * x1 * x3 - 0.5 * x2), "b", "a"),
               levels = c("a", "b"))
  e  <- cbind(0, x1 + 0.5 * x3^2 - 1, -x2 + x1 * x3)
  pr <- exp(e) / rowSums(exp(e)); u <- stats::runif(n)
  c2 <- factor(c("k1", "k2", "k3")[1L + (u > pr[, 1]) + (u > pr[, 1] + pr[, 2])],
               levels = c("k1", "k2", "k3"))
  y  <- 1 + x1 + 0.5 * x4 + 0.8 * x5 + 0.7 * (c1 == "b") - 0.5 * (c2 == "k3") +
        0.5 * x1 * (c1 == "b") + stats::rnorm(n, sd = 0.5)
  data.frame(y, x1, x2, x3, x4, x5, c1, c2)
}

## Deletion at `rate` per target column (expected, calibrated on the sample).
##   mcar  every cell with probability `rate`
##   mar   logistic in a standardised complete driver, slope 1; the two drivers
##         alternate over the targets and the sign flips every two targets
##   mnar  self-masking: logistic in the column's own standardised value (for
##         factors the level code), slope 1, so large values / late levels are
##         missing more often
ampute_e1 <- function(d, dgp, mech = c("mcar", "mar", "mnar"), rate = 0.30) {
  mech <- match.arg(mech); ro <- E1_ROLES[[dgp]]; n <- nrow(d); d0 <- d
  std <- function(v) as.numeric(scale(as.numeric(v)))
  for (i in seq_along(ro$targets)) {
    v <- ro$targets[i]
    p <- if (mech == "mcar") rep(rate, n) else {
      s <- if (mech == "mar")
        std(d0[[ro$drivers[(i - 1L) %% 2L + 1L]]]) * c(1, 1, -1, -1)[(i - 1L) %% 4L + 1L]
      else std(d0[[v]])
      a <- stats::uniroot(function(a) mean(stats::plogis(a + s)) - rate, c(-12, 12))$root
      stats::plogis(a + s)
    }
    d[[v]][stats::runif(n) < p] <- NA
  }
  d
}

## E3 metrics of one completed frame, long format (column, metric, value).
## On the deleted cells of every target column:
##   numeric  nrmse  RMSE / sd of the true column
##            wass   1-Wasserstein distance between imputed and true values / sd
##            ks     Kolmogorov-Smirnov distance between the two
##   factor   pfc    proportion falsely classified
##            tv     total-variation distance between the level distributions
## On the whole frame: cor_mae, the mean absolute difference between the
## correlation matrices (dummy-coded factors) of the completed and the full data.
.e1_one <- function(full, imp, mask, cor = TRUE) {
  cols <- names(full)[colSums(mask) > 0]
  per <- do.call(rbind, lapply(cols, function(v) {
    mi <- mask[, v]; tv <- full[[v]][mi]; iv <- imp[[v]][mi]
    if (is.factor(tv)) {
      lv <- levels(full[[v]])
      pt <- tabulate(match(as.character(tv), lv), length(lv)) / length(tv)
      pi <- tabulate(match(as.character(iv), lv), length(lv)) / length(iv)
      data.frame(column = v, metric = c("pfc", "tv"),
                 value = c(mean(as.character(tv) != as.character(iv)), 0.5 * sum(abs(pt - pi))))
    } else {
      tv <- as.numeric(tv); iv <- as.numeric(iv); s <- stats::sd(as.numeric(full[[v]]), na.rm = TRUE)
      g <- sort(unique(c(tv, iv)))
      data.frame(column = v, metric = c("nrmse", "wass", "ks"),
                 value = c(sqrt(mean((tv - iv)^2)) / s, mean(abs(sort(tv) - sort(iv))) / s,
                           max(abs(stats::ecdf(tv)(g) - stats::ecdf(iv)(g)))))
    }
  }))
  if (!cor) return(per)                      # real data with genuine NAs (E11): no reference
  mm <- function(d) stats::model.matrix(~ ., data = d)[, -1, drop = FALSE]
  cf <- suppressWarnings(stats::cor(mm(full))); ci <- suppressWarnings(stats::cor(mm(imp)))
  ut <- upper.tri(cf)
  rbind(per, data.frame(column = "_all", metric = "cor_mae",
                        value = mean(abs(cf[ut] - ci[ut]), na.rm = TRUE)))
}

## Mean of every metric over the completed frames of one method (m frames for
## the MI methods, one for point and single imputation).
e1_metrics <- function(full, imps, mask, cor = TRUE) {
  l <- lapply(imps, function(d) .e1_one(full, d, mask, cor))
  out <- l[[1]]
  out$value <- rowMeans(do.call(cbind, lapply(l, `[[`, "value")))
  out
}
