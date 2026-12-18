## Mixed-type data generator for the deepImp benchmark.
##
## Port of the 2020 study's `Mod_Data_Fun` (dev-materials/roberto/ModDataFun.R),
## modernised and simplified. A Gaussian copula (copula::normalCopula) couples
## the columns with a common pairwise correlation `sigma`; continuous and count
## margins are drawn directly, and binary/categorical columns are obtained by
## thresholding a latent normal so they remain correlated with the rest. This
## yields mixed-type data with genuine inter-column dependence for the imputers
## to exploit. Returns a data.frame with typed columns (numeric / integer /
## factor) so guessType() classifies them as numeric / count / binary / nominal.

suppressMessages({
  library(copula)
  library(mvtnorm)
})

gen_mixed <- function(n = 200, sigma = 0.6,
                      continuous = 4L, count = 2L, binary = 2L, nominal = 2L,
                      n_levels = 4L, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  p <- continuous + count + binary + nominal
  if (p < 2L) stop("need at least 2 columns")

  # Latent Gaussian-copula matrix: all margins standard normal, exchangeable rho.
  cop <- copula::normalCopula(param = sigma, dim = p, dispstr = "ex")
  mvd <- copula::mvdc(cop, margins = rep("norm", p),
                      paramMargins = rep(list(list(mean = 0, sd = 1)), p))
  Z <- copula::rMvdc(n, mvd)                       # n x p latent normals

  df <- data.frame(row.names = seq_len(n))
  j <- 1L

  # Continuous: shift/scale the latent normal to varied location/scale.
  for (k in seq_len(continuous)) {
    mu <- sample(-50:50, 1); sdv <- sample(1:10, 1)
    df[[paste0("cont", k)]] <- Z[, j] * sdv + mu
    j <- j + 1L
  }
  # Count: map latent normal through its CDF to a Poisson quantile (keeps
  # dependence), lambda varied per column.
  for (k in seq_len(count)) {
    lambda <- sample(2:8, 1)
    df[[paste0("count", k)]] <- as.integer(qpois(pnorm(Z[, j]), lambda))
    j <- j + 1L
  }
  # Binary (0/1): threshold the latent normal at a varied cut so classes are
  # imbalanced but both present.
  for (k in seq_len(binary)) {
    cut <- qnorm(runif(1, 0.3, 0.6))
    df[[paste0("bin", k)]] <- factor(as.integer(Z[, j] > cut), levels = c(0, 1))
    j <- j + 1L
  }
  # Nominal: cut the latent normal at evenly spaced quantiles into n_levels.
  for (k in seq_len(nominal)) {
    qs <- qnorm(seq(0, 1, length.out = n_levels + 1L))
    lev <- cut(Z[, j], breaks = qs, labels = paste0("L", seq_len(n_levels)),
               include.lowest = TRUE)
    df[[paste0("nom", k)]] <- factor(lev)
    j <- j + 1L
  }
  df
}

## Introduce missingness. mechanism = "MCAR": each cell missing w.p. `rate`.
## "MAR": missingness probability of every target column depends on the first
## fully observed continuous column (cont1), via a logistic in its rank, so the
## overall expected missing fraction is approximately `rate`. cont1 is never
## made missing (it is the MAR driver and must stay observed).
add_missing <- function(df, rate = 0.2, mechanism = c("MCAR", "MAR"), seed = NULL) {
  mechanism <- match.arg(mechanism)
  if (!is.null(seed)) set.seed(seed)
  n <- nrow(df); p <- ncol(df)
  out <- df
  if (mechanism == "MCAR") {
    for (j in seq_len(p)) {
      miss <- runif(n) < rate
      out[miss, j] <- NA
    }
  } else {
    driver <- df[["cont1"]]
    r <- rank(driver) / n                          # in (0,1]
    # logistic centred so mean(prob) ~ rate
    lin <- 4 * (r - 0.5)
    prob <- plogis(lin)
    prob <- prob * (rate / mean(prob))             # rescale to target rate
    prob <- pmin(prob, 0.95)
    for (j in seq_len(p)) {
      if (names(df)[j] == "cont1") next            # keep the MAR driver observed
      miss <- runif(n) < prob
      out[miss, j] <- NA
    }
  }
  out
}
