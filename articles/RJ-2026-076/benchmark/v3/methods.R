## ---------------------------------------------------------------------------
## Evaluation v3, E0/E2: imputation methods behind one interface.
##
##   impute_<method>(x, m, seed) -> list of completed data.frames
##
## x is the incomplete frame (numeric / integer / factor columns), m the number
## of completed frames to return, seed an integer. Every output is coerced to
## the column types of x. `METHODS` lists each method with its kind:
##   "mi"     proper multiple imputation (Rubin pooling is meant for it)
##   "point"  m point-mode replicates (pooled naively in E4, the R3.2 question)
##   "single" one completed frame (naive complete-data CIs)
## Settings are package defaults (decision D4); deviations are noted per method.
## deepImp runs with its 1.2.0 defaults: deepimp_arch(), GLM offset, batch
## "auto", patience 10, 3 sweeps in point mode with warm starts, 5 fixed sweeps
## in draw mode with a bootstrap per replicate.
## ---------------------------------------------------------------------------

.noms <- function(x) names(x)[vapply(x, is.factor, logical(1))]

impute_deepimp_point <- function(x, m, seed) {
  imp <- deepImp::impNNet(x, m = m, draw = "none", seed = seed, verbose = FALSE)
  lapply(getImputed(imp, m = "all"), coerce_like, template = x)
}
impute_deepimp_pmm <- function(x, m, seed) {
  imp <- deepImp::impNNet(x, m = m, draw = "pmm", seed = seed, verbose = FALSE)
  lapply(getImputed(imp, m = "all"), coerce_like, template = x)
}
impute_deepimp_normal <- function(x, m, seed) {
  imp <- deepImp::impNNet(x, m = m, draw = "normal", seed = seed, verbose = FALSE)
  lapply(getImputed(imp, m = "all"), coerce_like, template = x)
}

## mice defaults: pmm / logreg / polyreg by column type; maxit 10 (mice's
## default of 5 is often too short; 10 is the common recommendation).
impute_mice <- function(x, m, seed) {
  mi <- mice::mice(x, m = m, maxit = 10L, seed = seed, printFlag = FALSE)
  lapply(seq_len(m), function(i) coerce_like(mice::complete(mi, i), x))
}

## mice with random forests / CART as the conditional models (tree-based
## nonlinear FCS); otherwise as impute_mice. The fair competitor where the
## imputation models must carry interactions and curvature (E4b).
impute_mice_rf <- function(x, m, seed) {
  mi <- mice::mice(x, m = m, maxit = 10L, method = "rf", seed = seed, printFlag = FALSE)
  lapply(seq_len(m), function(i) coerce_like(mice::complete(mi, i), x))
}
impute_mice_cart <- function(x, m, seed) {
  mi <- mice::mice(x, m = m, maxit = 10L, method = "cart", seed = seed, printFlag = FALSE)
  lapply(seq_len(m), function(i) coerce_like(mice::complete(mi, i), x))
}

## missRanger with PMM (k = 5): m runs with different seeds = its documented
## route to multiple imputation. num.trees 100 as in the missRanger MI vignette.
impute_missranger_pmm <- function(x, m, seed) {
  lapply(seq_len(m), function(i)
    coerce_like(missRanger::missRanger(x, pmm.k = 5L, num.trees = 100L,
                                       seed = seed * 100L + i, verbose = 0), x))
}

## missRanger at its defaults (no PMM, 500 trees): one completed frame, the
## tree-based point imputer of E1.
impute_missranger <- function(x, m, seed)
  list(coerce_like(missRanger::missRanger(x, seed = seed, verbose = 0), x))

## Amelia: joint normal EM with bootstrap draws; factors declared as nominal.
impute_amelia <- function(x, m, seed) {
  set.seed(seed)
  a <- Amelia::amelia(x, m = m, noms = .noms(x), p2s = 0L)
  if (is.null(a$imputations) || a$code != 1L) stop("Amelia: code ", a$code)
  lapply(a$imputations[seq_len(m)], coerce_like, template = x)
}

## rMIDAS2 0.2.0: m draws from one fitted denoising autoencoder. Numeric
## non-binary columns are z-scored on their observed cells first (the MIDAS2
## backend does not standardise and corrupts to 0; W0.2 smoke test) and
## back-transformed. Server: one per shard process, started by
## v3_midas2_start() on port 8700 + k.
impute_midas2 <- function(x, m, seed, ...) {
  venv <- path.expand(Sys.getenv("MIDAS2_VENV", "~/.virtualenvs/midas2_env"))
  num <- names(x)[vapply(x, function(v) is.numeric(v) &&
                           !all(v[!is.na(v)] %in% c(0, 1)), logical(1))]
  mu <- vapply(x[num], mean, numeric(1), na.rm = TRUE)
  s  <- vapply(x[num], stats::sd, numeric(1), na.rm = TRUE); s[!is.finite(s) | s == 0] <- 1
  xs <- x
  for (v in num) xs[[v]] <- (as.numeric(xs[[v]]) - mu[[v]]) / s[[v]]
  fit  <- rMIDAS2::midas_fit(xs, seed = seed, venv = venv, ...)
  imps <- rMIDAS2::midas_transform(fit, m = m, data = xs, venv = venv)
  lapply(imps, function(d) {
    for (v in num) d[[v]] <- d[[v]] * s[[v]] + mu[[v]]
    coerce_like(d, x)
  })
}

v3_midas2_start <- function(k) {
  venv <- path.expand(Sys.getenv("MIDAS2_VENV", "~/.virtualenvs/midas2_env"))
  off <- as.integer(Sys.getenv("MIDAS2_PORT_OFFSET", "0"))   # two launchers on one machine
  suppressMessages(rMIDAS2::start_server(venv = venv, port = 8700L + off + as.integer(k),
                                         max_wait = 240L))
}

impute_missforest <- function(x, m, seed) {
  set.seed(seed)
  list(coerce_like(missForest::missForest(x)$ximp, x))
}

impute_knn  <- function(x, m, seed) list(coerce_like(VIM::kNN(x, imp_var = FALSE), x))
impute_irmi <- function(x, m, seed) list(coerce_like(VIM::irmi(x, imp_var = FALSE), x))

## Equal-budget light tuning of the two neural methods (decision D4; E1x). Each
## gets a 2 x 2 grid (capacity x regularisation / training length). Selection: 10 %
## of the observed cells of the incomplete columns are masked once, every
## configuration imputes that frame, and the configuration with the lowest mean
## of the per-column NRMSE and PFC on the masked cells is refitted on x.
TUNE_GRID <- list(
  deepimp = list(list(), list(arch = quote(deepImp::deepimp_arch_small())),
                 list(arch = quote(deepImp::deepimp_arch(dropout = 0))),
                 list(arch = quote(deepImp::deepimp_arch_small(dropout = 0)))),
  midas2  = list(list(), list(dropout_prob = 0.2), list(epochs = 200L),
                 list(dropout_prob = 0.2, epochs = 200L)))
.tune_fit <- function(kind, x, m, seed, cfg) {
  if (kind == "midas2") return(do.call(impute_midas2, c(list(x, m, seed), cfg)))
  imp <- do.call(deepImp::impNNet, c(list(x, m = 1L, draw = "none", seed = seed, verbose = FALSE),
                                     lapply(cfg, eval)))
  list(coerce_like(getImputed(imp), x))
}
v3_tune <- function(kind, x, m, seed) {
  set.seed(seed + 77000L)
  xv <- x; inc <- names(x)[colSums(is.na(x)) > 0]; vm <- is.na(x) & FALSE
  for (v in inc) { o <- which(!is.na(x[[v]])); h <- sample(o, max(1L, round(0.1 * length(o))))
                   xv[[v]][h] <- NA; vm[h, v] <- TRUE }
  score <- vapply(TUNE_GRID[[kind]], function(cfg) {
    d <- tryCatch(.tune_fit(kind, xv, 1L, seed, cfg)[[1]], error = function(e) NULL)
    if (is.null(d)) return(Inf)
    mean(vapply(inc, function(v) { h <- vm[, v]
      if (is.factor(x[[v]])) mean(as.character(d[[v]][h]) != as.character(x[[v]][h]))
      else sqrt(mean((as.numeric(d[[v]][h]) - as.numeric(x[[v]][h]))^2)) /
           stats::sd(as.numeric(x[[v]]), na.rm = TRUE) }, 0))
  }, 0)
  best <- which.min(score)
  out <- .tune_fit(kind, x, m, seed, TUNE_GRID[[kind]][[best]])
  attr(out, "config") <- best
  out
}
impute_deepimp_tuned <- function(x, m, seed) v3_tune("deepimp", x, 1L, seed)
impute_midas2_tuned  <- function(x, m, seed) v3_tune("midas2", x, m, seed)

METHODS <- data.frame(
  method = c("deepimp_point", "deepimp_pmm", "deepimp_normal", "mice", "mice_rf", "mice_cart",
             "missranger_pmm", "amelia", "midas2", "missforest", "knn", "irmi", "missranger",
             "deepimp_tuned", "midas2_tuned"),
  kind   = c("point", "mi", "mi", "mi", "mi", "mi", "mi", "mi", "mi", "single", "single",
             "single", "single", "point", "mi"),
  stringsAsFactors = FALSE)

## Run one method with timing and error capture; returns list(imps, seconds, error).
v3_impute <- function(method, x, m, seed) {
  f <- get(paste0("impute_", method), mode = "function")
  v3_timed(f(x, m, seed))
}
