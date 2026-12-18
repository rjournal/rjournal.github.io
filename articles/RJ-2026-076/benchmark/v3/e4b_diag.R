## ---------------------------------------------------------------------------
## Evaluation v3, E4b diagnostic: why do deepImp's PMM draws attenuate the
## x1:x3 interaction (s2000 bias -0.24, coverage 0.18) while point mode
## recovers it (-0.05)? Added 2026-11-20 (README § E4b-diag).
##
## Draw mode differs from point mode in three ways: (i) bootstrap fits,
## (ii) no warm starts across sweeps (every fit starts from the GLM offset with
## a zero MLP correction, which stops after a few epochs; a warm fit would get
## patience 10 %/% 4 = 2), (iii) the predictors of every fit carry the draws of
## the previous column fits. Arms (all
## draw = "pmm", m = 10, same data and seeds as E4b cell s2000):
##   pmm_noboot       bootstrap = FALSE                         -> (i)
##   pmm_warm         warm_start = TRUE                         -> (ii)
##   pmm_noboot_warm  both                                      -> (i) + (ii)
##   pmm_patience     patience = 50 (fresh fits train longer)       -> (ii)
##   pmm_twostage     per replicate: point chain (defaults), then ONE pmm sweep
##                    on bootstrap fits whose predictors are the point
##                    imputations (draws written to a copy)     -> (iii)
## Baseline rows (deepimp_pmm, deepimp_point_pooled, mice_cart) come from
## e4b_results.rds for the same reps; they are not rerun.
## Extra columns per row: y_best_epoch / y_epochs = mean best / total epochs of
## the fits of y (does the MLP correction train at all?).
##
##   Rscript e4b_diag.R run <k> <K> | summary
## Env: E4BD_REPS (16), E4BD_ARMS, E4BD_M (10).
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "e4_design.R"))
source(file.path(V3_DIR, "e4b_design.R"))

STUDY <- "e4b_diag"
M <- as.integer(Sys.getenv("E4BD_M", "10"))
REPS <- as.integer(Sys.getenv("E4BD_REPS", "16"))
N <- 2000L; CELL_NO <- 4L   # E4b cell s2000: same seeds as there
ARMS <- c("pmm_noboot", "pmm_warm", "pmm_noboot_warm", "pmm_patience", "pmm_twostage")
sel <- Sys.getenv("E4BD_ARMS", "")
if (nzchar(sel)) ARMS <- intersect(ARMS, strsplit(sel, ",")[[1]])

## One task = (rep, arm); the long arms first in every rep for balance.
tasks <- expand.grid(rep = seq_len(REPS), arm_no = seq_along(ARMS))
tasks$arm <- ARMS[tasks$arm_no]
tasks <- tasks[order(tasks$rep, tasks$arm_no), ]
tasks$id <- tasks$arm_no * 10000L + tasks$rep

.y_epochs <- function(h) {
  if (is.null(h) || !nrow(h)) return(c(NA_real_, NA_real_))
  h <- h[h$variable == "y", ]
  c(mean(h$best_epoch, na.rm = TRUE), mean(h$epochs, na.rm = TRUE))
}

diag_pmm <- function(x, seed, bootstrap, warm, patience = 10L) {
  imp <- deepImp::impNNet(x, m = M, draw = "pmm", bootstrap = bootstrap, seed = seed,
                          control = deepImp::deepimp_control(warm_start = warm,
                                                             patience = patience),
                          verbose = FALSE)
  list(imps = lapply(getImputed(imp, m = "all"), coerce_like, template = x),
       ep = .y_epochs(imp$info$history))
}

## Point chain, then one pmm sweep conditional on the point imputations.
diag_twostage <- function(x, seed) {
  types <- deepImp::guessType(x)$type
  na_mask <- is.na(x); cols <- which(colSums(na_mask) > 0)
  backend <- deepImp:::.backend("torch")
  arch <- deepImp::deepimp_arch()
  ctrl <- deepImp::deepimp_control(warm_start = FALSE)
  eps <- numeric(0)
  imps <- lapply(seq_len(M), function(i) {
    s <- seed + i - 1L
    pt <- deepImp::impNNet(x, m = 1L, draw = "none", seed = s, verbose = FALSE)
    filled <- coerce_like(getImputed(pt, m = 1L), x)
    set.seed(s + 5000L); torch::torch_manual_seed(s + 5000L)
    out <- filled
    for (j in cols) {
      vals <- deepImp:::.impute_column(j, filled, na_mask, types, arch, backend, ctrl,
                                       normalize = TRUE, validation_split = 0.2,
                                       draw = "pmm", bootstrap = TRUE, pmm_k = 5L)
      h <- attr(vals, "deepimp")$history; attr(vals, "deepimp") <- NULL
      if (names(x)[j] == "y" && !is.null(h$best_epoch))
        eps <<- rbind(eps, c(h$best_epoch, h$epochs))
      out[[j]] <- deepImp:::.write_back(out[[j]], na_mask[, j], vals)
    }
    out
  })
  list(imps = imps, ep = if (length(eps)) colMeans(matrix(eps, ncol = 2)) else c(NA, NA))
}

run_task <- function(t) {
  set.seed(CELL_NO * 100000L + t$rep)            # as e4b_strong.R
  full <- gen_e4b(N); x <- ampute_e4(full)
  r <- v3_timed(switch(t$arm,
    pmm_noboot      = diag_pmm(x, t$rep, bootstrap = FALSE, warm = FALSE),
    pmm_warm        = diag_pmm(x, t$rep, bootstrap = TRUE,  warm = TRUE),
    pmm_noboot_warm = diag_pmm(x, t$rep, bootstrap = FALSE, warm = TRUE),
    pmm_patience    = diag_pmm(x, t$rep, bootstrap = TRUE,  warm = FALSE, patience = 50L),
    pmm_twostage    = diag_twostage(x, t$rep)))
  ci <- if (is.na(r$error)) e4_ci_pool(r$value$imps, fits = e4b_fits, pick = .e4b_pick)
        else data.frame(term = E4B_TERMS, estimate = NA, lower = NA, upper = NA,
                        b = NA, ubar = NA, fmi = NA)
  ep <- if (is.na(r$error)) r$value$ep else c(NA, NA)
  data.frame(cell = "s2000", rep = t$rep, arm = t$arm, ci, seconds = r$seconds,
             y_best_epoch = ep[1], y_epochs = ep[2], error = r$error, row.names = NULL)
}

summarise_diag <- function(raw, truth) {
  base <- readRDS(file.path(V3_DIR, "e4b_results.rds"))$raw
  base <- base[base$cell == "s2000" & base$rep %in% unique(raw$rep) &
               base$arm %in% c("deepimp_pmm", "deepimp_point_pooled", "mice_cart"), ]
  keep <- c("cell", "rep", "arm", "term", "estimate", "lower", "upper", "fmi", "seconds")
  all <- rbind(base[, keep], raw[, keep])
  all$truth <- truth[all$term]
  all$covered <- all$lower <= all$truth & all$truth <= all$upper
  ok <- !is.na(all$estimate)
  sp <- split(all[ok, ], list(all$arm[ok], all$term[ok]), drop = TRUE)
  s <- do.call(rbind, lapply(sp, function(d) {
    cv <- mean(d$covered)
    data.frame(arm = d$arm[1], term = d$term[1], reps = nrow(d),
               bias = mean(d$estimate - d$truth),
               bias_mcse = stats::sd(d$estimate - d$truth) / sqrt(nrow(d)),
               coverage = cv, width = mean(d$upper - d$lower), fmi = mean(d$fmi),
               minutes = mean(d$seconds) / 60)
  }))
  ord <- c("deepimp_point_pooled", "deepimp_pmm", ARMS, "mice_cart")
  s <- s[order(match(s$term, E4B_TERMS), match(s$arm, ord)), ]
  ep <- aggregate(cbind(y_best_epoch, y_epochs) ~ arm, data = raw[raw$term == E4B_TERMS[1], ],
                  FUN = mean)
  list(summary = s, epochs = ep,
       failures = raw[raw$term == E4B_TERMS[1] & !is.na(raw$error), c("rep", "arm", "error")])
}

if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard()
  invisible(e4b_truth())
  v3_run_shard(STUDY, tasks, run_task, k, K)
} else {
  col <- v3_collect(STUDY)
  sm <- summarise_diag(col$rows, e4b_truth())
  saveRDS(list(summary = sm$summary, epochs = sm$epochs, failures = sm$failures,
               raw = col$rows, packages = col$packages, core_hours = col$hours,
               date = Sys.time()),
          file.path(V3_DIR, "e4b_diag_results.rds"))
  cat(sprintf("E4b-diag: %d task files, %.1f core-hours\n", col$n_tasks, col$hours))
  print(sm$summary, row.names = FALSE, digits = 3)
  cat("\nEpochs of the y fits (mean best / total):\n"); print(sm$epochs, row.names = FALSE)
  if (nrow(sm$failures)) { cat("\nFailures:\n"); print(sm$failures, row.names = FALSE) }
}
