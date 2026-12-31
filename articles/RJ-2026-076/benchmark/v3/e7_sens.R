## ---------------------------------------------------------------------------
## Evaluation v3, E7: sensitivity of deepImp's point mode, one setting at a time
## around the 1.2.0 defaults (R3.6; README § E7).
## Data: the E1 cells lin_mar30_n500 and nl_mar30_n500 (same data and deletion
## as E1, reps 1..R) and mice::boys with 10 % of the observed cells masked (as
## E11). Every variant imputes the same frames with the same seed.
## Variants: architecture (width / depth, dropout, batch norm, GLM offset),
## optimisation (learning rate, schedule, weight decay, batch size, patience,
## warm starts), starting values, and the number of sweeps (1..10 with the
## stopping rule switched off; sweep 0 = the kNN starting values).
## Output per variant: NRMSE, PFC, seconds, sweeps run, median epochs per fit.
##
##   Rscript e7_sens.R run <k> <K> | summary
## Env: E7_REPS (10), E7_STUDY ("e7"), E7_VARIANTS (comma list).
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "methods.R"))
source(file.path(V3_DIR, "e1_design.R"))

STUDY <- Sys.getenv("E7_STUDY", "e7")
REPS  <- as.integer(Sys.getenv("E7_REPS", "10"))
arch <- function(...) list(arch = as.call(c(quote(deepImp::deepimp_arch), list(...))))
ctrl <- function(...) list(control = as.call(c(quote(deepImp::deepimp_control), list(...))))
VARIANTS <- list(
  default        = list(),
  hidden_64_32   = list(arch = quote(deepImp::deepimp_arch_small())),
  hidden_64      = arch(hidden = 64),
  hidden_512_256_128 = arch(hidden = c(512, 256, 128)),
  dropout_0      = arch(dropout = 0),
  dropout_0.3    = arch(dropout = 0.3),
  batchnorm_off  = arch(batchnorm = FALSE),
  glm_offset_off = arch(glm_offset = FALSE),
  lr_0.0001      = arch(learning_rate = 1e-4),
  lr_0.01        = arch(learning_rate = 1e-2),
  weight_decay_0.0001 = arch(weight_decay = 1e-4),
  weight_decay_0.01 = arch(weight_decay = 1e-2),
  lr_plateau     = ctrl(lr_schedule = "plateau"),
  warm_start_off = ctrl(warm_start = FALSE),
  batch_32       = list(batch_size = 32L),
  batch_128      = list(batch_size = 128L),
  patience_3     = list(patience = 3L),
  patience_25    = list(patience = 25L),
  init_mean      = list(initialize = "mean"),
  init_hotdeck   = list(initialize = "hotdeck"),
  sweeps_1       = list(iterations = 1L, eps = 1e-12),
  sweeps_2       = list(iterations = 2L, eps = 1e-12),
  sweeps_3       = list(iterations = 3L, eps = 1e-12),
  sweeps_5       = list(iterations = 5L, eps = 1e-12),
  sweeps_10      = list(iterations = 10L, eps = 1e-12))
sel <- Sys.getenv("E7_VARIANTS", "")
if (nzchar(sel)) VARIANTS <- VARIANTS[intersect(names(VARIANTS), strsplit(sel, ",")[[1]])]

E1 <- expand.grid(rate = c(10L, 30L), mech = c("mcar", "mar", "mnar"), dgp = c("lin", "nl"),
                  n = c(500L, 2000L), stringsAsFactors = FALSE)
E1$cell <- sprintf("%s_%s%d_n%d", E1$dgp, E1$mech, E1$rate, E1$n); E1$e1_no <- seq_len(nrow(E1))
CELLS <- data.frame(cell = c("lin_mar30_n500", "nl_mar30_n500", "boys"), dgp = c("lin", "nl", NA))
CELLS$e1_no <- E1$e1_no[match(CELLS$cell, E1$cell)]; CELLS$cell_no <- 1:3
tasks <- merge(CELLS, data.frame(rep = seq_len(REPS)))
tasks <- tasks[order(tasks$rep, tasks$cell_no), ]; tasks$id <- tasks$cell_no * 1000L + tasks$rep

get_task_data <- function(t) {
  if (t$cell == "boys") {
    truth <- as.data.frame(mice::boys)
    for (v in names(truth)) if (is.ordered(truth[[v]]))
      truth[[v]] <- factor(as.character(truth[[v]]), levels = levels(truth[[v]]))
    set.seed(100L + t$rep)                                   # = E11 boys
    obs <- which(!is.na(as.matrix(truth)))
    mask <- matrix(FALSE, nrow(truth), ncol(truth), dimnames = list(NULL, names(truth)))
    mask[sample(obs, floor(0.10 * length(obs)))] <- TRUE
    x <- truth; x[mask] <- NA
    return(list(full = truth, x = x, mask = mask))
  }
  set.seed(match(t$dgp, c("lin", "nl")) * 1000000L + 500L * 100L + t$rep)   # = E1
  full <- gen_e1(500L, t$dgp)
  set.seed(5000000L + t$e1_no * 10000L + t$rep)
  x <- ampute_e1(full, t$dgp, "mar", 0.30)
  list(full = full, x = x, mask = is.na(x))
}

run_task <- function(t) {
  d <- get_task_data(t)
  err <- function(imp) { met <- e1_metrics(d$full, list(imp), d$mask, cor = FALSE)
    tapply(met$value, met$metric, mean)[c("nrmse", "pfc")] }
  one <- function(variant, value, secs, error, sweeps = NA, epochs = NA, best = NA) {
    e <- if (is.null(value)) c(nrmse = NA_real_, pfc = NA_real_) else err(value)
    data.frame(cell = t$cell, rep = t$rep, variant = variant, nrmse = e[["nrmse"]],
               pfc = e[["pfc"]], seconds = secs, sweeps = sweeps, epochs = epochs,
               best_epoch = best, error = error, row.names = NULL)
  }
  r0 <- v3_timed(impute_knn(d$x, 1L, 1L)[[1]])               # sweep 0 = the starting values
  out <- list(one("sweeps_0", r0$value, r0$seconds, r0$error))
  for (v in names(VARIANTS)) {
    r <- v3_timed(do.call(deepImp::impNNet, c(list(d$x, m = 1L, draw = "none", seed = t$rep,
                                                   verbose = FALSE), lapply(VARIANTS[[v]], eval))))
    out[[v]] <- if (!is.na(r$error)) one(v, NULL, r$seconds, r$error) else {
      h <- r$value$info$history
      one(v, coerce_like(getImputed(r$value), d$x), r$seconds, NA_character_,
          sweeps = max(h$sweep), epochs = stats::median(h$epochs), best = stats::median(h$best_epoch))
    }
  }
  do.call(rbind, out)
}

if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard()
  v3_run_shard(STUDY, tasks, run_task, k, K)
} else {
  col <- v3_collect(STUDY); raw <- col$rows; ok <- raw[is.na(raw$error), ]
  base <- ok[ok$variant == "default", c("cell", "rep", "nrmse", "pfc", "seconds")]
  names(base)[3:5] <- c("nrmse0", "pfc0", "seconds0")
  d <- merge(ok, base)
  se <- function(v) stats::sd(v) / sqrt(length(v))
  s <- do.call(rbind, lapply(split(d, list(d$cell, d$variant), drop = TRUE), function(g)
    data.frame(cell = g$cell[1], variant = g$variant[1], reps = nrow(g), nrmse = mean(g$nrmse),
               d_nrmse = mean(g$nrmse - g$nrmse0), d_nrmse_se = se(g$nrmse - g$nrmse0),
               pfc = mean(g$pfc), d_pfc = mean(g$pfc - g$pfc0), d_pfc_se = se(g$pfc - g$pfc0),
               seconds = mean(g$seconds), time_ratio = mean(g$seconds) / mean(g$seconds0),
               sweeps = mean(g$sweeps), epochs = mean(g$epochs))))
  s <- s[order(match(s$cell, CELLS$cell), match(s$variant, c("sweeps_0", names(VARIANTS)))), ]
  saveRDS(list(summary = s, raw = raw, failures = raw[!is.na(raw$error), ],
               packages = col$packages, core_hours = col$hours, date = Sys.time()),
          file.path(V3_DIR, paste0(STUDY, "_results.rds")))
  cat(sprintf("E7 (%s): %d task files, %.1f core-hours\n", STUDY, col$n_tasks, col$hours))
  print(s, row.names = FALSE, digits = 3)
  if (any(!is.na(raw$error))) { cat("\nFailures:\n"); print(unique(raw[!is.na(raw$error), c("cell", "variant", "error")]), row.names = FALSE) }
}
