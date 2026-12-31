## ---------------------------------------------------------------------------
## Evaluation v3, E6: runtime and scaling with accuracy (R2.4, R3.5c; README
## § E6). Linear-latent mixed-type data as E1's `lin` DGP, generalised to p
## columns (40 % continuous, 20 % counts, 20 % binary, 20 % four-level nominal;
## exchangeable latent correlation 0.6), MCAR 20 % in every column.
##   n axis: n in {300, 1000, 3000, 10000} at p = 10
##   p axis: p in {10, 25, 50, 100} at n = 1000
## Methods: deepImp point (one frame) and draw mode PMM (m = 5), missRanger,
## missForest, mice (m = 5), rMIDAS2 (m = 5), VIM kNN; seconds and NRMSE / PFC.
##
##   Rscript e6_scaling.R run <k> <K> | summary
##   Rscript e6_scaling.R threads <T>      one process with T torch threads:
##       deepImp point on the n-axis data sets of rep 1 (run alone, not in shards)
## Env: E6_REPS (3), E6_M (5), E6_ARMS, E6_STUDY ("e6").
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "methods.R"))
source(file.path(V3_DIR, "e1_design.R"))

STUDY <- Sys.getenv("E6_STUDY", "e6")
M     <- as.integer(Sys.getenv("E6_M", "5"))
REPS  <- as.integer(Sys.getenv("E6_REPS", "3"))
ARMS  <- c("deepimp_point", "deepimp_pmm", "missranger", "missforest", "mice", "midas2", "knn")
sel <- Sys.getenv("E6_ARMS", "")
if (nzchar(sel)) ARMS <- intersect(ARMS, strsplit(sel, ",")[[1]])

GRID <- rbind(data.frame(axis = "n", n = c(300L, 1000L, 3000L, 10000L), p = 10L),
              data.frame(axis = "p", n = 1000L, p = c(25L, 50L, 100L)))
GRID$point <- seq_len(nrow(GRID)); GRID$cost <- GRID$n * GRID$p^2
tasks <- merge(GRID, data.frame(rep = seq_len(REPS)))
tasks <- tasks[order(tasks$cost, tasks$rep), ]          # light first: every shard ends on a heavy one
tasks$id <- tasks$point * 100L + tasks$rep

gen_e6 <- function(n, p) {
  k <- c(max(1L, round(0.4 * p)), round(0.2 * p), round(0.2 * p)); k <- c(k, p - sum(k))
  rho <- 0.6
  Z <- sqrt(rho) * stats::rnorm(n) + sqrt(1 - rho) * matrix(stats::rnorm(n * p), n, p)
  type <- rep(c("cont", "count", "bin", "nom"), k)
  d <- lapply(seq_len(p), function(j) switch(type[j],
    cont  = Z[, j],
    count = as.integer(stats::qpois(stats::pnorm(Z[, j]), 3 + (j %% 4))),
    bin   = factor(as.integer(Z[, j] > stats::qnorm(0.4 + 0.05 * (j %% 3))), levels = c(0, 1)),
    nom   = cut(Z[, j], stats::qnorm(c(0, 0.25, 0.5, 0.75, 1)), labels = paste0("L", 1:4),
                include.lowest = TRUE)))
  names(d) <- sprintf("%s%d", type, sequence(k))
  as.data.frame(d)
}
data_e6 <- function(n, p, rep) {
  set.seed(7000000L + n * 10L + p * 1000L + rep)
  full <- gen_e6(n, p); x <- full
  for (v in names(x)) x[[v]][stats::runif(n) < 0.20] <- NA
  list(full = full, x = x, mask = is.na(x))
}

run_task <- function(t) {
  d <- data_e6(t$n, t$p, t$rep)
  do.call(rbind, lapply(ARMS, function(a) {
    m <- if (METHODS$kind[METHODS$method == a] == "mi") M else 1L
    r <- v3_impute(a, d$x, m, t$rep)
    e <- c(nrmse = NA_real_, pfc = NA_real_)
    if (is.na(r$error)) {
      met <- e1_metrics(d$full, r$value, d$mask, cor = FALSE)
      e <- tapply(met$value, met$metric, mean)[c("nrmse", "pfc")]
    }
    data.frame(axis = t$axis, n = t$n, p = t$p, rep = t$rep, method = a, m = m,
               nrmse = e[["nrmse"]], pfc = e[["pfc"]], seconds = r$seconds, error = r$error,
               row.names = NULL)
  }))
}

if (mode == "threads") {
  nt <- as.integer(args[2])
  suppressMessages(library(deepImp)); torch::torch_set_num_threads(nt)
  out <- do.call(rbind, lapply(c(300L, 1000L, 3000L, 10000L), function(n) {
    d <- data_e6(n, 10L, 1L)
    r <- v3_timed(impute_deepimp_point(d$x, 1L, 1L))
    data.frame(threads = nt, n = n, p = 10L, seconds = r$seconds, error = r$error)
  }))
  saveRDS(list(rows = out, session = v3_session()),
          file.path(v3_out_dir(paste0(STUDY, "_threads")), sprintf("threads_%02d.rds", nt)))
  print(out)
} else if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard()
  if ("midas2" %in% ARMS) v3_midas2_start(k)
  v3_run_shard(STUDY, tasks, run_task, k, K)
  if ("midas2" %in% ARMS) try(rMIDAS2::stop_server(), silent = TRUE)
} else {
  col <- v3_collect(STUDY); raw <- col$rows
  ok <- raw[is.na(raw$error), ]
  s <- stats::aggregate(cbind(nrmse, seconds) ~ axis + n + p + method, ok, mean)
  s <- merge(s, stats::aggregate(pfc ~ axis + n + p + method, ok, mean))
  s <- s[order(s$axis, s$n, s$p, match(s$method, ARMS)), ]
  tf <- list.files(v3_out_dir(paste0(STUDY, "_threads")), "^threads_", full.names = TRUE)
  th <- if (length(tf)) do.call(rbind, lapply(tf, function(f) readRDS(f)$rows))
  saveRDS(list(summary = s, raw = raw, threads = th, failures = raw[!is.na(raw$error), ],
               packages = col$packages, core_hours = col$hours, date = Sys.time()),
          file.path(V3_DIR, paste0(STUDY, "_results.rds")))
  cat(sprintf("E6 (%s): %d task files, %.1f core-hours\n", STUDY, col$n_tasks, col$hours))
  print(s, row.names = FALSE, digits = 3)
  if (!is.null(th)) { cat("\nThreads (deepImp point, one process):\n"); print(th, row.names = FALSE) }
  if (any(!is.na(raw$error))) { cat("\nFailures:\n"); print(raw[!is.na(raw$error), c("n", "p", "rep", "method", "error")], row.names = FALSE) }
}
