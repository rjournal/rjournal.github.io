## ---------------------------------------------------------------------------
## Evaluation v3, E6 addition: deepImp 1.2.0 against 1.1.0 on the six grid
## points of the round-2 scaling study (../case_scaling.R; same data, same
## Mac, one process). The 1.1.0 timings are those stored in
## ../case_scaling_results.rds (small architecture, 50 epochs, as benchmarked
## in round 2); 1.2.0 runs at its defaults in point mode.
##   Rscript e6_old_new.R [threads]     (Mac; needs the copula package)
## ---------------------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "methods.R"))
source(file.path(BENCH_DIR, "mixed_data_gen.R")); source(file.path(BENCH_DIR, "mixed_metrics.R"))
suppressMessages(library(deepImp))
nt <- if (length(args)) as.integer(args[1]) else 1L
torch::torch_set_num_threads(nt)
old <- readRDS(file.path(BENCH_DIR, "case_scaling_results.rds")); old <- old[old$method == "deepImp", ]
cfg_for_p <- function(p) list(continuous = max(1L, round(0.4 * p)), count = round(0.2 * p),
                              binary = round(0.2 * p),
                              nominal = p - max(1L, round(0.4 * p)) - 2L * round(0.2 * p))
grid <- rbind(data.frame(axis = "n", n = c(300L, 1000L, 3000L), p = 15L),
              data.frame(axis = "p", n = 1000L, p = c(10L, 25L, 50L)))
out <- do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
  g <- grid[i, ]; cfg <- cfg_for_p(g$p)
  truth <- gen_mixed(n = g$n, sigma = 0.6, continuous = cfg$continuous, count = cfg$count,
                     binary = cfg$binary, nominal = cfg$nominal, seed = 1L)
  x <- add_missing(truth, rate = 0.20, mechanism = "MCAR", seed = 2L)
  r <- v3_timed(impute_deepimp_point(x, 1L, 1L)[[1]])
  e <- if (is.na(r$error)) mixed_errors(truth, r$value, is.na(x)) else c(nrmse = NA, pfc = NA)
  data.frame(g, threads = nt, seconds_1.2.0 = r$seconds,
             seconds_1.1.0 = old$seconds[old$axis == g$axis & old$n == g$n & old$p == ncol(truth)],
             nrmse = e[["nrmse"]], pfc = e[["pfc"]], error = r$error)
}))
out$speedup <- out$seconds_1.1.0 / out$seconds_1.2.0
saveRDS(list(rows = out, session = v3_session()),
        file.path(v3_out_dir("e6_old_new"), sprintf("old_new_%02d.rds", nt)))
print(out, row.names = FALSE, digits = 3)
