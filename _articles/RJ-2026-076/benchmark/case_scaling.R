## ---------------------------------------------------------------------------
## Section 6.3: runtime / scaling exhibit. Wall-clock of deepImp (torch CPU) vs
## missForest vs mice PMM as n grows (fixed p) and as p grows (fixed n), on the
## Section-7 mixed-type DGP. ONE seeded timing run per grid point (single-run
## wall clock). epochs held fixed at 50 for the timing comparison (a constant
## multiplier -- the scaling SHAPE is what the exhibit shows). Default grid
## ~1 h; append 10000L to n_grid for the optional overnight extension.
## Output: case_scaling_results.rds (axis/n/p/method/seconds). Idempotent +
## resumable: checkpoints after every grid point and skips completed ones.
##   PYTORCH_ENABLE_MPS_FALLBACK=1 Rscript case_scaling.R
## ---------------------------------------------------------------------------

here <- "benchmark"
source(file.path(here, "mixed_data_gen.R"))
source(file.path(here, "mixed_competitors.R"))
out_file <- file.path(here, "case_scaling_results.rds")
EPOCHS <- 50L

## p -> a 40/20/20/20 continuous/count/binary/nominal split
cfg_for_p <- function(p) list(continuous = max(1L, round(0.4 * p)),
                              count = round(0.2 * p), binary = round(0.2 * p),
                              nominal = p - max(1L, round(0.4 * p)) -
                                        2L * round(0.2 * p))
time_point <- function(n, p, seed = 1L) {
  cfg <- cfg_for_p(p)
  truth <- gen_mixed(n = n, sigma = 0.6, continuous = cfg$continuous,
                     count = cfg$count, binary = cfg$binary,
                     nominal = cfg$nominal, seed = seed)
  x <- add_missing(truth, rate = 0.20, mechanism = "MCAR", seed = seed + 1L)
  ms <- list(deepImp    = function() fill_deepImp(x, truth, epochs = EPOCHS),
             missForest = function() fill_missforest(x, truth),
             mice       = function() fill_mice(x, truth))
  do.call(rbind, lapply(names(ms), function(mn) {
    s <- tryCatch(system.time(ms[[mn]]())["elapsed"], error = function(e) NA)
    data.frame(n = n, p = ncol(truth), method = mn, seconds = as.numeric(s))
  }))
}

## grid points as an explicit list so each can be checkpointed + skipped
grid <- c(lapply(c(300L, 1000L, 3000L), function(n) list(axis = "n", n = n, p = 15L)),
          lapply(c(10L, 25L, 50L),       function(p) list(axis = "p", n = 1000L, p = p)))
gkey <- function(g) sprintf("%s:n%d:p%d", g$axis, g$n, g$p)

acc <- if (file.exists(out_file)) readRDS(out_file) else NULL
done <- if (!is.null(acc)) unique(acc$gkey) else character(0)
t0 <- Sys.time()
for (g in grid) {
  k <- gkey(g)
  if (k %in% done) { cat("point", k, "already done, skip\n"); next }
  r <- cbind(axis = g$axis, gkey = k, time_point(g$n, g$p))
  acc <- rbind(acc, r)
  saveRDS(acc, out_file)                            # checkpoint
  cat(sprintf("point %s done (%.1f min)\n", k, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
saveRDS(acc, out_file)
cat("\n=== wall-clock seconds by grid point ===\n"); print(acc, row.names = FALSE)
cat("\nSaved:", out_file, "\n")
