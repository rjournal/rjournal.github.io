## ---------------------------------------------------------------------------
## Evaluation v3, E5: seed variability (R3.3; README § E5). On fixed data sets
## (the E1 cells lin_mar30_n500 and nl_mar30_n500, reps 1..D: same data and
## deletion as E1), deepImp point, missRanger and missForest are run with S
## different seeds each. The summary splits the variance of NRMSE and PFC into
## the part between data sets (data + deletion pattern) and the part between
## seeds within a data set (network initialisation, minibatch order and
## validation split for deepImp; bootstrap and split choice for the forests).
##
##   Rscript e5_seeds.R run <k> <K> | summary
## Env: E5_DATASETS (20), E5_SEEDS (10), E5_STUDY ("e5").
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "methods.R"))
source(file.path(V3_DIR, "e1_design.R"))

STUDY <- Sys.getenv("E5_STUDY", "e5")
D <- as.integer(Sys.getenv("E5_DATASETS", "20")); S <- as.integer(Sys.getenv("E5_SEEDS", "10"))
ARMS <- c("deepimp_point", "missranger", "missforest")
CELLS <- data.frame(cell = c("lin_mar30_n500", "nl_mar30_n500"), dgp = c("lin", "nl"),
                    e1_no = c(4L, 10L), cell_no = 1:2)        # e1_no: position in E1's grid
tasks <- merge(CELLS, data.frame(rep = seq_len(D)))
tasks <- tasks[order(tasks$rep, tasks$cell_no), ]; tasks$id <- tasks$cell_no * 1000L + tasks$rep

run_task <- function(t) {
  set.seed(match(t$dgp, c("lin", "nl")) * 1000000L + 500L * 100L + t$rep)   # = E1
  full <- gen_e1(500L, t$dgp)
  set.seed(5000000L + t$e1_no * 10000L + t$rep)
  x <- ampute_e1(full, t$dgp, "mar", 0.30); mask <- is.na(x)
  do.call(rbind, lapply(seq_len(S), function(s) do.call(rbind, lapply(ARMS, function(a) {
    r <- v3_impute(a, x, 1L, 1000L * s + t$rep)
    e <- c(nrmse = NA_real_, pfc = NA_real_)
    if (is.na(r$error)) { met <- e1_metrics(full, r$value, mask, cor = FALSE)
      e <- tapply(met$value, met$metric, mean)[c("nrmse", "pfc")] }
    data.frame(cell = t$cell, rep = t$rep, seed = s, method = a, nrmse = e[["nrmse"]],
               pfc = e[["pfc"]], seconds = r$seconds, error = r$error, row.names = NULL)
  }))))
}

if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard()
  v3_run_shard(STUDY, tasks, run_task, k, K)
} else {
  col <- v3_collect(STUDY); raw <- col$rows; ok <- raw[is.na(raw$error), ]
  ## one-way random-effects decomposition per cell, method and metric
  dec <- do.call(rbind, lapply(split(ok, list(ok$cell, ok$method), drop = TRUE), function(g)
    do.call(rbind, lapply(c("nrmse", "pfc"), function(mt) {
      a <- stats::anova(stats::lm(g[[mt]] ~ factor(g$rep))); s <- nrow(g) / length(unique(g$rep))
      within <- a$`Mean Sq`[2]; between <- max(0, (a$`Mean Sq`[1] - within) / s)
      data.frame(cell = g$cell[1], method = g$method[1], metric = mt, mean = mean(g[[mt]]),
                 sd_data = sqrt(between), sd_seed = sqrt(within),
                 share_seed = within / (within + between))
    }))))
  ## how often does the ranking of deepImp point against missRanger flip with the seed?
  w <- stats::reshape(ok[, c("cell", "rep", "seed", "method", "nrmse")],
                      idvar = c("cell", "rep", "seed"), timevar = "method", direction = "wide")
  w$win <- w$nrmse.deepimp_point < w$nrmse.missranger
  flip <- stats::aggregate(win ~ cell + rep, w, mean)
  rank <- stats::aggregate(win ~ cell, flip, function(v) c(mean_win = mean(v), unanimous = mean(v %in% c(0, 1))))
  rank <- data.frame(cell = rank$cell, rank$win)
  saveRDS(list(decomposition = dec, ranking = rank, raw = raw, failures = raw[!is.na(raw$error), ],
               packages = col$packages, core_hours = col$hours, date = Sys.time()),
          file.path(V3_DIR, paste0(STUDY, "_results.rds")))
  cat(sprintf("E5 (%s): %d task files, %.1f core-hours\n", STUDY, col$n_tasks, col$hours))
  print(dec, row.names = FALSE, digits = 3)
  cat("\ndeepImp point below missRanger in NRMSE (share of seeds; share of data sets where all seeds agree):\n")
  print(rank, row.names = FALSE, digits = 3)
}
