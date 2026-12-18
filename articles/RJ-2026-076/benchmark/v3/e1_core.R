## ---------------------------------------------------------------------------
## Evaluation v3, E1 + E2: design factors and competitors, reduced core grid
## (R2.1-R2.3, R3.1, R3.4). Design in e1_design.R and README § E1 + E2.
##
## Cells: DGP {lin, nl} x mechanism {mcar, mar, mnar} x rate {10, 30} % x
## n {500, 2000} = 24 cells, named e.g. nl_mar30_n2000. The full data of a
## (DGP, n, rep) are the same in all six mechanism x rate cells (paired design).
## Methods (E2): deepImp point (one frame) and draw mode PMM; mice defaults;
## missRanger with and without PMM; missForest; VIM kNN and IRMI; Amelia;
## rMIDAS2. MI methods return E1_M frames and every metric is averaged over them.
## Metrics (E3): NRMSE, PFC, Wasserstein, KS, total variation per column and the
## correlation-matrix error per frame (e1_design.R); seconds per method.
##
##   Rscript e1_core.R run <k> <K> | summary
## Env: E1_REPS (20), E1_M (5), E1_ARMS (comma list), E1_CELLS (comma list of
##      cell names), E1_STUDY (out/<study>, default "e1"; smoke tests use another).
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "methods.R"))
source(file.path(V3_DIR, "e1_design.R"))

STUDY <- Sys.getenv("E1_STUDY", "e1")
M     <- as.integer(Sys.getenv("E1_M", "5"))
REPS  <- as.integer(Sys.getenv("E1_REPS", "20"))
CELLS <- expand.grid(rate = c(10L, 30L), mech = c("mcar", "mar", "mnar"), dgp = c("lin", "nl"),
                     n = c(500L, 2000L), stringsAsFactors = FALSE)
CELLS$cell    <- sprintf("%s_%s%d_n%d", CELLS$dgp, CELLS$mech, CELLS$rate, CELLS$n)
CELLS$cell_no <- seq_len(nrow(CELLS))                  # stable across E1_CELLS choices
sel <- Sys.getenv("E1_CELLS", "")
if (nzchar(sel)) CELLS <- CELLS[CELLS$cell %in% strsplit(sel, ",")[[1]], ]
ARMS <- c("deepimp_point", "deepimp_pmm", "mice", "missranger", "missranger_pmm", "missforest",
          "knn", "irmi", "amelia", "midas2")
sel <- Sys.getenv("E1_ARMS", "")
if (nzchar(sel)) ARMS <- intersect(ARMS, strsplit(sel, ",")[[1]])

## task ids: rep-major and small n first, so a partial run covers all cells
tasks <- merge(CELLS, data.frame(rep = seq_len(REPS)))
tasks <- tasks[order(tasks$rep, tasks$n, tasks$cell_no), ]
tasks$id <- tasks$cell_no * 10000L + tasks$rep

run_task <- function(t) {
  set.seed(match(t$dgp, c("lin", "nl")) * 1000000L + t$n * 100L + t$rep)   # full data
  full <- gen_e1(t$n, t$dgp)
  set.seed(5000000L + t$cell_no * 10000L + t$rep)                          # deletion
  x <- ampute_e1(full, t$dgp, t$mech, t$rate / 100); mask <- is.na(x)
  key <- t[, c("cell", "dgp", "mech", "rate", "n", "rep")]
  row <- function(method, m, met, secs, err = NA_character_)
    data.frame(key[rep(1L, nrow(met)), ], method = method, m = m, met, seconds = secs,
               error = err, row.names = NULL)
  out <- list(row("_data", NA_integer_, data.frame(
    column = "_all", metric = c("miss_rate", "cc"),
    value = c(mean(mask[, E1_ROLES[[t$dgp]]$targets]), mean(stats::complete.cases(x)))), NA_real_))
  for (a in ARMS) {
    m <- if (METHODS$kind[METHODS$method == a] == "mi") M else 1L
    r <- v3_impute(a, x, m, t$rep)
    met <- if (is.na(r$error))
      tryCatch(e1_metrics(full, r$value, mask), error = function(e) {
        r$error <<- paste("metrics:", conditionMessage(e)); NULL })
    if (is.null(met)) met <- data.frame(column = NA_character_, metric = NA_character_, value = NA_real_)
    out[[a]] <- row(a, m, met, r$seconds, r$error)
  }
  do.call(rbind, out)
}

## Per cell and method: mean over the reps of the column-averaged metrics, with
## the Monte Carlo standard error; plus the same per column.
summarise_e1 <- function(raw) {
  d  <- raw[raw$method != "_data" & is.na(raw$error), ]
  ms <- function(v) c(mean = mean(v), se = stats::sd(v) / sqrt(length(v)), reps = length(v))
  tk <- stats::aggregate(value ~ cell + rep + method + metric, d, mean)   # over columns
  s  <- stats::aggregate(value ~ cell + method + metric, tk, ms)
  s  <- data.frame(s[1:3], s$value)
  bc <- stats::aggregate(value ~ cell + method + column + metric, d, ms)
  bc <- data.frame(bc[1:4], bc$value)
  u  <- unique(raw[raw$method != "_data", c("cell", "rep", "method", "seconds", "error")])
  tm <- stats::aggregate(seconds ~ cell + method, u, mean)
  fl <- stats::aggregate(error ~ cell + method, transform(u, error = !is.na(error)), sum)
  wide <- stats::reshape(s[, c("cell", "method", "metric", "mean")], idvar = c("cell", "method"),
                         timevar = "metric", direction = "wide")
  names(wide) <- sub("^mean\\.", "", names(wide))
  wide <- merge(merge(wide, tm, all.x = TRUE), CELLS[, c("cell", "cell_no")])
  mcol <- intersect(c("nrmse", "pfc", "wass", "ks", "tv", "cor_mae"), names(wide))
  wide <- wide[order(wide$cell_no, match(wide$method, ARMS)), c("cell", "method", mcol, "seconds")]
  list(table = wide, summary = s, by_column = bc, failures = fl[fl$error > 0, ])
}

if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard()
  if ("midas2" %in% ARMS) v3_midas2_start(k)
  v3_run_shard(STUDY, tasks, run_task, k, K)
  if ("midas2" %in% ARMS) try(rMIDAS2::stop_server(), silent = TRUE)
} else {
  col <- v3_collect(STUDY)
  sm  <- summarise_e1(col$rows)
  saveRDS(c(sm, list(raw = col$rows, packages = col$packages, core_hours = col$hours,
                     date = Sys.time())),
          file.path(V3_DIR, paste0(STUDY, "_results.rds")))
  cat(sprintf("E1 (%s): %d task files, %.1f core-hours\n", STUDY, col$n_tasks, col$hours))
  print(sm$table, row.names = FALSE, digits = 3)
  if (nrow(sm$failures)) { cat("\nFailures:\n"); print(sm$failures, row.names = FALSE) }
}
