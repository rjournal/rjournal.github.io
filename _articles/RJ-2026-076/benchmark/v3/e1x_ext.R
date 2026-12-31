## ---------------------------------------------------------------------------
## Evaluation v3, E1x: one-at-a-time extensions of the reduced core grid
## (e1_core.R; README § E1x). Full data as in E1 (same seeds, so every cell is
## paired with the E1 cells of its DGP and n). Three groups of cells:
##   ext   mar50 (MAR 50 %), tail30 (tail-MAR, 30 %), heavycat (factors MAR
##         50 %, numeric columns MCAR 10 %); DGP {lin, nl} x n {500, 2000};
##         the ten methods of E1
##   big   MAR 30 % at n = 5000, both DGPs; the ten methods of E1
##   tune  the four MAR 30 % cells of E1 again (identical data and deletion):
##         deepImp and rMIDAS2 after the equal-budget light tuning of
##         methods.R (decision D4)
##
##   Rscript e1x_ext.R run <k> <K> | summary
## Env: E1X_REPS (20), E1X_REPS_BIG (10), E1X_M (5), E1X_STUDY ("e1x"),
##      E1X_CELLS (comma list of cell names).
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "methods.R"))
source(file.path(V3_DIR, "e1_design.R"))

STUDY <- Sys.getenv("E1X_STUDY", "e1x")
M     <- as.integer(Sys.getenv("E1X_M", "5"))
REPS  <- as.integer(Sys.getenv("E1X_REPS", "20"))
REPSB <- as.integer(Sys.getenv("E1X_REPS_BIG", "10"))
ARMS  <- c("deepimp_point", "deepimp_pmm", "mice", "missranger", "missranger_pmm", "missforest",
           "knn", "irmi", "amelia", "midas2")
TUNED <- c("deepimp_tuned", "midas2_tuned")

## E1's grid, for the cell numbers (and deletion seeds) of the tune cells
E1 <- expand.grid(rate = c(10L, 30L), mech = c("mcar", "mar", "mnar"), dgp = c("lin", "nl"),
                  n = c(500L, 2000L), stringsAsFactors = FALSE)
E1$cell <- sprintf("%s_%s%d_n%d", E1$dgp, E1$mech, E1$rate, E1$n); E1$e1_no <- seq_len(nrow(E1))

ext <- expand.grid(mech = c("mar50", "tail30", "heavycat"), dgp = c("lin", "nl"),
                   n = c(500L, 2000L), stringsAsFactors = FALSE)
ext$group <- "ext"
big <- data.frame(mech = "mar30", dgp = c("lin", "nl"), n = 5000L, group = "big")
tun <- data.frame(mech = "mar30", dgp = rep(c("lin", "nl"), 2), n = rep(c(500L, 2000L), each = 2),
                  group = "tune")
CELLS <- rbind(ext, big, tun)
CELLS$cell <- sprintf("%s_%s_n%d%s", CELLS$dgp, CELLS$mech, CELLS$n,
                      ifelse(CELLS$group == "tune", "_tune", ""))
CELLS$cell_no <- seq_len(nrow(CELLS))
CELLS$e1_no <- E1$e1_no[match(sprintf("%s_mar30_n%d", CELLS$dgp, CELLS$n), E1$cell)]
CELLS$reps <- ifelse(CELLS$group == "big", REPSB, REPS)
sel <- Sys.getenv("E1X_CELLS", "")
if (nzchar(sel)) CELLS <- CELLS[CELLS$cell %in% strsplit(sel, ",")[[1]], ]

tasks <- do.call(rbind, lapply(seq_len(nrow(CELLS)), function(i)
  data.frame(CELLS[rep(i, CELLS$reps[i]), ], rep = seq_len(CELLS$reps[i]), row.names = NULL)))
tasks <- tasks[order(tasks$rep, tasks$n, tasks$cell_no), ]
tasks$id <- tasks$cell_no * 10000L + tasks$rep

## Deletion of the extension cells (targets and drivers: E1_ROLES).
##   mar50     ampute_e1(.., "mar", 0.5)
##   tail30    every target is missing with probability 0.85 where the first
##             driver exceeds its 70 % quantile and 0.06 elsewhere (30 % overall):
##             most rows in the upper tail of the driver lack all targets, so the
##             models have to extrapolate there (Pilot B)
##   heavycat  the factor targets are missing with a logistic probability in the
##             second driver (slope 1.5, calibrated to 50 %, the same rows for
##             all factors); the numeric targets are MCAR at 10 %
ampute_e1x <- function(d, dgp, mech) {
  ro <- E1_ROLES[[dgp]]; n <- nrow(d)
  if (mech == "mar50") return(ampute_e1(d, dgp, "mar", 0.5))
  if (mech == "tail30") {
    z <- as.numeric(d[[ro$drivers[1]]]); p <- ifelse(z > stats::quantile(z, 0.7), 0.85, 0.06)
    for (v in ro$targets) d[[v]][stats::runif(n) < p] <- NA
    return(d)
  }
  s <- 1.5 * as.numeric(scale(as.numeric(d[[ro$drivers[2]]])))
  a <- stats::uniroot(function(a) mean(stats::plogis(a + s)) - 0.5, c(-12, 12))$root
  for (v in ro$targets) {
    p <- if (is.factor(d[[v]])) stats::plogis(a + s) else rep(0.1, n)
    d[[v]][stats::runif(n) < p] <- NA
  }
  d
}

run_task <- function(t) {
  set.seed(match(t$dgp, c("lin", "nl")) * 1000000L + t$n * 100L + t$rep)   # full data, as E1
  full <- gen_e1(t$n, t$dgp)
  if (t$group == "tune") {                                                 # = the E1 cell
    set.seed(5000000L + t$e1_no * 10000L + t$rep); x <- ampute_e1(full, t$dgp, "mar", 0.30)
  } else if (t$group == "big") {
    set.seed(6000000L + t$cell_no * 10000L + t$rep); x <- ampute_e1(full, t$dgp, "mar", 0.30)
  } else {
    set.seed(6000000L + t$cell_no * 10000L + t$rep); x <- ampute_e1x(full, t$dgp, t$mech)
  }
  mask <- is.na(x)
  key <- t[, c("cell", "group", "dgp", "mech", "n", "rep")]
  row <- function(method, m, met, secs, err = NA_character_, config = NA_integer_)
    data.frame(key[rep(1L, nrow(met)), ], method = method, m = m, met, seconds = secs,
               error = err, config = config, row.names = NULL)
  out <- list(row("_data", NA_integer_, data.frame(
    column = "_all", metric = c("miss_rate", "cc"),
    value = c(mean(mask[, E1_ROLES[[t$dgp]]$targets]), mean(stats::complete.cases(x)))), NA_real_))
  for (a in if (t$group == "tune") TUNED else ARMS) {
    m <- if (METHODS$kind[METHODS$method == a] == "mi") M else 1L
    r <- v3_impute(a, x, m, t$rep)
    met <- if (is.na(r$error))
      tryCatch(e1_metrics(full, r$value, mask), error = function(e) {
        r$error <<- paste("metrics:", conditionMessage(e)); NULL })
    if (is.null(met)) met <- data.frame(column = NA_character_, metric = NA_character_, value = NA_real_)
    cf <- attr(r$value, "config")
    out[[a]] <- row(a, m, met, r$seconds, r$error, if (is.null(cf)) NA_integer_ else cf)
  }
  do.call(rbind, out)
}

summarise_e1x <- function(raw) {
  d  <- raw[raw$method != "_data" & is.na(raw$error), ]
  ms <- function(v) c(mean = mean(v), se = stats::sd(v) / sqrt(length(v)), reps = length(v))
  tk <- stats::aggregate(value ~ cell + rep + method + metric, d, mean)
  s  <- stats::aggregate(value ~ cell + method + metric, tk, ms); s <- data.frame(s[1:3], s$value)
  bc <- stats::aggregate(value ~ cell + method + column + metric, d, ms)
  bc <- data.frame(bc[1:4], bc$value)
  u  <- unique(raw[raw$method != "_data", c("cell", "rep", "method", "seconds", "error", "config")])
  tm <- stats::aggregate(seconds ~ cell + method, u, mean)
  fl <- stats::aggregate(error ~ cell + method, transform(u, error = !is.na(error)), sum)
  wide <- stats::reshape(s[, c("cell", "method", "metric", "mean")], idvar = c("cell", "method"),
                         timevar = "metric", direction = "wide")
  names(wide) <- sub("^mean\\.", "", names(wide))
  wide <- merge(merge(wide, tm, all.x = TRUE), CELLS[, c("cell", "cell_no")])
  mcol <- intersect(c("nrmse", "pfc", "wass", "ks", "tv", "cor_mae"), names(wide))
  wide <- wide[order(wide$cell_no, match(wide$method, c(ARMS, TUNED))), c("cell", "method", mcol, "seconds")]
  cfg <- with(u[!is.na(u$config), ], table(cell, method, config))
  list(table = wide, summary = s, by_column = bc, failures = fl[fl$error > 0, ], configs = cfg)
}

if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard()
  v3_midas2_start(k)
  v3_run_shard(STUDY, tasks, run_task, k, K)
  try(rMIDAS2::stop_server(), silent = TRUE)
} else {
  col <- v3_collect(STUDY)
  sm  <- summarise_e1x(col$rows)
  saveRDS(c(sm, list(raw = col$rows, packages = col$packages, core_hours = col$hours,
                     date = Sys.time())),
          file.path(V3_DIR, paste0(STUDY, "_results.rds")))
  cat(sprintf("E1x (%s): %d task files, %.1f core-hours\n", STUDY, col$n_tasks, col$hours))
  print(sm$table, row.names = FALSE, digits = 3)
  cat("\nChosen configurations (tune cells):\n"); print(ftable(sm$configs))
  if (nrow(sm$failures)) { cat("\nFailures:\n"); print(sm$failures, row.names = FALSE) }
}
