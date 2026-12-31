## ---------------------------------------------------------------------------
## Evaluation v3, E8: the three censoring rules of impNNetCoDa() (R2.6; README
## § E8). No competitor rerun. Data: the block design of Templ (2021)
## (../coda_data_gen.R; 10 parts, n = 200); per part, the values below its
## q-quantile are rounded to zero, q in {0.10, 0.30, 0.50}, the quantile being
## the detection limit. Rules: correction = "truncate" (default), "expectation",
## "none". Per data set and rule:
##   above      share of the imputed cells above their detection limit (by more
##              than a relative 1e-6, i.e. beyond round-off)
##   at_limit   share of the imputed cells at the limit (within a relative 1e-6)
##   ratio      geometric mean of imputed / true value on the replaced cells
##   sd_ratio   sd of the log imputed values / sd of the log true values there
##   var_err    mean absolute error of the variation matrix (all parts)
##   adist      mean Aitchison distance between imputed and true rows with zeros
##
##   Rscript e8_coda.R run <k> <K> | summary       (Mac; needs robCompositions)
## Env: E8_REPS (20), E8_STUDY ("e8").
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))

STUDY <- Sys.getenv("E8_STUDY", "e8")
REPS  <- as.integer(Sys.getenv("E8_REPS", "20"))
RULES <- c("truncate", "expectation", "none")
tasks <- expand.grid(rate = c(0.10, 0.30, 0.50), rep = seq_len(REPS))
tasks$id <- round(tasks$rate * 100) * 1000L + tasks$rep

run_task <- function(t) {
  source(file.path(BENCH_DIR, "coda_data_gen.R"))
  set.seed(8000000L + t$rep)                              # same composition at the three rates
  Xtrue <- as.matrix(gendata(n = 200, corbl = 0.6, sdfirst = 1, d1 = 4, d2 = 4)$X1)
  oz <- add_zeros_cols(Xtrue, p = t$rate); X0 <- oz$X; DL <- oz$DL
  zero <- as.matrix(X0) == 0; dlm <- matrix(DL, nrow(Xtrue), ncol(Xtrue), byrow = TRUE)
  vt <- robCompositions::variation(as.data.frame(Xtrue))
  do.call(rbind, lapply(RULES, function(rule) {
    r <- v3_timed(as.matrix(deepImp::getImputed(deepImp::impNNetCoDa(
      as.data.frame(X0), dl = DL, label = 0, correction = rule, seed = t$rep, verbose = FALSE))))
    out <- data.frame(rate = t$rate, rep = t$rep, rule = rule, above = NA_real_, at_limit = NA_real_, ratio = NA_real_,
                      sd_ratio = NA_real_, var_err = NA_real_, adist = NA_real_,
                      nonpos = NA_real_, seconds = r$seconds, error = r$error)
    if (!is.na(r$error)) return(out)
    Xi <- r$value; ok <- is.finite(Xi) & Xi > 0
    out$nonpos <- mean(!ok[zero])
    if (!all(ok)) { out$error <- "non-positive or non-finite imputations"; return(out) }
    out$above <- mean(Xi[zero] > dlm[zero] * (1 + 1e-6))
    out$at_limit <- mean(abs(Xi[zero] / dlm[zero] - 1) <= 1e-6)
    out$ratio <- exp(mean(log(Xi[zero]) - log(Xtrue[zero])))
    out$sd_ratio <- stats::sd(log(Xi[zero])) / stats::sd(log(Xtrue[zero]))
    out$var_err <- mean(abs(robCompositions::variation(as.data.frame(Xi)) - vt))
    rz <- which(rowSums(zero) > 0)
    out$adist <- mean(vapply(rz, function(i)
      robCompositions::aDist(Xi[i, , drop = FALSE], Xtrue[i, , drop = FALSE]), 0))
    out
  }))
}

if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard(); suppressMessages(library(robCompositions))
  v3_run_shard(STUDY, tasks, run_task, k, K)
} else {
  col <- v3_collect(STUDY); raw <- col$rows; ok <- raw[is.na(raw$error), ]
  s <- stats::aggregate(cbind(above, at_limit, ratio, sd_ratio, var_err, adist, seconds) ~ rate + rule, ok, mean)
  s$reps <- stats::aggregate(above ~ rate + rule, ok, length)$above
  s <- s[order(s$rate, match(s$rule, RULES)), ]
  saveRDS(list(summary = s, raw = raw, failures = raw[!is.na(raw$error), ],
               packages = col$packages, core_hours = col$hours, date = Sys.time()),
          file.path(V3_DIR, paste0(STUDY, "_results.rds")))
  cat(sprintf("E8 (%s): %d task files, %.1f core-hours\n", STUDY, col$n_tasks, col$hours))
  print(s, row.names = FALSE, digits = 3)
  if (any(!is.na(raw$error))) { cat("\nFailures:\n"); print(table(raw$rule[!is.na(raw$error)], raw$rate[!is.na(raw$error)])) }
}
