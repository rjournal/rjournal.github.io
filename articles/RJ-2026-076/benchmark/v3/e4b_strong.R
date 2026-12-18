## ---------------------------------------------------------------------------
## Evaluation v3, E4b ("nl_strong"): inference for interaction and curvature
## terms of correctly specified analysis models. Design in e4b_design.R and
## README § E4b. MAR 30 % as in E4 (ampute_e4), m = 10, Rubin pooling.
## Cells: s2000 (n 2000) and s5000 (n 5000).
## Arms as in E4 plus mice_rf and mice_cart (tree-based FCS).
##
##   Rscript e4b_strong.R run <k> <K> | summary | truth
## Env: E4B_REPS_2000 (100), E4B_REPS_5000 (50), E4B_CELLS, E4B_ARMS, E4B_M (10).
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "methods.R"))
source(file.path(V3_DIR, "e4_design.R"))
source(file.path(V3_DIR, "e4b_design.R"))
source(file.path(BENCH_DIR, "mixed_metrics.R"))

STUDY <- "e4b"
M <- as.integer(Sys.getenv("E4B_M", "10"))
CELLS <- data.frame(cell = c("s2000", "s5000"), n = c(2000L, 5000L),
                    reps = c(as.integer(Sys.getenv("E4B_REPS_2000", "100")),
                             as.integer(Sys.getenv("E4B_REPS_5000", "50"))),
                    cell_no = c(4L, 5L), stringsAsFactors = FALSE)
sel <- Sys.getenv("E4B_CELLS", "")
if (nzchar(sel)) CELLS <- CELLS[CELLS$cell %in% strsplit(sel, ",")[[1]], ]
ARMS <- c("deepimp_pmm", "deepimp_normal", "deepimp_point", "mice", "mice_rf", "mice_cart",
          "missranger_pmm", "amelia", "midas2", "missforest")
sel <- Sys.getenv("E4B_ARMS", "")
if (nzchar(sel)) ARMS <- intersect(ARMS, strsplit(sel, ",")[[1]])

tasks <- do.call(rbind, lapply(seq_len(nrow(CELLS)), function(i)
  data.frame(cell = CELLS$cell[i], n = CELLS$n[i], rep = seq_len(CELLS$reps[i]),
             cell_no = CELLS$cell_no[i], stringsAsFactors = FALSE)))
tasks <- tasks[order(tasks$rep, tasks$cell_no), ]
tasks$id <- tasks$cell_no * 10000L + tasks$rep

ci1 <- function(d) e4_ci_single(d, fits = e4b_fits, pick = .e4b_pick)
cim <- function(l) e4_ci_pool(l, fits = e4b_fits, pick = .e4b_pick)

run_task <- function(t) {
  set.seed(t$cell_no * 100000L + t$rep)
  full <- gen_e4b(t$n); x <- ampute_e4(full); mask <- is.na(x)
  out <- list()
  add <- function(arm, ci, secs, err = NA_character_, imp1 = NULL) {
    e <- if (is.null(imp1)) c(nrmse = NA, pfc = NA) else mixed_errors(full, imp1, mask)
    if (is.null(ci)) ci <- data.frame(term = E4B_TERMS, estimate = NA, lower = NA, upper = NA,
                                      b = NA, ubar = NA, fmi = NA)
    out[[arm]] <<- data.frame(cell = t$cell, rep = t$rep, arm = arm, ci, seconds = secs,
                              nrmse = e[["nrmse"]], pfc = e[["pfc"]], error = err,
                              row.names = NULL)
  }
  add("full", ci1(full), 0)
  add("cca", ci1(x), 0)
  for (a in ARMS) {
    r <- v3_impute(a, x, if (a == "missforest") 1L else M, t$rep)
    lab <- switch(a, deepimp_point = "deepimp_point_pooled", missforest = "missforest_single", a)
    if (!is.na(r$error)) { add(lab, NULL, r$seconds, r$error); next }
    imps <- r$value
    if (a == "deepimp_point") {
      add("deepimp_point_pooled", cim(imps), r$seconds, imp1 = imps[[1]])
      add("deepimp_point_single", ci1(imps[[1]]), r$seconds / M, imp1 = imps[[1]])
    } else if (a == "missforest") {
      add(lab, ci1(imps[[1]]), r$seconds, imp1 = imps[[1]])
    } else {
      add(a, cim(imps), r$seconds, imp1 = imps[[1]])
    }
  }
  res <- do.call(rbind, out)
  res$miss_rate <- mean(mask[, c("y", "x1", "w", "x3", "b")])
  res$cc <- mean(stats::complete.cases(x))
  res
}

summarise_e4b <- function(raw, truth) {
  raw$truth <- truth[raw$term]
  raw$covered <- raw$lower <= raw$truth & raw$truth <= raw$upper
  raw$width <- raw$upper - raw$lower
  ok <- !is.na(raw$estimate)
  sp <- split(raw[ok, ], list(raw$cell[ok], raw$arm[ok], raw$term[ok]), drop = TRUE)
  s <- do.call(rbind, lapply(sp, function(d) {
    cv <- mean(d$covered)
    data.frame(cell = d$cell[1], arm = d$arm[1], term = d$term[1], reps = nrow(d),
               bias = mean(d$estimate - d$truth),
               bias_mcse = stats::sd(d$estimate - d$truth) / sqrt(nrow(d)),
               rel_bias = mean(d$estimate - d$truth) / d$truth[1],
               rmse = sqrt(mean((d$estimate - d$truth)^2)), coverage = cv,
               cov_mcse = sqrt(cv * (1 - cv) / nrow(d)), width = mean(d$width),
               fmi = mean(d$fmi), seconds = mean(d$seconds),
               nrmse = mean(d$nrmse), pfc = mean(d$pfc))
  }))
  fails <- aggregate(error ~ cell + arm, data = transform(raw[raw$term == E4B_TERMS[1], ],
                                                          error = !is.na(error)), FUN = sum)
  arm_order <- c("full", "cca", "deepimp_pmm", "deepimp_normal", "deepimp_point_pooled",
                 "deepimp_point_single", "mice", "mice_rf", "mice_cart", "missranger_pmm",
                 "amelia", "midas2", "missforest_single")
  s <- s[order(s$cell, s$term, match(s$arm, arm_order)), ]
  list(summary = s, failures = fails[fails$error > 0, ])
}

if (mode == "truth") {
  print(e4b_truth())
} else if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard()
  invisible(e4b_truth())
  if ("midas2" %in% ARMS) v3_midas2_start(k)
  v3_run_shard(STUDY, tasks, run_task, k, K)
  if ("midas2" %in% ARMS) try(rMIDAS2::stop_server(), silent = TRUE)
} else {
  col <- v3_collect(STUDY)
  sm <- summarise_e4b(col$rows, e4b_truth())
  saveRDS(list(summary = sm$summary, failures = sm$failures, raw = col$rows,
               packages = col$packages, core_hours = col$hours, date = Sys.time()),
          file.path(V3_DIR, "e4b_results.rds"))
  cat(sprintf("E4b: %d task files, %.1f core-hours\n", col$n_tasks, col$hours))
  print(sm$summary[, c("cell", "term", "arm", "reps", "bias", "bias_mcse", "rel_bias",
                       "coverage", "cov_mcse", "width", "fmi", "seconds")],
        row.names = FALSE, digits = 3)
  if (nrow(sm$failures)) { cat("\nFailures:\n"); print(sm$failures, row.names = FALSE) }
}
