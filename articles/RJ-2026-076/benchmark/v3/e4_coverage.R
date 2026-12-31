## ---------------------------------------------------------------------------
## Evaluation v3, E4: inference and coverage (R2.G1, R3.2).
##
## Cells: lin500 (DGP lin, n 500), nl500 (DGP nl, n 500), lin2000 (DGP lin,
## n 2000; the check that the bias of the draw mode stays at mice's level).
## MAR 30 %, m = 10, Rubin pooling through mice::pool().
## Arms:
##   full, cca                                  references (data before deletion; complete cases)
##   deepimp_pmm, deepimp_normal                draw mode + bootstrap (proper MI)
##   deepimp_point_pooled                       m point replicates pooled naively (R3.2)
##   deepimp_point_single                       replicate 1 alone, naive CIs
##   mice, missranger_pmm, amelia, midas2       MI competitors
##   missforest_single                          single imputation, naive CIs
## Per arm and estimand: estimate, 95 % CI, b, ubar, fmi, seconds; per arm also
## NRMSE/PFC of completed frame 1 on the deleted cells.
##
##   Rscript e4_coverage.R run <k> <K>     shard k of K
##   Rscript e4_coverage.R summary
##   Rscript e4_coverage.R truth           (computes the cached truth once)
## Env: E4_REPS (200), E4_REPS_LIN2000 (100), E4_CELLS (all, comma list),
##      E4_M (10), E4_ARMS (all, comma list).
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "methods.R"))
source(file.path(V3_DIR, "e4_design.R"))
source(file.path(BENCH_DIR, "mixed_metrics.R"))

STUDY <- "e4"
M     <- as.integer(Sys.getenv("E4_M", "10"))
REPS  <- as.integer(Sys.getenv("E4_REPS", "200"))
REPS2 <- as.integer(Sys.getenv("E4_REPS_LIN2000", "100"))
CELLS <- data.frame(cell = c("lin500", "nl500", "lin2000"), dgp = c("lin", "nl", "lin"),
                    n = c(500L, 500L, 2000L), reps = c(REPS, REPS, REPS2),
                    stringsAsFactors = FALSE)
sel <- Sys.getenv("E4_CELLS", "")
if (nzchar(sel)) CELLS <- CELLS[CELLS$cell %in% strsplit(sel, ",")[[1]], ]
ARMS <- c("deepimp_pmm", "deepimp_normal", "deepimp_point", "mice", "missranger_pmm",
          "amelia", "midas2", "missforest")
sel <- Sys.getenv("E4_ARMS", "")
if (nzchar(sel)) ARMS <- intersect(ARMS, strsplit(sel, ",")[[1]])

## task ids: rep-major, so the first tasks of every cell finish first and a
## partial run already covers all cells
tasks <- do.call(rbind, lapply(seq_len(nrow(CELLS)), function(i)
  data.frame(cell = CELLS$cell[i], dgp = CELLS$dgp[i], n = CELLS$n[i],
             rep = seq_len(CELLS$reps[i]), cell_no = match(CELLS$cell[i],
                                                           c("lin500", "nl500", "lin2000")),
             stringsAsFactors = FALSE)))
tasks <- tasks[order(tasks$rep, tasks$cell_no), ]
tasks$id <- tasks$cell_no * 10000L + tasks$rep         # stable across E4_CELLS choices

run_task <- function(t) {
  set.seed(t$cell_no * 100000L + t$rep)
  full <- gen_e4(t$n, t$dgp); x <- ampute_e4(full); mask <- is.na(x)
  out <- list()
  add <- function(arm, ci, secs, err = NA_character_, imp1 = NULL) {
    e <- if (is.null(imp1)) c(nrmse = NA, pfc = NA) else mixed_errors(full, imp1, mask)
    if (is.null(ci)) ci <- data.frame(term = E4_TERMS, estimate = NA, lower = NA, upper = NA,
                                      b = NA, ubar = NA, fmi = NA)
    out[[arm]] <<- data.frame(cell = t$cell, rep = t$rep, arm = arm, ci, seconds = secs,
                              nrmse = e[["nrmse"]], pfc = e[["pfc"]], error = err,
                              row.names = NULL)
  }
  add("full", e4_ci_single(full), 0)
  add("cca", e4_ci_single(x), 0)                   # lm/glm drop incomplete rows
  seed <- t$rep
  for (a in ARMS) {
    r <- v3_impute(a, x, if (a %in% c("missforest")) 1L else M, seed)
    if (!is.na(r$error)) {
      lab <- switch(a, deepimp_point = "deepimp_point_pooled",
                    missforest = "missforest_single", a)
      add(lab, NULL, r$seconds, r$error); next
    }
    imps <- r$value
    if (a == "deepimp_point") {
      add("deepimp_point_pooled", e4_ci_pool(imps), r$seconds, imp1 = imps[[1]])
      add("deepimp_point_single", e4_ci_single(imps[[1]]), r$seconds / M, imp1 = imps[[1]])
    } else if (a == "missforest") {
      add("missforest_single", e4_ci_single(imps[[1]]), r$seconds, imp1 = imps[[1]])
    } else {
      add(a, e4_ci_pool(imps), r$seconds, imp1 = imps[[1]])
    }
  }
  res <- do.call(rbind, out)
  res$miss_rate <- mean(mask[, c("y", "x1", "w", "x3", "b")])
  res$cc <- mean(stats::complete.cases(x))
  res
}

summarise_e4 <- function(raw, truth) {
  raw$truth <- mapply(function(cell, term) truth[[if (grepl("^nl", cell)) "nl" else "lin"]][[term]],
                      raw$cell, raw$term)
  raw$covered <- raw$lower <= raw$truth & raw$truth <= raw$upper
  raw$width <- raw$upper - raw$lower
  ok <- !is.na(raw$estimate)
  sp <- split(raw[ok, ], list(raw$cell[ok], raw$arm[ok], raw$term[ok]), drop = TRUE)
  s <- do.call(rbind, lapply(sp, function(d) {
    cv <- mean(d$covered)
    data.frame(cell = d$cell[1], arm = d$arm[1], term = d$term[1], reps = nrow(d),
               bias = mean(d$estimate - d$truth),
               bias_mcse = stats::sd(d$estimate - d$truth) / sqrt(nrow(d)),
               rmse = sqrt(mean((d$estimate - d$truth)^2)), coverage = cv,
               cov_mcse = sqrt(cv * (1 - cv) / nrow(d)), width = mean(d$width),
               fmi = mean(d$fmi), seconds = mean(d$seconds),
               nrmse = mean(d$nrmse), pfc = mean(d$pfc))
  }))
  fails <- aggregate(error ~ cell + arm, data = transform(raw[raw$term == E4_TERMS[1], ],
                                                          error = !is.na(error)), FUN = sum)
  arm_order <- c("full", "cca", "deepimp_pmm", "deepimp_normal", "deepimp_point_pooled",
                 "deepimp_point_single", "mice", "missranger_pmm", "amelia", "midas2",
                 "missforest_single")
  s <- s[order(s$cell, s$term, match(s$arm, arm_order)), ]
  list(summary = s, failures = fails[fails$error > 0, ])
}

if (mode == "truth") {
  print(e4_truth())
} else if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard()
  invisible(e4_truth())                            # every shard has it cached
  if ("midas2" %in% ARMS) v3_midas2_start(k)
  v3_run_shard(STUDY, tasks, run_task, k, K)
  if ("midas2" %in% ARMS) try(rMIDAS2::stop_server(), silent = TRUE)
} else {
  col <- v3_collect(STUDY)
  sm <- summarise_e4(col$rows, e4_truth())
  saveRDS(list(summary = sm$summary, failures = sm$failures, raw = col$rows,
               packages = col$packages, core_hours = col$hours, date = Sys.time()),
          file.path(V3_DIR, "e4_results.rds"))
  cat(sprintf("E4: %d task files, %.1f core-hours\n", col$n_tasks, col$hours))
  print(sm$summary[, c("cell", "term", "arm", "reps", "bias", "bias_mcse", "rmse",
                       "coverage", "cov_mcse", "width", "fmi", "seconds")],
        row.names = FALSE, digits = 3)
  if (nrow(sm$failures)) { cat("\nFailures:\n"); print(sm$failures, row.names = FALSE) }
}
