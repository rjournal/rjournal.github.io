## ---------------------------------------------------------------------------
## Evaluation v3, E4s: the nl500 cell of E4 with robust (sandwich) standard
## errors (decided 2026-11-19; README § E4s). Under the `nl` DGP the analysis
## models are misspecified, so model-based standard errors are too small and
## even the full data under-cover (0.83 on beta_x1 in E4). E4's imputations were
## not stored, hence a rerun: same data, deletion and method seeds as E4 nl500,
## and every arm gets BOTH interval types from the same completed frames:
##   se = "model"     as in E4 (the check that the rerun reproduces E4)
##   se = "sandwich"  HC3 covariance (sandwich::vcovHC) for lm and glm
## Pooling: Rubin's rules with the Barnard-Rubin df (mice::pool.scalar), which
## is what mice::pool() does for the model-based variances.
##
##   Rscript e4s_sandwich.R run <k> <K> | summary | fullcheck
## Env: E4S_REPS (200), E4S_ARMS (comma list), E4S_M (10), E4S_STUDY ("e4s").
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "methods.R"))
source(file.path(V3_DIR, "e4_design.R"))
source(file.path(BENCH_DIR, "mixed_metrics.R"))

STUDY <- Sys.getenv("E4S_STUDY", "e4s")
M     <- as.integer(Sys.getenv("E4S_M", "10"))
REPS  <- as.integer(Sys.getenv("E4S_REPS", "200"))
CELL  <- list(cell = "nl500", dgp = "nl", n = 500L, cell_no = 2L)        # as in e4_coverage.R
ARMS  <- c("deepimp_pmm", "deepimp_normal", "deepimp_point", "mice", "missranger_pmm",
           "amelia", "midas2", "missforest")
sel <- Sys.getenv("E4S_ARMS", "")
if (nzchar(sel)) ARMS <- intersect(ARMS, strsplit(sel, ",")[[1]])
tasks <- data.frame(rep = seq_len(REPS)); tasks$id <- CELL$cell_no * 10000L + tasks$rep

## Estimates and both variances of the six estimands on one frame.
.e4s_est <- function(d) {
  f <- e4_fits(d)
  do.call(rbind, lapply(names(.e4_pick), function(k) {
    tm <- .e4_pick[[k]]; fit <- f[[k]]
    data.frame(term = names(tm), model = k, estimate = unname(stats::coef(fit)[tm]),
               u_model = unname(diag(stats::vcov(fit))[tm]),
               u_sandwich = unname(diag(sandwich::vcovHC(fit, type = "HC3"))[tm]),
               nobs = stats::nobs(fit), k = length(stats::coef(fit)),
               df = stats::df.residual(fit), row.names = NULL)
  }))
}
.e4s_rows <- function(se, term, est, lo, hi, b = NA_real_, ubar = NA_real_, fmi = NA_real_)
  data.frame(se = se, term = term, estimate = est, lower = lo, upper = hi, b = b, ubar = ubar,
             fmi = fmi, row.names = NULL)

## One frame: t quantile for the lm estimands, normal for the glm (as E4).
e4s_ci_single <- function(d) {
  e <- .e4s_est(d); q <- ifelse(e$model == "glm", stats::qnorm(0.975), stats::qt(0.975, e$df))
  do.call(rbind, lapply(c("model", "sandwich"), function(se) {
    s <- sqrt(e[[paste0("u_", se)]])
    .e4s_rows(se, e$term, e$estimate, e$estimate - q * s, e$estimate + q * s)
  }))
}
## m frames: Rubin's rules per estimand.
e4s_ci_pool <- function(dfs) {
  el <- lapply(dfs, .e4s_est); e1 <- el[[1]]
  Q  <- do.call(cbind, lapply(el, `[[`, "estimate"))
  do.call(rbind, lapply(c("model", "sandwich"), function(se) {
    U <- do.call(cbind, lapply(el, `[[`, paste0("u_", se)))
    do.call(rbind, lapply(seq_len(nrow(e1)), function(i) {
      p <- mice::pool.scalar(Q[i, ], U[i, ], n = e1$nobs[i], k = e1$k[i])
      h <- stats::qt(0.975, p$df) * sqrt(p$t)
      .e4s_rows(se, e1$term[i], p$qbar, p$qbar - h, p$qbar + h, p$b, p$ubar, p$fmi)
    }))
  }))
}

run_task <- function(t) {
  set.seed(CELL$cell_no * 100000L + t$rep)                               # = E4 nl500
  full <- gen_e4(CELL$n, CELL$dgp); x <- ampute_e4(full); mask <- is.na(x)
  out <- list()
  add <- function(arm, ci, secs, err = NA_character_, imp1 = NULL) {
    e <- if (is.null(imp1)) c(nrmse = NA, pfc = NA) else mixed_errors(full, imp1, mask)
    if (is.null(ci)) ci <- .e4s_rows(NA_character_, E4_TERMS, NA, NA, NA)
    out[[arm]] <<- data.frame(cell = CELL$cell, rep = t$rep, arm = arm, ci, seconds = secs,
                              nrmse = e[["nrmse"]], pfc = e[["pfc"]], error = err,
                              row.names = NULL)
  }
  add("full", e4s_ci_single(full), 0)
  add("cca", e4s_ci_single(x), 0)
  for (a in ARMS) {
    r <- v3_impute(a, x, if (a == "missforest") 1L else M, t$rep)
    lab <- switch(a, deepimp_point = "deepimp_point_pooled", missforest = "missforest_single", a)
    if (!is.na(r$error)) { add(lab, NULL, r$seconds, r$error); next }
    imps <- r$value
    if (a == "deepimp_point") {
      add("deepimp_point_pooled", e4s_ci_pool(imps), r$seconds, imp1 = imps[[1]])
      add("deepimp_point_single", e4s_ci_single(imps[[1]]), r$seconds / M, imp1 = imps[[1]])
    } else if (a == "missforest") {
      add(lab, e4s_ci_single(imps[[1]]), r$seconds, imp1 = imps[[1]])
    } else {
      add(a, e4s_ci_pool(imps), r$seconds, imp1 = imps[[1]])
    }
  }
  do.call(rbind, out)
}

summarise_e4s <- function(raw, truth) {
  raw$truth <- unlist(truth$nl)[raw$term]
  raw$covered <- raw$lower <= raw$truth & raw$truth <= raw$upper
  raw$width <- raw$upper - raw$lower
  ok <- !is.na(raw$estimate)
  sp <- split(raw[ok, ], list(raw$arm[ok], raw$term[ok], raw$se[ok]), drop = TRUE)
  s <- do.call(rbind, lapply(sp, function(d) {
    cv <- mean(d$covered)
    data.frame(cell = d$cell[1], term = d$term[1], arm = d$arm[1], se = d$se[1], reps = nrow(d),
               bias = mean(d$estimate - d$truth),
               bias_mcse = stats::sd(d$estimate - d$truth) / sqrt(nrow(d)),
               rmse = sqrt(mean((d$estimate - d$truth)^2)), coverage = cv,
               cov_mcse = sqrt(cv * (1 - cv) / nrow(d)), width = mean(d$width),
               fmi = mean(d$fmi), seconds = mean(d$seconds))
  }))
  u <- unique(raw[, c("rep", "arm", "error")])
  fails <- stats::aggregate(error ~ arm, transform(u, error = !is.na(error)), sum)
  arm_order <- c("full", "cca", "deepimp_pmm", "deepimp_normal", "deepimp_point_pooled",
                 "deepimp_point_single", "mice", "missranger_pmm", "amelia", "midas2",
                 "missforest_single")
  s <- s[order(match(s$term, E4_TERMS), match(s$arm, arm_order), s$se), ]
  list(summary = s, failures = fails[fails$error > 0, ])
}

if (mode == "fullcheck") {
  ## Full-data intervals only, many reps: does the sandwich restore 0.95 under nl?
  R <- as.integer(Sys.getenv("E4S_FULLCHECK_REPS", "2000")); tr <- unlist(e4_truth()$nl)
  cv <- Reduce(`+`, lapply(seq_len(R), function(r) {
    set.seed(CELL$cell_no * 100000L + r)
    ci <- e4s_ci_single(gen_e4(CELL$n, CELL$dgp)); tt <- tr[ci$term]
    stats::setNames(as.numeric(ci$lower <= tt & tt <= ci$upper), paste(ci$se, ci$term))
  })) / R
  print(round(matrix(cv, ncol = 2, dimnames = list(E4_TERMS, c("model", "sandwich"))), 3))
} else if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard()
  invisible(e4_truth())
  if ("midas2" %in% ARMS) v3_midas2_start(k)
  v3_run_shard(STUDY, tasks, run_task, k, K)
  if ("midas2" %in% ARMS) try(rMIDAS2::stop_server(), silent = TRUE)
} else {
  col <- v3_collect(STUDY)
  sm <- summarise_e4s(col$rows, e4_truth())
  saveRDS(list(summary = sm$summary, failures = sm$failures, raw = col$rows,
               packages = col$packages, core_hours = col$hours, date = Sys.time()),
          file.path(V3_DIR, paste0(STUDY, "_results.rds")))
  cat(sprintf("E4s (%s): %d task files, %.1f core-hours\n", STUDY, col$n_tasks, col$hours))
  print(sm$summary[, c("term", "arm", "se", "reps", "bias", "bias_mcse", "coverage", "cov_mcse",
                       "width", "fmi", "seconds")], row.names = FALSE, digits = 3)
  if (nrow(sm$failures)) { cat("\nFailures:\n"); print(sm$failures, row.names = FALSE) }
}
