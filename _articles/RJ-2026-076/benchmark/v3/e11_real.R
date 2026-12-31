## ---------------------------------------------------------------------------
## Evaluation v3, E11: real data with deepImp 1.2.0 (R2.G2; README § E11).
##   boys    mice::boys (n = 748, 9 variables, 24 % genuinely missing)
##   nhanes  NHANES (educational version): deduplicated by ID, 14-16 columns
##           with at most 50 % genuinely missing, a fixed subsample of n = 2500
##           (the round-2 preparation, ../case_two.R)
## Mask and recover: 10 % of the observed cells are deleted completely at
## random on top of the genuine missingness; the ten methods of E1 impute the
## frame and are scored on the deleted cells (NRMSE, PFC, Wasserstein, KS, total
## variation; seconds). 10 mask replicates per data set.
## Inference exhibit (one task per data set, no extra deletion): m = 10
## completed frames of every MI method, Rubin-pooled coefficients with 95 %
## intervals of two analysis models, next to the complete-case fit and the single
## imputations with naive intervals.
##   boys    lm(hgt ~ age + reg), glm(I(gen >= G4) ~ age + hgt, binomial)
##   nhanes  lm(BPSysAve ~ Age + BMI + Gender), glm(Diabetes ~ Age + BMI + Gender)
##
##   Rscript e11_real.R run <k> <K> | summary
## Env: E11_REPS (10), E11_M (5), E11_MINF (10), E11_ARMS, E11_STUDY ("e11"),
##      E11_DATA (comma list).
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args)) args[1] else "summary"
options(width = 200)
source(file.path(Sys.getenv("V3_DIR", "benchmark/v3"), "common.R"))
source(file.path(V3_DIR, "methods.R"))
source(file.path(V3_DIR, "e1_design.R"))

STUDY <- Sys.getenv("E11_STUDY", "e11")
M     <- as.integer(Sys.getenv("E11_M", "5"))
MINF  <- as.integer(Sys.getenv("E11_MINF", "10"))
REPS  <- as.integer(Sys.getenv("E11_REPS", "10"))
ARMS  <- c("deepimp_point", "deepimp_pmm", "mice", "missranger", "missranger_pmm", "missforest",
           "knn", "irmi", "amelia", "midas2")
sel <- Sys.getenv("E11_ARMS", "")
if (nzchar(sel)) ARMS <- intersect(ARMS, strsplit(sel, ",")[[1]])
DATA <- c("boys", "nhanes")
sel <- Sys.getenv("E11_DATA", "")
if (nzchar(sel)) DATA <- intersect(DATA, strsplit(sel, ",")[[1]])

## Ordered factors become plain factors (every method then treats them alike).
.plain <- function(d) { for (v in names(d)) if (is.ordered(d[[v]]))
  d[[v]] <- factor(as.character(d[[v]]), levels = levels(d[[v]])); d }
get_data <- function(name) {
  if (name == "boys") return(.plain(as.data.frame(mice::boys)))
  d <- as.data.frame(NHANES::NHANES); d <- d[!duplicated(d$ID), ]
  cand <- c("Gender", "Age", "Race1", "Education", "MaritalStatus", "HHIncomeMid", "Weight",
            "Height", "BMI", "Pulse", "BPSysAve", "TotChol", "DirectChol", "Diabetes",
            "PhysActive", "SleepHrsNight")
  sub <- d[, cand]; sub <- sub[, colMeans(is.na(sub)) <= 0.50]
  set.seed(42); sub <- sub[sample(nrow(sub), 2500L), ]
  fac <- vapply(sub, is.factor, logical(1)); sub[fac] <- lapply(sub[fac], droplevels)
  rownames(sub) <- NULL
  .plain(sub)
}

tasks <- rbind(expand.grid(data = DATA, rep = seq_len(REPS), kind = "mask", stringsAsFactors = FALSE),
               data.frame(data = DATA, rep = 0L, kind = "inference"))
tasks <- tasks[order(tasks$kind != "inference", tasks$rep, tasks$data), ]
tasks$id <- match(tasks$data, c("boys", "nhanes")) * 1000L + tasks$rep

## -- inference exhibit ------------------------------------------------------
.fits <- function(d, name) {
  if (name == "boys") {
    d$mature <- as.integer(as.integer(d$gen) >= 4L)
    list(lm = stats::lm(hgt ~ age + reg, d), glm = stats::glm(mature ~ age + hgt, stats::binomial, d))
  } else
    list(lm = stats::lm(BPSysAve ~ Age + BMI + Gender, d),
         glm = stats::glm(Diabetes ~ Age + BMI + Gender, stats::binomial, d))
}
.est <- function(d, name) do.call(rbind, lapply(names(f <- .fits(d, name)), function(k) {
  fit <- f[[k]]; co <- stats::coef(fit)[-1]
  data.frame(model = k, term = names(co), estimate = unname(co),
             u = unname(diag(stats::vcov(fit))[-1]), nobs = stats::nobs(fit),
             k = length(stats::coef(fit)), row.names = NULL) }))
.single <- function(d, name) { e <- .est(d, name); h <- stats::qnorm(0.975) * sqrt(e$u)
  data.frame(e[c("model", "term", "estimate")], lower = e$estimate - h, upper = e$estimate + h,
             fmi = NA_real_, nobs = e$nobs) }
.pool <- function(dfs, name) { el <- lapply(dfs, .est, name = name); e1 <- el[[1]]
  Q <- do.call(cbind, lapply(el, `[[`, "estimate")); U <- do.call(cbind, lapply(el, `[[`, "u"))
  do.call(rbind, lapply(seq_len(nrow(e1)), function(i) {
    p <- mice::pool.scalar(Q[i, ], U[i, ], n = e1$nobs[i], k = e1$k[i])
    h <- stats::qt(0.975, p$df) * sqrt(p$t)
    data.frame(model = e1$model[i], term = e1$term[i], estimate = p$qbar, lower = p$qbar - h,
               upper = p$qbar + h, fmi = p$fmi, nobs = e1$nobs[i]) })) }

run_inference <- function(t) {
  x <- get_data(t$data)
  out <- list(data.frame(data = t$data, arm = "complete_cases", .single(x, t$data), seconds = 0,
                         error = NA_character_))
  for (a in c("deepimp_pmm", "deepimp_normal", "mice", "missranger_pmm", "amelia", "midas2",
              "deepimp_point", "missforest")) {
    mi <- METHODS$kind[METHODS$method == a] == "mi"
    r <- v3_impute(a, x, if (mi) MINF else 1L, 1L)
    ci <- if (!is.na(r$error)) NULL else
      tryCatch(if (mi) .pool(r$value, t$data) else .single(r$value[[1]], t$data),
               error = function(e) { r$error <<- conditionMessage(e); NULL })
    if (is.null(ci)) ci <- data.frame(model = NA, term = NA, estimate = NA, lower = NA, upper = NA,
                                      fmi = NA, nobs = NA)
    out[[a]] <- data.frame(data = t$data, arm = a, ci, seconds = r$seconds, error = r$error)
  }
  do.call(rbind, out)
}

## -- mask and recover -------------------------------------------------------
run_mask <- function(t) {
  truth <- get_data(t$data)
  set.seed(match(t$data, c("boys", "nhanes")) * 100L + t$rep)
  obs <- which(!is.na(as.matrix(truth)))
  mask <- matrix(FALSE, nrow(truth), ncol(truth), dimnames = list(NULL, names(truth)))
  mask[sample(obs, floor(0.10 * length(obs)))] <- TRUE
  x <- truth; x[mask] <- NA
  do.call(rbind, lapply(ARMS, function(a) {
    m <- if (METHODS$kind[METHODS$method == a] == "mi") M else 1L
    r <- v3_impute(a, x, m, t$rep)
    met <- if (is.na(r$error))
      tryCatch(e1_metrics(truth, r$value, mask, cor = FALSE), error = function(e) {
        r$error <<- paste("metrics:", conditionMessage(e)); NULL })
    if (is.null(met)) met <- data.frame(column = NA_character_, metric = NA_character_, value = NA_real_)
    data.frame(data = t$data, rep = t$rep, method = a, m = m, met, seconds = r$seconds,
               error = r$error, row.names = NULL)
  }))
}
run_task <- function(t) if (t$kind == "inference") run_inference(t) else run_mask(t)

if (mode == "run") {
  k <- as.integer(args[2]); K <- as.integer(args[3])
  v3_init_shard()
  if ("midas2" %in% ARMS) v3_midas2_start(k)
  v3_run_shard(STUDY, tasks, run_task, k, K)
  if ("midas2" %in% ARMS) try(rMIDAS2::stop_server(), silent = TRUE)
} else {
  fs <- list.files(v3_out_dir(STUDY), "^task_\\d+\\.rds$", full.names = TRUE)
  objs <- lapply(fs, readRDS)
  isinf <- vapply(objs, function(o) o$task$kind == "inference", logical(1))
  raw <- do.call(rbind, lapply(objs[!isinf], `[[`, "rows"))
  inf <- do.call(rbind, lapply(objs[isinf], `[[`, "rows"))
  hours <- sum(vapply(objs, function(o) as.numeric(difftime(o$finished, o$started, units = "hours")), 0))
  d  <- raw[is.na(raw$error), ]
  tk <- stats::aggregate(value ~ data + rep + method + metric, d, mean)
  ms <- function(v) c(mean = mean(v), se = stats::sd(v) / sqrt(length(v)), reps = length(v))
  s  <- stats::aggregate(value ~ data + method + metric, tk, ms); s <- data.frame(s[1:3], s$value)
  bc <- stats::aggregate(value ~ data + method + column + metric, d, ms); bc <- data.frame(bc[1:4], bc$value)
  u  <- unique(raw[, c("data", "rep", "method", "seconds", "error")])
  tm <- stats::aggregate(seconds ~ data + method, u, mean)
  wide <- stats::reshape(s[, c("data", "method", "metric", "mean")], idvar = c("data", "method"),
                         timevar = "metric", direction = "wide")
  names(wide) <- sub("^mean\\.", "", names(wide))
  wide <- merge(wide, tm); wide <- wide[order(wide$data, match(wide$method, ARMS)), ]
  saveRDS(list(table = wide, summary = s, by_column = bc, inference = inf, raw = raw,
               failures = u[!is.na(u$error), ],
               packages = unique(do.call(rbind, lapply(objs, function(o) o$session$packages))),
               core_hours = hours, date = Sys.time()),
          file.path(V3_DIR, paste0(STUDY, "_results.rds")))
  cat(sprintf("E11 (%s): %d task files, %.1f core-hours\n", STUDY, length(fs), hours))
  print(wide, row.names = FALSE, digits = 3)
  cat("\nInference exhibit:\n"); print(inf, row.names = FALSE, digits = 3)
  if (any(!is.na(u$error))) { cat("\nFailures:\n"); print(u[!is.na(u$error), ], row.names = FALSE) }
}
