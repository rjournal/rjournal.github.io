## ---------------------------------------------------------------------------
## Evaluation v3: the compact tables and figure data the article reads.
## Collects the summaries of every study (e*_results.rds) into one small file,
## paper_results.rds, and adds the paired comparisons of E1 (R3.3). The article
## renders all evaluation tables and figures from that file; the raw rows stay
## in the e*_results.rds files.
##   Rscript paper_tables.R
## ---------------------------------------------------------------------------
V3 <- Sys.getenv("V3_DIR", "benchmark/v3")
rd <- function(f) { f <- file.path(V3, f); if (file.exists(f)) readRDS(f) }
out <- list(date = Sys.Date())
key <- function(t) { t$dgp <- sub("_.*", "", t$cell); t$n <- as.integer(sub(".*_n(\\d+).*", "\\1", t$cell))
  t$mech <- sub("^[a-z]+_([a-z]+)\\d*_n.*", "\\1", t$cell)
  t$rate <- suppressWarnings(as.integer(sub("^[a-z]+_[a-z]+(\\d*)_n.*", "\\1", t$cell))); t }

## -- E1: cell means, and paired comparisons per data set ----------------------
e1 <- rd("e1_results.rds")
if (!is.null(e1)) {
  out$e1 <- key(e1$table); out$e1_meta <- list(core_hours = e1$core_hours, packages = e1$packages)
  d <- e1$raw[e1$raw$method != "_data" & is.na(e1$raw$error), ]
  per <- stats::aggregate(value ~ cell + dgp + n + rep + method + metric, d, mean)     # over columns
  w <- stats::reshape(per[per$metric %in% c("nrmse", "pfc"), ],
                      idvar = c("cell", "dgp", "n", "rep", "metric"), timevar = "method",
                      direction = "wide")
  names(w) <- sub("^value\\.", "", names(w))
  others <- setdiff(unique(per$method), "deepimp_point")
  tests <- do.call(rbind, lapply(split(w, list(w$dgp, w$metric)), function(g)
    do.call(rbind, lapply(others, function(o) {
      df <- g$deepimp_point - g[[o]]; tt <- stats::t.test(df)
      ## data sets of one (DGP, n, rep) share the full data across the six cells: test on their means
      cl <- stats::aggregate(df, list(g$n, g$rep), mean)$x
      data.frame(dgp = g$dgp[1], metric = g$metric[1], against = o, datasets = length(df),
                 diff = mean(df), lower = stats::t.test(cl)$conf.int[1],
                 upper = stats::t.test(cl)$conf.int[2], p = stats::t.test(cl)$p.value,
                 better = mean(df < 0), rel = mean(df) / mean(g[[o]]))
    }))))
  tests$p_holm <- stats::p.adjust(tests$p, "holm"); rownames(tests) <- NULL
  out$e1_tests <- tests
  ## rank of deepImp point among the ten methods per data set (NRMSE)
  nr <- w[w$metric == "nrmse", ]; mm <- as.matrix(nr[, c("deepimp_point", others)])
  nr$rank <- apply(mm, 1, function(r) rank(r)[1])
  out$e1_rank <- stats::aggregate(rank ~ dgp, nr, function(v) c(mean = mean(v), first = mean(v == 1),
                                                                top3 = mean(v <= 3)))
}
e1x <- rd("e1x_results.rds")
if (!is.null(e1x)) { out$e1x <- key(e1x$table); out$e1x_configs <- e1x$configs
  out$e1x_meta <- list(core_hours = e1x$core_hours, failures = e1x$failures) }

## -- E4, E4s, E4b: coverage, bias and width per arm and estimand ----------------
keep <- c("cell", "arm", "term", "reps", "bias", "bias_mcse", "rmse", "coverage", "cov_mcse",
          "width", "fmi", "seconds")
for (nm in c("e4", "e4b")) { r <- rd(paste0(nm, "_results.rds")); if (!is.null(r)) out[[nm]] <- r$summary[keep] }
r <- rd("e4s_results.rds"); if (!is.null(r)) out$e4s <- r$summary[c(keep, "se")]

## -- the other studies: their summaries as they are --------------------------------
r <- rd("e5_results.rds");  if (!is.null(r)) out$e5  <- r[c("decomposition", "ranking")]
r <- rd("e6_results.rds");  if (!is.null(r)) out$e6  <- r[c("summary", "threads")]
r <- rd("e7_results.rds");  if (!is.null(r)) out$e7  <- r$summary
r <- rd("e8_results.rds");  if (!is.null(r)) out$e8  <- r$summary
r <- rd("e11_results.rds"); if (!is.null(r)) out$e11 <- r[c("table", "inference")]
## E6 on the Mac (1.2.0 against 1.1.0; threads): the task files under out/ are collected once
## into the tracked file e6_mac_results.rds
fo <- list.files(file.path(V3, "out", "e6_old_new"), "^old_new_", full.names = TRUE)
ft <- list.files(file.path(V3, "out", "e6_threads"), "^threads_", full.names = TRUE)
if (length(fo) && length(ft))
  saveRDS(list(old_new = do.call(rbind, lapply(fo, function(f) readRDS(f)$rows)),
               threads = do.call(rbind, lapply(ft, function(f) readRDS(f)$rows)),
               session = readRDS(fo[1])$session, date = file.mtime(fo[1])),
          file.path(V3, "e6_mac_results.rds"))
r <- rd("e6_mac_results.rds")
if (!is.null(r)) { out$e6_old_new <- r$old_new; out$e6_threads_mac <- r$threads }

saveRDS(out, file.path(V3, "paper_results.rds"))
cat("paper_results.rds:", paste(names(out), collapse = ", "), "\n")
if (!is.null(out$e1_tests)) print(out$e1_tests, row.names = FALSE, digits = 3)
if (!is.null(out$e1_rank)) print(out$e1_rank)
