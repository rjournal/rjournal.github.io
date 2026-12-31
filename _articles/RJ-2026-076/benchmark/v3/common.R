## ---------------------------------------------------------------------------
## Evaluation v3 (round 3, Phase E), E0: shared infrastructure.
## Sourced by every study script (e4_coverage.R, ...). Read in full at start,
## so it may be edited between runs but not while shards are running
## (memory: sharded-runs-on-mac).
##
## Conventions
##   * One Rscript per shard, one torch thread per process, deepImp from the
##     INSTALLED package (the frozen CRAN 1.2.0), never load_all().
##   * A task is one (cell, rep). Its result is saved as its own file
##     out/<study>/task_<id>.rds, so a crashed or interrupted shard resumes
##     where it stopped and shard count K can change between runs.
##   * Every task file carries session metadata (package versions, host,
##     start/end time) next to the result rows.
## ---------------------------------------------------------------------------

V3_DIR   <- Sys.getenv("V3_DIR", "benchmark/v3")  # env: server runs
BENCH_DIR <- dirname(V3_DIR)

v3_out_dir <- function(study) {
  d <- file.path(V3_DIR, "out", study)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

## Start of a shard process: thread pinning before any torch work.
v3_init_shard <- function() {
  Sys.setenv(OMP_NUM_THREADS = "1", MKL_NUM_THREADS = "1",
             OPENBLAS_NUM_THREADS = "1", VECLIB_MAXIMUM_THREADS = "1",
             R_RANGER_NUM_THREADS = "1")   # ranger (missRanger, mice rf) defaults to 2; from E4b on
  suppressMessages(library(deepImp))
  if (requireNamespace("torch", quietly = TRUE) && torch::torch_is_installed())
    torch::torch_set_num_threads(1L)
  invisible(TRUE)
}

v3_session <- function() {
  pk <- c("deepImp", "torch", "mice", "missRanger", "missForest", "Amelia", "VIM",
          "rMIDAS2", "arrow", "nnet")
  ver <- vapply(pk, function(p) tryCatch(as.character(utils::packageVersion(p)),
                                         error = function(e) NA_character_), "")
  list(R = R.version.string, platform = R.version$platform,
       host = Sys.info()[["nodename"]], packages = ver,
       torch_threads = tryCatch(torch::torch_get_num_threads(), error = function(e) NA))
}

## Run the tasks of shard k of K. `tasks` is a data.frame with a column `id`;
## `fun(task_row)` returns a data.frame of result rows. Task files that already
## exist are skipped.
v3_run_shard <- function(study, tasks, fun, k, K) {
  od <- v3_out_dir(study)
  mine <- tasks$id[(seq_len(nrow(tasks)) - 1L) %% K == k - 1L]   # by position: balanced
  t0 <- Sys.time()
  for (id in mine) {
    f <- file.path(od, sprintf("task_%05d.rds", id))
    if (file.exists(f)) next
    started <- Sys.time()
    rows <- fun(tasks[tasks$id == id, , drop = FALSE])
    saveRDS(list(rows = rows, task = tasks[tasks$id == id, , drop = FALSE],
                 session = v3_session(), started = started, finished = Sys.time()), f)
    cat(sprintf("[%s] shard %d/%d: task %d done (%.1f min elapsed)\n",
                format(Sys.time(), "%H:%M"), k, K, id,
                as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }
  invisible(TRUE)
}

## All task files of a study, row-bound, plus the distinct session records.
v3_collect <- function(study) {
  fs <- list.files(v3_out_dir(study), "^task_\\d+\\.rds$", full.names = TRUE)
  if (!length(fs)) stop("no task files for study ", study)
  objs <- lapply(fs, readRDS)
  rows <- do.call(rbind, lapply(objs, `[[`, "rows"))
  pk <- unique(do.call(rbind, lapply(objs, function(o) o$session$packages)))
  list(rows = rows, n_tasks = length(fs), packages = pk,
       hours = sum(vapply(objs, function(o)
         as.numeric(difftime(o$finished, o$started, units = "hours")), 0)))
}

## Run an expression, return list(value, seconds, error). A failing method
## yields NULL plus the message, so one crash never kills a shard.
v3_timed <- function(expr) {
  t0 <- proc.time()[["elapsed"]]
  val <- tryCatch(expr, error = function(e) structure(conditionMessage(e), class = "v3_err"))
  secs <- proc.time()[["elapsed"]] - t0
  if (inherits(val, "v3_err"))
    return(list(value = NULL, seconds = secs, error = as.character(unclass(val))))
  list(value = val, seconds = secs, error = NA_character_)
}

## Coerce a completed frame back to the column types of a template.
coerce_like <- function(df, template) {
  df <- as.data.frame(df)
  for (j in names(template)) {
    tj <- template[[j]]
    df[[j]] <- if (is.factor(tj)) factor(as.character(df[[j]]), levels = levels(tj))
               else if (is.integer(tj)) as.integer(round(as.numeric(df[[j]])))
               else as.numeric(df[[j]])
  }
  df[names(template)]
}
