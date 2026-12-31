# Regenerate the cached console output for the deepImp R Journal article.
#
# The usage chunks in deepImp.Rmd train neural networks on the torch backend, which
# is too heavy for the R Journal / CRAN render machines. Those chunks are shown with
# eval = FALSE (the reader sees the code) and their real output is read back from
# committed files in cache/ by the small cached() helper in deepImp.Rmd. The engine
# and architecture schematics and every table/figure over benchmark results render
# LIVE (base R + committed result files), so they are NOT produced here.
#
# Run this ONCE on a machine with a working torch backend whenever the usage-chunk
# CODE or its expected OUTPUT changes:
#
#   cd paper && PYTORCH_ENABLE_MPS_FALLBACK=1 Rscript precompute.R
#
# Text outputs are written with each line prefixed by "#> " so the article's output
# blocks look like genuine console output; plot data are saved as .rds and drawn live
# in the article. The torch backend is pinned to a single CPU thread; keep the same
# seeds/args as the eval = FALSE chunks in deepImp.Rmd (arch-code, arch-err-code,
# guess-code, mixed-1/mixed-2, mixed-summary-code, mixed-mi-code, coda-1/coda-2).

if (!requireNamespace("knitr", quietly = TRUE)) stop("knitr is required")
if (!requireNamespace("deepImp", quietly = TRUE))
  stop("deepImp must be installed/loadable (the usage chunks call it).")

suppressPackageStartupMessages({library(deepImp); library(mice)})
try(torch::torch_set_num_threads(1L), silent = TRUE)

dir.create("cache", showWarnings = FALSE)
write_cached <- function(file, lines)
  writeLines(paste0("#> ", lines), file.path("cache", file))

## --- deepimp_arch() and its validation (chunks arch-code / arch-err-code) ------
write_cached("arch.txt", capture.output(print(
  deepimp_arch(hidden = c(256, 128, 64), dropout = 0.1, activation = "relu",
               batchnorm = TRUE, optimizer = "adam", learning_rate = 1e-3))))
write_cached("arch_error.txt",
  paste("Error:", tryCatch(deepimp_arch(dropout = 1.2),
                           error = function(e) conditionMessage(e))))

## --- mixed-type usage on boys (chunks guess / mixed-1 / mixed-2 / summary / m) --
data(boys, package = "mice")
write_cached("guesstype.txt", capture.output(print(guessType(boys)$type)))
imp <- impNNet(boys, arch = deepimp_arch_small(), epochs = 100,
               iterations = 10, seed = 1)
write_cached("mixed_print.txt",   capture.output(print(imp)))
write_cached("mixed_summary.txt", capture.output(print(summary(imp))))
completed <- getImputed(imp)
write_cached("mixed_head.txt",    capture.output(print(head(completed))))
saveRDS(imp$info$convergence, "cache/convergence_trace.rds")
## observed and imputed values against age (chunk obsimp): the missingness of boys
## depends on age, so the diagnostic conditions on it
mh <- is.na(boys$hgt); mg <- is.na(boys$gen)
saveRDS(list(num = data.frame(age = boys$age, hgt = completed$hgt, imputed = mh),
             cat = data.frame(age = boys$age, gen = completed$gen, imputed = mg)),
        "cache/obs_vs_imp.rds")
## multiple imputation and pooling (chunk mixed-mi-code)
mi <- impNNet(boys, arch = deepimp_arch_small(dropout = 0), epochs = 100,
              m = 5, draw = "pmm", seed = 1)
fit <- with(as_mids(mi), lm(hgt ~ age + reg))
write_cached("mixed_mi.txt", capture.output(print(
  summary(mice::pool(fit))[, c("term", "estimate", "std.error", "df")])))

## --- compositional usage on chorizonDL (chunks coda-1 / coda-2) ----------------
data(chorizonDL, package = "robCompositions")
x  <- chorizonDL[, c("Ca", "Mg", "Na", "K", "As", "Bi", "S")]
dl <- sapply(x, function(z) min(z[z > 0]))
write_cached("coda_sum.txt", capture.output(print(sum(x == 0))))
impc <- impNNetCoDa(x, dl = dl, label = 0, correction = "truncate",
                    arch = deepimp_arch_small(), epochs = 100, seed = 1)
write_cached("coda_head.txt", capture.output(print(head(getImputed(impc)))))

## --- computational details (chunk sessioninfo) --------------------------------
pkgs <- c("deepImp", "torch", "nnet", "VIM", "robCompositions", "mice", "keras3")
ip <- installed.packages()[, "Version"]
present <- pkgs[pkgs %in% rownames(installed.packages())]
write_cached("sessioninfo.txt",
  c(paste("R version:", paste(R.version$major, R.version$minor, sep = ".")),
    paste("Platform :", R.version$platform), "Packages :",
    paste0("   ", present, " ", ip[present])))

message("Wrote cache/* from a live torch run. Re-render deepImp.Rmd to bake them in.")
