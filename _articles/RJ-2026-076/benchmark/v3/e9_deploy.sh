#!/usr/bin/env bash
# Evaluation v3, E9: deployability (R3.G, R3.5a-b; README § E9). Installs deepImp
# and rMIDAS2, each with its numerical backend, into EMPTY libraries on a
# machine whose R has only the base and recommended packages, by the route the
# package documents, and records steps, wall-clock time, package counts and
# disk use. Binary R packages from the Posit Public Package Manager.
#   bash e9_deploy.sh > e9_deploy.log 2>&1        (Linux; needs R, python3-venv)
set -u
D=${E9_DIR:-$HOME/e9_deploy}; rm -rf "$D"; mkdir -p "$D"/{lib_deepimp,lib_midas2,venvs,config,data,cache}
REPO=${E9_REPO:-https://packagemanager.posit.co/cran/__linux__/noble/latest}
UA='options(HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(), paste(getRversion(), R.version[["platform"]], R.version[["arch"]], R.version[["os"]])))'
t() { local s=$(date +%s.%N); "$@"; echo "ELAPSED $(echo "$(date +%s.%N) - $s" | bc) s"; }
echo "HOST $(uname -srm); $(R --version | head -1); $(python3 --version)"

if [ -z "${E9_SKIP_DEEPIMP:-}" ]; then
echo "== deepImp: step 1, install.packages('deepImp')"
t env R_LIBS_USER="$D/lib_deepimp" Rscript --vanilla -e "$UA; install.packages('deepImp', lib = '$D/lib_deepimp', repos = '$REPO', quiet = TRUE)"
echo "R packages: $(ls "$D/lib_deepimp" | wc -l); disk: $(du -sm "$D/lib_deepimp" | cut -f1) MB"
echo "== deepImp: step 2, libtorch (CPU build; downloaded on first use otherwise)"
t env R_LIBS_USER="$D/lib_deepimp" CUDA=cpu TORCH_INSTALL=1 Rscript --vanilla -e "library(torch, lib.loc = '$D/lib_deepimp'); if (!torch_is_installed()) install_torch(); cat('torch runtime:', torch_is_installed(), '\n')"
echo "disk incl. libtorch: $(du -sm "$D/lib_deepimp" | cut -f1) MB"
echo "== deepImp: first imputation"
t env R_LIBS_USER="$D/lib_deepimp" Rscript --vanilla -e ".libPaths(c('$D/lib_deepimp', .libPaths())); library(deepImp); d <- iris; set.seed(1); d[sample(150, 30), 1] <- NA; d[sample(150, 30), 5] <- NA; print(impNNet(d, seed = 1))"

fi
echo "== rMIDAS2: step 1, install.packages(c('rMIDAS2', 'arrow', 'reticulate'))"
t env R_LIBS_USER="$D/lib_midas2" Rscript --vanilla -e "$UA; install.packages(c('rMIDAS2', 'arrow', 'reticulate'), lib = '$D/lib_midas2', repos = '$REPO', quiet = TRUE)"
echo "R packages: $(ls "$D/lib_midas2" | wc -l); disk: $(du -sm "$D/lib_midas2" | cut -f1) MB"
echo "== rMIDAS2: step 2, rMIDAS2::install_backend() (Python virtual environment, pip)"
ME="R_LIBS_USER=$D/lib_midas2 WORKON_HOME=$D/venvs R_USER_CONFIG_DIR=$D/config XDG_CONFIG_HOME=$D/config XDG_DATA_HOME=$D/data XDG_CACHE_HOME=$D/cache"
t env $ME Rscript --vanilla -e ".libPaths(c('$D/lib_midas2', .libPaths())); rMIDAS2::install_backend()" 2>&1 | tail -6
if [ ! -x "$D/venvs/midas2_env/bin/python" ]; then
  # The second run (see the log) tried reticulate::install_python() here, the remedy reticulate
  # suggests; it failed to build Python after 470 s. Not repeated: it writes to ~/.pyenv.
  echo "== rMIDAS2: step 2 failed. Step 2c: virtual environment by hand (python3 -m venv; pip install midasverse-midas-api)"
  t bash -c "python3 -m venv '$D/venvs/midas2_env' && '$D/venvs/midas2_env/bin/pip' install --quiet midasverse-midas-api" 2>&1 | tail -4
fi
echo "Python environment: $(du -sm "$D/venvs" | cut -f1) MB (+ $(du -sm "$D/data" 2>/dev/null | cut -f1) MB Python installation); Python packages: $(ls "$D"/venvs/*/lib/python*/site-packages 2>/dev/null | grep -c dist-info)"
echo "== rMIDAS2: first imputation (starts the local server)"
t env $ME Rscript --vanilla -e ".libPaths(c('$D/lib_midas2', .libPaths())); library(rMIDAS2); d <- iris; set.seed(1); d[sample(150, 30), 1] <- NA; d[sample(150, 30), 5] <- NA; v <- file.path('$D/venvs', 'midas2_env'); start_server(venv = v, port = 8990L, max_wait = 240L); f <- midas_fit(d, seed = 1L, venv = v); str(midas_transform(f, m = 1L, data = d, venv = v)[[1]]); stop_server()" 2>&1 | tail -12

echo "== recursive dependencies (CRAN, hard dependencies, without base and recommended)"
Rscript --vanilla -e "$UA; ap <- available.packages(repos = '$REPO'); br <- rownames(installed.packages(priority = c('base', 'recommended'))); for (p in c('deepImp', 'rMIDAS2', 'rMIDAS', 'mice', 'missRanger', 'missForest', 'VIM', 'Amelia', 'torch')) { if (!p %in% rownames(ap)) { cat(p, 'not on CRAN\n'); next }; d <- tools::package_dependencies(p, ap, recursive = TRUE)[[1]]; cat(sprintf('%-11s %s: %d\n', p, ap[p, 'Version'], length(setdiff(d, br)))) }"
echo "TOTAL disk: deepImp $(du -sm "$D/lib_deepimp" 2>/dev/null | cut -f1) MB; rMIDAS2 R library $(du -sm "$D/lib_midas2" | cut -f1) MB + Python $(du -sm "$D/venvs" "$D/data" 2>/dev/null | cut -f1 | paste -sd+ | bc) MB"
rm -rf "$D"
