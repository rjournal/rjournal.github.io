# deepImp: evaluation scripts and results (R Journal 2026-82, revised version)

Everything the article reports in its sections "Case studies" and "Evaluation", and the
censoring-rule and installation studies, is scripted here and ran with **deepImp 1.2.0 from
CRAN**.

- `v3/README.md` is the record of the evaluation: design of every study, the expectations written
  down before each run, the run commands and machines, and every outcome against the
  expectations, including the ones that were not met.
- `v3/*.R`, `v3/run.sh`: one script per study on a sharded runner (`common.R`), all methods behind
  one interface (`methods.R`). Set the environment variable `V3_DIR` to the path of `v3/` (the
  default assumes the working directory is the root of this bundle).
- `v3/e*_results.rds`: results of each study (summaries and raw rows); `v3/*_summary.log`: the
  printed tables.
- `v3/paper_results.rds`: the compact tables the article renders from, written by
  `v3/paper_tables.R`. Rendering the article needs only this file and `cache/`, no deep-learning
  backend, and takes about a minute.
- `mixed_metrics.R`, `mixed_data_gen.R`, `coda_data_gen.R`, `case_scaling*`: helper files of the
  previous version that the v3 scripts source or read (data generators, and the 1.1.0 timings
  used in the comparison of versions).

The studies need the CRAN packages listed in `../_Rpackages.txt`; rMIDAS2 additionally needs its
Python backend (see `v3/e9_deploy.sh` for the steps we used). Full reruns take about 600
core-hours; every script accepts a smaller number of replicates through environment variables
(see the header of each script).
