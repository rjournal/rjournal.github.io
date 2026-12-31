# Evaluation v3 (round 3, Phase E)

Runs from the **installed deepImp 1.2.0** (CRAN, 2026-11-14), never from source. Plan and
priorities: `../../submission_RJournal3/REVISION_PLAN.md` § 7.2. Older round-2 scripts in `..` stay
untouched; the old pilots are in `../pilots/`.

## Layout

| File | Role |
|---|---|
| `common.R` | E0: shard runner (one task file per (cell, rep), resumable), session metadata, timing with error capture, `coerce_like()` |
| `methods.R` | E0/E2: every method behind `impute_<method>(x, m, seed)`, `METHODS` table with kind (mi / point / single) |
| `run.sh` | Launcher: waits for AC power, `caffeinate`, K shards, then the summary |
| `e4_design.R`, `e4_coverage.R` | E4 inference and coverage |
| `e4_truth.rds` | Monte Carlo truth of the E4 estimands (2e6 rows per DGP) |
| `e4b_design.R`, `e4b_strong.R`, `e4b_diag.R` | E4b (interactions and curvature) and its diagnostic |
| `e4s_sandwich.R` | E4s: the nl500 cell of E4 again, with model-based and sandwich intervals |
| `e1_design.R`, `e1_core.R` | E1 + E2: design factors and competitors, reduced core grid, E3 metrics |
| `e1x_ext.R` | E1x: 50 % rate, tail-MAR, heavy categorical missingness, n = 5000, tuned neural arms |
| `e6_scaling.R`, `e6_old_new.R` | E6: runtime and scaling; threads; 1.2.0 against 1.1.0 |
| `e11_real.R` | E11: boys and NHANES, mask and recover plus an inference exhibit |
| `e7_sens.R`, `e5_seeds.R` | E7 sensitivity and E5 seed variability of deepImp's point mode |
| `e8_coda.R` | E8: the three censoring rules of `impNNetCoDa()` |
| `e9_deploy.sh`, `e9_deploy.log` | E9: clean-library installation of deepImp and rMIDAS2 |
| `paper_tables.R`, `paper_results.rds` | The compact tables and figure data the article reads |
| `out/` | Task files and logs (gitignored); `e*_results.rds` next to the scripts are the summaries |

Run, e.g. (6 of 10 cores, so the Mac stays usable):
`E4_REPS_LIN2000=50 nohup bash paper/benchmark/v3/run.sh e4_coverage.R 6 > paper/benchmark/v3/out/logs/e4_run.log 2>&1 &!`

Interrupting a run:

- **Stop** (clean timings): `pkill -f run.sh; pkill -f "e4_coverage.R run"`. Finished tasks are
  kept; the task each shard was working on is lost. Restart with the same command (same K or
  another): finished tasks are skipped.
- **Pause** (nothing lost): `pkill -STOP -f "e4_coverage.R run"`, resume with
  `pkill -CONT -f "e4_coverage.R run"`. The `seconds` of tasks running during the pause include
  it; drop or rerun those tasks before reading runtimes.
- Progress: `ls paper/benchmark/v3/out/e4 | wc -l` (task files done) and the shard logs in
  `out/logs/`. An interim summary is safe while shards run: `Rscript paper/benchmark/v3/e4_coverage.R summary`.

## Conventions

- One `Rscript` per shard, one torch thread (and BLAS/OMP thread) per process. Timings are taken
  under full load with K shards and are comparable within a study, not across machines.
- Method settings are package defaults (decision D4). deepImp: 1.2.0 defaults throughout
  (`deepimp_arch()`, GLM offset, batch `"auto"`, patience 10; point mode 3 sweeps with warm
  starts; draw mode 5 fixed sweeps, bootstrap per replicate). mice: defaults with `maxit = 10`.
  missRanger: PMM k = 5, 100 trees, m seeds. Amelia: factors as `noms`. rMIDAS2 0.2.0:
  defaults with z-scored numeric input (W0.2 smoke test); one Python server per shard on port
  8700 + k. missForest, VIM kNN/IRMI: defaults. missRanger without PMM (E1): defaults (500 trees).
- A failing method writes a row with its error message and no estimates; summaries report the
  failure counts.

## E4 Inference and coverage (R2.G1, R3.2)

**Data.** Eight variables: `y` (numeric outcome), `x1`, `x2` (numeric), `x3` (binary), `x4`
(3-level nominal), `w` (count), `b` (binary outcome), `z` (auxiliary proxy of `y`, `x3` and `b`).
DGP `lin`: linear/additive on the link scale. DGP `nl`: the same variables with nonlinear and
interaction terms (`x1²`, `sin(1.5 x1)`, `x1·x2`, `x1·x3`). Analysis models are the same for both:
`lm(y ~ x1 + x2 + x3 + x4)` and `glm(b ~ x1 + x2 + x3, binomial)`; under `nl` they are
misspecified and the estimands are their population projections.

**Missingness.** MAR, 30 % per incomplete variable: `y`, `x1`, `w` driven by `z`; `x3`, `b` driven
by `x2`; `x4` MCAR 10 %. `x2` and `z` stay complete. About 14 % of the rows are complete, so
complete-case analysis is both biased and inefficient.

**Estimands (6).** β_x1, β_x3yes (lm); γ_x1, γ_x3yes (glm); mean of `y`; P(x4 = c). Truth by
Monte Carlo on 2e6 rows per DGP (`e4_truth.rds`).

**Cells.** `lin500`, `nl500` (200 reps each) and `lin2000` (50 reps, decided 2026-11-17; checks that the draw-mode
bias stays at mice's level as n grows). m = 10, Rubin's rules via `mice::pool()`.

**Arms.** full data and complete cases (references); deepImp draw mode PMM and normal; deepImp
point replicates pooled naively (R3.2) and a single point imputation with naive CIs; mice;
missRanger-PMM MI; Amelia; rMIDAS2; missForest single imputation with naive CIs.

**Outputs.** Bias (with MCSE), RMSE, 95 % coverage (MCSE ≈ 1.5 pp at 200 reps), mean CI width,
FMI, seconds per completion set; NRMSE/PFC of completed frame 1 as the link to E1.

**Expectations written down before the runs (2026-11-16).**

1. deepImp PMM and normal draws cover within 2 MCSE of 0.95 on all six estimands in `lin500`
   and `lin2000`, with bias within 2 MCSE of mice's (Pilots A4/S1).
2. Naively pooled point replicates under-cover, most visibly on the regression coefficients
   (between-replicate variance comes from retraining only); single imputations under-cover more.
3. In `nl500`, mice (linear conditional models) is biased on at least one coefficient of the
   misspecified analysis models; deepImp's draw modes have smaller absolute bias there.
4. Complete-case analysis is biased on `mean_y` and the `lm` coefficients in both DGPs.

Whatever the outcome, every arm and cell is reported (incl. failures).

## E4b Inference for interactions and curvature ("nl_strong")

**Added 2026-11-18, after E4 and declared as an addition.** E4 is reported unchanged; in its
`nl500` cell deepImp PMM showed no advantage over mice. Two reasons: the nonlinearity in E4's `nl`
DGP adds little predictive signal at its noise level (the MLP correction stops after 3-5 epochs at
n = 500 and 2000; the untrained GLM state wins in 8 % / 0.6 % of the fits), and the misspecified
analysis models make even full-data CIs under-cover (0.83 on β_x1).

**Design.** Same variables and MAR 30 % deletion as E4 (`ampute_e4`). The outcome models carry
strong terms at a higher signal-to-noise ratio: `y` has `1.0·x1·x3yes + 0.5·x1²` (residual sd 0.7),
`b` has `0.8·x1·x2` on the logit scale. The analysis models contain exactly these terms and are
correctly specified, so complete-data CIs are valid:
`lm(y ~ x1 * x3 + I(x1^2) + x2 + x4 + w)` and `glm(b ~ x1 * x2 + x3, binomial)`.
Estimands: β_x1:x3yes = 1.0, β_x1² = 0.5, β_x1 = 1.0, γ_x1:x2 = 0.8, γ_x1 = 0.7, mean of `y`
(Monte Carlo truth in `e4b_truth.rds`). Cells `s2000` (100 reps) and `s5000` (50 reps). Arms as in
E4 plus **mice with `method = "rf"` and `"cart"`** (tree-based FCS), the fair competitors for this
regime.

**Expectations written down before the runs (2026-11-18).**

1. mice with defaults (linear conditional models) attenuates the three nonlinear coefficients
   towards 0, with coverage clearly below 0.90 on them in both cells, falling with n.
2. deepImp's draw modes have a smaller absolute bias than mice defaults on all three nonlinear
   coefficients, and coverage ≥ 0.90 on them in `s5000`.
3. mice-rf, mice-cart and missRanger-PMM attenuate less than mice defaults but under-cover
   (tree imputations are known to be under-dispersed); their position relative to deepImp is
   open.
4. On β_x1, γ_x1 and the mean of `y`, the proper MI methods (deepImp draws, mice variants)
   perform alike.

**Run (2026-11-19).** On the Linux server `ol19ns19001` (48 cores, Ubuntu 24.04, R 4.3.3), not the
Mac: 16 shards under `nice -n 10`, one thread per process (torch, BLAS, ranger). Library
`~/deepimp-v3/Rlib` (Posit binaries; deepImp 1.2.0, torch 0.17.0 with CPU libtorch, VIM 7.3.1,
arrow 26.0.1), MIDAS2 venv `~/.virtualenvs/midas2_env` (midasverse-midas 0.3.1, torch 2.14.1+cpu).
E4b runtimes are therefore comparable within E4b only. Scripts in `~/deepimp-v3/benchmark/v3`:

    cd ~/deepimp-v3/benchmark/v3
    E4B_REPS_2000=100 E4B_REPS_5000=50 R_LIBS=$HOME/deepimp-v3/Rlib \
      nohup bash run.sh e4b_strong.R 16 > out/logs/e4b_run.log 2>&1 &
    ls out/e4b | wc -l                         # progress (150 tasks)
    pkill -STOP -f "e4b_strong.R" / pkill -CONT -f "e4b_strong.R"   # pause / resume
    pkill -f run.sh; pkill -f "e4b_strong.R"; pkill -f midas2_api    # stop

Fetch: `rsync -a matthias@ol19ns19001:deepimp-v3/benchmark/v3/e4b_results.rds paper/benchmark/v3/`.

**Outcome (run finished 2026-11-20 01:09, 150/150 tasks, no failures, 177 core-hours).** Against
the expectations above:

1. Met. mice defaults: bias −0.45 / −0.09 / −0.32 on β_x1:x3, β_x1², γ_x1:x2 (s2000), coverage
   0.00 / 0.26 / 0.01, falling to 0.00 / 0.08 / 0.00 in s5000.
2. Partly. deepImp PMM has a smaller absolute bias than mice on all three in both cells (s5000:
   −0.18 / −0.04 / −0.10 vs −0.44 / −0.08 / −0.32); deepImp normal does not on β_x1² (−0.19). The
   coverage target fails: PMM in s5000 0.12 / 0.46 / 0.86. Point replicates pooled naively are
   nearly unbiased on β_x1:x3 (−0.01, coverage 0.98) but biased on γ_x1 (+0.16, coverage 0.46).
3. Partly. mice-cart attenuates less than mice defaults on all three and under-covers; mice-rf
   does not (β_x1² −0.24); missRanger-PMM in between. deepImp PMM is on a par with mice-cart
   (better on β_x1:x3 and γ_x1:x2, slightly worse on β_x1²).
4. Not met. Main effects differ: deepImp PMM covers β_x1, γ_x1 and mean y (0.84-0.96), mice
   defaults under-cover β_x1 (0.63 / 0.18, bias +0.09), mice-rf is biased on β_x1 (−0.24) and
   mean y (−0.20), deepImp normal on β_x1 (−0.12, coverage 0.02 in s5000).

Runtime per completion set (m = 10, 16 shards, shared server): deepImp draws 25 / 36 min, mice
7 / 13 s, mice-rf 43 / 119 s.

## E4b-diag Why the PMM draws attenuate β_x1:x3 (diagnostic, added 2026-11-20)

Not a reported study; it localises the E4b gap between draw mode (β_x1:x3 bias −0.24 in s2000)
and point mode (−0.05). Draw mode differs from point mode in three ways: (i) bootstrap fits,
(ii) no warm starts across sweeps, so every fit starts from the GLM offset (linear, no interaction)
with a zero MLP correction that stops after a few epochs (point mode accumulates training over the
sweeps: best epoch 6, then 4, for y), (iii) the predictors of every fit carry the draws of the
previous fits. Script `e4b_diag.R`, cell s2000 of E4b with the same data and seeds, PMM, m = 10,
16 reps (MCSE of the bias ≈ 0.012). Arms: `pmm_noboot` (i), `pmm_warm` (ii; warm fits get patience
2), `pmm_noboot_warm` (i + ii), `pmm_patience` (ii: patience 50, fresh fits), `pmm_twostage` (iii:
per replicate a point chain, then one PMM sweep on bootstrap fits whose predictors are the point
imputations). Baselines (`deepimp_pmm`, `deepimp_point_pooled`, `mice_cart`) are read from
`e4b_results.rds` for the same reps. Every row also carries the mean best / total epochs of the
fits of y.

Reading: an arm whose β_x1:x3 bias is near the point-mode value names the cause. If none closes the
gap, the cause lies elsewhere (e.g. PMM donor matching on a predictive mean that is itself
attenuated). Budget ≈ 32 core-hours, ≈ 2 h on 16 shards of ol19ns19001.

    E4BD_REPS=16 R_LIBS=$HOME/deepimp-v3/Rlib nohup bash run.sh e4b_diag.R 16 > out/logs/e4b_diag_run.log 2>&1 &
    pkill -u matthias -f "[e]4b_diag.R --args run"    # stop

**Outcome (run 2026-11-20 22:30 to 2026-11-21 00:47, 80/80 tasks, no failures, 34.8 core-hours).**
Results in `e4b_diag_results.rds`, table in `e4b_diag_summary.log`. Paired differences in the
β_x1:x3 estimate against `deepimp_pmm` (same 16 reps, mean ± paired SE; bias of `deepimp_pmm`
−0.234, of point mode −0.038):

| arm | Δ β_x1:x3 | Δ γ_x1:x2 | y fit: best / total epochs |
|---|---|---|---|
| `pmm_noboot` (i) | +0.030 ± 0.005 | +0.015 ± 0.008 | 6.6 / 16.6 |
| `pmm_warm` (ii) | +0.025 ± 0.007 | +0.032 ± 0.006 | 1.6 / 5.2 |
| `pmm_noboot_warm` (i + ii) | +0.041 ± 0.005 | +0.051 ± 0.009 | 2.1 / 5.7 |
| `pmm_patience` (ii, patience 50) | −0.015 ± 0.005 | −0.012 ± 0.006 | 4.5 / 54.5 |
| `pmm_twostage` (iii) | +0.077 ± 0.009 | +0.080 ± 0.013 | 7.1 / 17.1 |
| `deepimp_point_pooled` | +0.196 ± 0.017 | +0.231 ± 0.022 | |

Reading:

1. No single arm closes the gap. All three mechanisms are real (paired t ≥ 3.7) but small:
   bootstrap 15 %, missing warm starts 13 %, both together 21 %, draws in the predictors 39 % of
   the 0.20 gap on β_x1:x3; the same order on γ_x1:x2. β_x1² barely moves (all |Δ| ≤ 0.01).
2. Training length is not the cause. Patience 50 trains about three times as many epochs, the best
   epoch is still 4-5, and it attenuates slightly more.
3. The largest share is (iii): fits trained on predictors that carry draws learn a weaker
   interaction (errors in variables), whereas point imputations act like regression calibration.
4. About 60 % of the gap remains with point predictors (twostage −0.157 vs point −0.038). The most
   likely remainder is the draw of `x1` itself: `y` and `x1` are deleted by the same driver `z`,
   so many rows lack both, and the conditional of `x1` given `y` and `x3` is not a location shift
   of its mean (the y-model holds `x1·x3` and `x1²`). Draws around a predictive mean (PMM donors or
   normal noise) do not carry that structure; normal draws attenuate more than PMM in E4b
   (−0.30 vs −0.24). Not tested here.
5. The point-mode value is not a benchmark for proper MI: naive pooling of point replicates is
   nearly unbiased on the interactions but biased on γ_x1 (+0.14, coverage 0.75) with wider
   intervals (coverage 1.00 on β_x1:x3). Its small interaction bias is partly the
   regression-calibration effect of imputing conditional means, not correct uncertainty.

Consequence for the paper: report the E4b interaction under-coverage as a limitation of the draw
modes, with mechanism (iii) and the joint-missingness explanation; do not change the 1.2.0
defaults on the strength of a 21-39 % gain. A two-stage draw (point chain, then one draw sweep)
is a candidate for a later release, not for this revision.

## E4s The nl500 cell with sandwich standard errors (decided 2026-11-19)

**Why.** Under the `nl` DGP the analysis models of E4 are misspecified, so their model-based
standard errors are too small: the full data cover β_x1 at 0.83 in E4's `nl500`, and every arm of
that cell can only be read relative to this reference. Robust standard errors give valid intervals
for the projection estimands. E4 stays as reported; E4s is the same cell again, because E4 did not
store its imputations.

**Design.** `e4s_sandwich.R`: data, deletion and method seeds of E4 `nl500` (200 reps, m = 10, the
same arms). Every arm gets both interval types from the same completed frames: `se = "model"` as
in E4, and `se = "sandwich"` with the HC3 covariance (`sandwich::vcovHC`) for the `lm` and the
`glm`. Pooling is Rubin's rules with the Barnard-Rubin degrees of freedom (`mice::pool.scalar`),
which is what `mice::pool()` does in E4.

**Checks before the run (2026-11-23).**

- Full data, 2000 reps (`Rscript e4s_sandwich.R fullcheck`): coverage of β_x1 is 0.847 with the
  model-based and 0.946 with the sandwich interval; the other five estimands lie at 0.94-0.96 with
  both.
- Reps 1-2 with the deterministic arms (full, complete cases, mice, missRanger-PMM, Amelia,
  missForest): the `model` rows equal E4's `nl500` rows to machine precision.

**Expectation written down before the run (2026-11-23).** With sandwich intervals the full data and
the proper MI arms whose bias on β_x1 is within 2 MCSE of zero cover it within 2 MCSE of 0.95. The
ranking of the arms by bias is that of E4 (same imputations for the deterministic arms). Arms that
are biased on β_x1 in E4 (complete cases, missRanger-PMM) still under-cover.

**Run.** About 57 core-hours (E4 timings on the Mac: 17 min per task).

    E4S_REPS=200 R_LIBS=$HOME/deepimp-v3/Rlib nohup bash run.sh e4s_sandwich.R 16 > out/logs/e4s_run.log 2>&1 &
    pkill -u matthias -f "[e]4s_sandwich.R --args run"; pkill -u matthias -f midas2_api    # stop

**Outcome (run 2026-11-23 18:49 to 2026-11-24 00:43 on `ol19ns19001`, 200/200 tasks, no failures,
89.1 core-hours).** Results in `e4s_results.rds`, table in `e4s_sandwich_summary.log`. Coverage of
β_x1 (MCSE 0.02-0.03):

| arm | bias (in MCSE) | model-based | sandwich |
|---|---|---|---|
| full data | +0.027 (3.5) | 0.830 | 0.930 |
| complete cases | −0.182 (17) | 0.655 | 0.790 |
| deepImp PMM | −0.031 (3.8) | 0.815 | 0.905 |
| deepImp normal | −0.004 (0.5) | 0.840 | 0.910 |
| deepImp point, pooled | +0.164 (17) | 0.490 | 0.645 |
| mice | −0.050 (5.9) | 0.825 | 0.905 |
| missRanger-PMM | −0.118 (14) | 0.700 | 0.810 |
| Amelia | −0.027 (3.2) | 0.810 | 0.885 |
| rMIDAS2 | −0.064 (7.5) | 0.780 | 0.885 |
| missForest, single | +0.029 (3.4) | 0.685 | 0.850 |

Against the expectation:

- Met for the full data (0.930) and for deepImp normal, the only MI arm without bias on β_x1
  (0.910, exactly 2 MCSE below 0.95). The other MI arms carry a bias of 3-8 MCSE and reach
  0.885-0.905.
- The biased arms still under-cover (complete cases 0.79, missRanger-PMM 0.81, pooled point
  replicates 0.645).
- The other five estimands move by at most 0.02 with the sandwich; their model-based standard
  errors were adequate.
- The `model` rows of full data, complete cases, mice and Amelia equal E4's to machine precision.
  missRanger-PMM and missForest differ slightly from the Mac run (bias by at most 0.008), so they
  are not bit-reproducible across the two machines.

Reading for the paper: the low coverage of β_x1 in E4's `nl500` came from the model-based standard
errors, not from the imputations. With sandwich intervals deepImp PMM, deepImp normal and mice
stand at 0.905-0.910 against 0.930 for the full data. E4's conclusion for this cell is unchanged:
deepImp PMM has no advantage over mice here; that needs the stronger nonlinearity of E4b.

## E1 + E2 Design factors and competitors, reduced core grid (R2.1-R2.3, R3.1, R3.4)

**Scope (priorities of 2026-11-16).** The reduced core of the plan's E1 and E2: two DGPs, three
mechanisms, two rates, two sample sizes, every competitor at its defaults. Left for the full grid:
rate 50 %, the plasmode DGP, tail-MAR and heavy-categorical deletion (Pilot B has both), n = 5000,
mixgb, and the equal-budget tuning arm for the two neural methods (D4).

**Data** (`e1_design.R`).

- `lin`, linear-latent: the round-2 design without the copula package and with fixed margins. Ten
  columns from a latent normal vector with exchangeable correlation 0.6: four continuous, two
  counts (Poisson quantiles), two binary and two four-level nominal columns (thresholded).
- `nl`, smooth nonlinear with interactions: Pilot B's generator, unchanged, on fresh seeds. Eight
  columns: `x4 = sin(1.5 x1) + 0.5 x2²`, `x5 = x1·x2 + 0.5 x3`, a binary `c1` with logit
  `1.5 x1·x3 − 0.5 x2`, a three-level `c2` from logits with `x3²` and `x1·x3`, and `y` with
  `0.5 x1·c1`.

Two columns stay complete in each DGP (`cont1`, `cont2`; `x1`, `x3`); the other eight and six are
deleted.

**Deletion**, at 10 % or 30 % per incomplete column (calibrated on the sample).

- MCAR: every cell with the same probability.
- MAR: logistic in a standardised complete column, slope 1. The two complete columns alternate
  over the targets and the sign flips every two targets.
- MNAR: self-masking, logistic in the column's own standardised value (for factors the level
  code), slope 1.

At 30 % only 5-13 % of the rows are complete.

**Cells.** 2 DGPs × 3 mechanisms × 2 rates × n ∈ {500, 2000} = 24 cells, 20 reps each (480 data
sets). The full data of a (DGP, n, rep) are the same in its six mechanism × rate cells.

**Methods (E2).** deepImp point mode (one frame) and draw mode with PMM; mice defaults
(pmm / logreg / polyreg); missRanger (defaults) and missRanger with PMM; missForest; VIM kNN and
IRMI; Amelia; rMIDAS2 0.2.0. The MI methods (deepImp PMM, mice, missRanger-PMM, Amelia, rMIDAS2)
return m = 5 frames and every metric is the mean over the frames. deepImp normal draws and the
tree-based mice variants are in E4/E4b only.

**Metrics (E3)**, on the deleted cells of every incomplete column: NRMSE (RMSE over the sd of the
true column), 1-Wasserstein distance over that sd and the Kolmogorov-Smirnov distance between
imputed and true values (numeric columns); PFC and the total-variation distance between the level
distributions (factors). Per frame: `cor_mae`, the mean absolute difference between the correlation
matrices of the completed and the full data (factors dummy-coded). Seconds per method. The results
file holds the cell means with their MCSE, the same per column, and the raw rows.

**Hypotheses written down before the runs (2026-11-23).**

1. `lin`: no method class has a structural advantage. deepImp point lies within 5 % of the best
   point imputer's NRMSE in every `lin` cell (its heads start from the GLM) and is not
   consistently first.
2. `nl`: deepImp point has the lowest mean NRMSE of all methods in every `nl` cell and a lower
   NRMSE than missRanger in at least 80 % of the data sets (Pilot B: 29 of 30). The gain sits in
   `y`, `x5` and `c1`, the interaction columns, and not in the smooth `x4`.
3. Data volume: the lead over missRanger in `nl` holds at both n. It does not grow with n (Pilot
   B: 11 % at n = 500, 7 % at n = 2000 under MCAR); the trees catch up.
4. Draws against conditional means (R3.2): deepImp PMM, mice, missRanger-PMM and Amelia have a
   higher NRMSE and PFC than the point imputers in every cell, and a lower Wasserstein and
   total-variation distance and a lower `cor_mae`. In particular deepImp PMM against deepImp
   point.
5. Mechanism: the three best methods by NRMSE are the same under MCAR and MAR. Under MNAR the
   errors of every method rise and no method corrects for it.
6. Rate: the errors of every method rise from 10 % to 30 %; deepImp's lead in `nl` holds at 30 %.
7. rMIDAS2 at its defaults has a higher NRMSE than missRanger and deepImp point in every cell
   (W0.2, Pilot B).
8. Runtime: deepImp point is one to two orders of magnitude slower than missRanger and missForest,
   draw mode slower again.

Whatever the outcome, every method and cell is reported (incl. failures).

**Smoke test (2026-11-23, Mac, 4 shards, 1 rep of 4 cells, study `e1_smoke`, not kept).** All ten
methods ran without failure. Minutes per task: 3.6-4.0 at n = 500 and 7.6-9.4 at n = 2000, of
which deepImp PMM (m = 5) takes 3-8 min and deepImp point 9-27 s.

**Run.** About 50 core-hours at the Mac's timings (480 tasks); more on the server, whose cores are
slower. The server library needs `sandwich` for E4s only.

    E1_REPS=20 R_LIBS=$HOME/deepimp-v3/Rlib nohup bash run.sh e1_core.R 16 > out/logs/e1_run.log 2>&1 &
    ls out/e1 | wc -l                                                    # progress (480 tasks)
    pkill -u matthias -f "[e]1_core.R --args run"; pkill -u matthias -f midas2_api    # stop

Fetch: `rsync -a matthias@ol19ns19001:deepimp-v3/benchmark/v3/{e1_results.rds,e4s_results.rds} paper/benchmark/v3/`.

**Started 2026-11-23 11:20** on `ol19ns19001` (load 0.7 before the start; `sandwich` 3.1.3 added to
the library; on the server the full-data check and a one-task E1 run with rMIDAS2 passed). E1 and
E4s run back to back in one chain, 16 shards each under `nice -n 10`:

    R_LIBS=$HOME/deepimp-v3/Rlib nohup bash -c "E1_REPS=20 bash run.sh e1_core.R 16 > out/logs/e1_run.log 2>&1; \
      E4S_REPS=200 bash run.sh e4s_sandwich.R 16 > out/logs/e4s_run.log 2>&1" > /dev/null 2>&1 < /dev/null &

Stopping the chain: first `pkill -u matthias -f "[r]un.sh"` (otherwise the next study starts), then
the shard and `midas2_api` lines above. Restarting either command skips the finished tasks.

**Outcome (run 2026-11-23 11:20 to 18:49, 480/480 tasks, no method failure, 96.7 core-hours).**
Results in `e1_results.rds`, table in `e1_core_summary.log`. Against the hypotheses:

1. Met. On `lin` deepImp point, missRanger and missForest are the three best methods in all twelve
   cells and lie within about 4 % of each other. deepImp point is at most 4.2 % behind the best (30 %,
   n = 500), first in four cells (three of them 10 % at n = 2000), second in three and third in
   five; missForest leads the other eight. By PFC, IRMI is best in ten of twelve cells and deepImp
   point ranks second to fifth.
2. Met, except for the column statement. On `nl` deepImp point has the lowest NRMSE and the lowest
   PFC in all twelve cells, and a lower NRMSE than missRanger in 236 of 240 data sets (6-31 % per
   cell). The gain is not confined to the interaction columns: `y` 0.39 against 0.56 and `x5` 0.55
   against 0.75 (n = 500), but also the smooth `x4` 0.59 against 0.69; `c1` PFC 0.25 against 0.30.
3. Met. The lead over missRanger is 17 % at n = 500 and 14 % at n = 2000 (mean over the six cells).
4. Partly.
   - Accuracy: mice, missRanger-PMM and Amelia have a higher NRMSE and PFC than deepImp point
     and both forests in all 24 cells (corrected 2026-11-26: not than kNN, IRMI and rMIDAS2
     everywhere; e.g. IRMI's NRMSE is above that of mice in 19 cells). deepImp PMM is above deepImp point in all 24, but on `nl` it is below
     missForest in five cells and below missRanger in three, and it is among the three best
     methods in every `nl` MNAR cell.
   - Distribution: deepImp PMM is below deepImp point in Wasserstein distance in 18 cells, in KS
     in 23, in total variation in 14 and in `cor_mae` in 21. The clearest case is `lin` at
     n = 2000 under MAR 30 %: Wasserstein 0.070 against 0.178, `cor_mae` 0.015 against 0.042.
     The exceptions are the MNAR cells, where no method reproduces the deleted values'
     distribution.
   - missRanger-PMM and Amelia do not gain on the factors: the total-variation distance of
     missRanger-PMM is above that of every point imputer in all 24 cells, and Amelia's is never
     below the best point imputer's.
   - deepImp PMM against mice: equal on `lin` (NRMSE within 0.01 in every cell; `cor_mae` marginally higher). On
     `nl` deepImp PMM is better in NRMSE, PFC, Wasserstein distance and `cor_mae` in all twelve
     cells (NRMSE 0.53-0.92 against 0.84-1.22).
5. Met. The three best methods are the same under MCAR and MAR in seven of eight (DGP, n, rate)
   strata; in the eighth deepImp PMM replaces missForest. Under MNAR the NRMSE of every method
   rises in every stratum (by at least 9 %). Not anticipated: the forests lose most (45 % on average),
   deepImp point 33 %, deepImp PMM 25 %, so deepImp's lead over missRanger on `nl` is largest
   under MNAR (15-31 %). Self-masking deletes the large values, which forests cannot extrapolate
   to; that explanation is not tested here.
6. Partly. PFC rises from 10 % to 30 % for every method (one exception: rMIDAS2 in one cell). NRMSE does not rise everywhere: in the
   MNAR cells it stays level or falls for most methods (the 10 % that self-masking deletes are a
   more extreme selection than the 30 %; a conjecture), and IRMI's falls in some MCAR/MAR cells
   too. deepImp's lead on `nl` holds at 30 % but halves (21 % at 10 %, 11 % at 30 %).
7. Met. rMIDAS2 has a higher NRMSE than missRanger and deepImp point in all 24 cells (fourth on
   `lin`, ahead of kNN).
8. Partly. deepImp point takes 22-27 s at n = 500 and 41-52 s at n = 2000, which is 7 and 2.3
   times missRanger and 23 and 9 times missForest: one order of magnitude at most, less than
   expected. Draw mode (m = 5) takes 6-18 min, 18 times point mode. Timings under 16 shards on the
   shared server.

**missRanger-PMM on factors (checked 2026-11-26).** missRanger-PMM has the highest total-variation
distance on the factors in every cell (0.12-0.38; missRanger without PMM 0.04-0.35) and a PFC of
0.46-0.57. This is how `missRanger::pmm()` (2.6.1) treats class predictions, not our call: for a
factor it matches on the integer class codes, every cell with the same predicted class is at
distance zero from all observed rows with that prediction, and `FNN::knnx.index()` then returns the
same `k` rows for all of them. All cells with one predicted class therefore draw from the same
five donors. A toy check (observed share of level `b` among rows predicted `a`: 0.08; imputed
share: 0.00 from five donors) and one `nl` data set (PFC / total variation without PMM
0.39 / 0.07; `pmm.k = 5` with 100 trees 0.50 / 0.14, with 500 trees 0.45 / 0.06; `pmm.k = 1`
0.52 / 0.27; `pmm.k = 20` 0.44 / 0.12) confirm it. The arm stays as specified (`pmm.k = 5`, 100
trees, as in the package's multiple-imputation vignette) in E1, E4 and E4b; the paper names the
cause where it reports the arm's factor results.

## E1x Extensions of the core grid (R2.2, R2.3, R3.1, R3.4)

One-at-a-time extensions of E1 (`e1x_ext.R`), with the full data of E1 (same seeds, so each cell
is paired with the E1 cells of its DGP and n).

- **ext**, 12 cells, 20 reps, the ten methods of E1: `mar50` (MAR at 50 %), `tail30` (tail-MAR:
  every target is missing with probability 0.85 where the first complete column exceeds its 70 %
  quantile and 0.06 elsewhere, 30 % overall, so the models must extrapolate into the upper tail;
  Pilot B) and `heavycat` (the factors are missing at 50 % with a logistic probability in the
  second complete column, slope 1.5, the same rows for all factors; the numeric columns MCAR at
  10 %; R3.1), each for DGP {`lin`, `nl`} × n {500, 2000}.
- **big**, 2 cells, 10 reps: MAR 30 % at n = 5000, both DGPs.
- **tune**, 4 cells, 20 reps: the four MAR 30 % cells of E1 again (identical data and deletion)
  with deepImp and rMIDAS2 after an equal-budget light tuning (decision D4). Each method gets a
  2 × 2 grid: deepImp `hidden` {(256, 128, 64), (64, 32)} × `dropout` {0.1, 0}; rMIDAS2
  `dropout_prob` {0.5, 0.2} × `epochs` {75, 200}. Selection: 10 % of the observed cells of the
  incomplete columns are masked once, each configuration imputes that frame, and the one with the
  lowest mean of the per-column NRMSE and PFC on the masked cells is refitted on the data. The
  default arms of the same cells are in E1.

Not run: the plasmode design (E11 covers the real data by mask and recover) and mixgb (same
family as missRanger).

**Hypotheses written down before the runs (2026-11-26).**

1. `mar50`: the errors of every method are above their MAR 30 % values of E1. On `nl` deepImp
   point keeps the lowest NRMSE at both n; its lead over missRanger is smaller than at 30 %
   (11 % in E1).
2. `tail30`: on `nl` the lead of deepImp point over missRanger is larger than under MAR 30 %
   (trees and donors cannot extrapolate). On `lin` deepImp point is the best point imputer or
   within 5 % of it, and ahead of both forests.
3. `heavycat` (R3's hypothesis): on `nl` deepImp point has the lowest PFC of all methods at both
   n. On `lin` it is within 5 % of the best PFC.
4. `big`: at n = 5000 the lead over missRanger on `nl` is still at least 10 %; on `lin` the three
   best methods stay within 4 %.
5. `tune`: tuning moves deepImp's NRMSE by less than 3 % in every cell. rMIDAS2 gains more
   but stays behind missRanger and behind deepImp at its defaults in all four cells.

    E1X_REPS=20 R_LIBS=$HOME/deepimp-v3/Rlib nohup bash run.sh e1x_ext.R 10 > out/logs/e1x_run.log 2>&1 &   # 340 tasks

**Outcome (340 tasks, no failure, 74.1 core-hours; `e1x_results.rds`,
`e1x_ext_summary.log`).** NRMSE of deepImp point / missRanger / missForest, then the PFC of
deepImp point and the best PFC of the other nine methods:

| cell | deepImp point | missRanger | missForest | PFC deepImp | best other PFC |
|---|---|---|---|---|---|
| lin mar50 n500 | 0.872 | 0.768 | 0.760 | 0.448 | 0.416 (missRanger) |
| lin mar50 n2000 | 0.806 | 0.770 | 0.762 | 0.428 | 0.407 (missRanger) |
| nl mar50 n500 | 0.708 | 0.714 | 0.734 | 0.441 | 0.444 (missRanger) |
| nl mar50 n2000 | 0.624 | 0.633 | 0.652 | 0.411 | 0.403 (missRanger) |
| lin tail30 n500 | 0.831 | 0.843 | 0.836 | 0.362 | 0.371 (rMIDAS2) |
| lin tail30 n2000 | 0.794 | 0.843 | 0.853 | 0.353 | 0.366 (missRanger) |
| nl tail30 n500 | 0.948 | 0.905 | 0.917 | 0.391 | 0.410 (missRanger) |
| nl tail30 n2000 | 0.863 | 0.853 | 0.893 | 0.376 | 0.388 (missRanger) |
| lin heavycat n500 | 0.759 | 0.745 | 0.738 | 0.422 | 0.402 (rMIDAS2) |
| lin heavycat n2000 | 0.736 | 0.729 | 0.724 | 0.407 | 0.394 (missRanger) |
| nl heavycat n500 | 0.473 | 0.545 | 0.560 | 0.380 | 0.418 (missRanger) |
| nl heavycat n2000 | 0.447 | 0.485 | 0.495 | 0.342 | 0.374 (missRanger) |
| lin mar30 n5000 | 0.717 | 0.713 | 0.710 | 0.385 | 0.372 (IRMI) |
| nl mar30 n5000 | 0.482 | 0.508 | 0.526 | 0.338 | 0.355 (missForest) |

1. `mar50`: **met.** NRMSE and PFC rise for every method against MAR 30 % (one exception: the
   NRMSE of IRMI). On `nl` deepImp point keeps the lowest NRMSE at both n, 0.8 % and 1.4 % ahead
   of missRanger (10.8 % and 7.4 % at 30 %). Not anticipated: on `lin` it falls 13.4 % (n = 500)
   and 4.6 % (n = 2000) behind missRanger, and at n = 500 also behind rMIDAS2 and kNN. With half
   of every incomplete column missing and a linear signal, the networks at n = 500 are the weakest
   of the four leading point imputers.
2. `tail30`: **not met on `nl`, met on `lin`.** On `nl` deepImp point is 4.8 % (n = 500) and
   1.1 % (n = 2000) behind missRanger in NRMSE while it has the lowest PFC of all methods. On
   `lin` it is the best point imputer at both n, 1.4 % and 5.8 % ahead of missRanger, and has the
   lowest PFC. Extrapolating a linear signal into the unobserved tail works through the GLM
   offset; extrapolating the nonlinear surface does not, and the forests lose less there than
   expected.
3. `heavycat`: **met.** On `nl` deepImp point has the lowest PFC of all ten methods (0.380 and
   0.342; missRanger 0.418 and 0.374) and the lowest NRMSE (13.3 % and 7.9 % ahead of
   missRanger). On `lin` its PFC is 4.8 % (n = 500, best: rMIDAS2) and 3.2 % (n = 2000, best:
   missRanger) above the best.
4. `big`: **not met on `nl`, met on `lin`.** At n = 5000 the lead over missRanger on `nl` is
   5.2 %. Together with E1 (10.8 % at n = 500, 7.4 % at n = 2000) the lead shrinks as n grows:
   the forests catch up with more data. On `lin` deepImp point, missRanger and missForest are
   within 1.0 %.
5. `tune`: **met.** Tuning moves deepImp's NRMSE by +0.4 %, 0.0 %, -0.7 % and -0.3 % (lin500,
   nl500, lin2000, nl2000); the selected configuration is spread over the grid, so no setting
   dominates the default. rMIDAS2 gains 0.4 % and 1.3 % on `lin` and 17.8 % and 19.3 % on `nl`
   (configuration 4, lower dropout and 200 epochs, chosen in 16 and 19 of 20 replicates) and
   stays behind missRanger and behind deepImp at its defaults in all four cells (`nl`, n = 2000:
   0.618 against 0.538 and 0.499).

## E6 Runtime and scaling (R2.4, R3.5c)

`e6_scaling.R`. Data as E1's `lin` DGP, generalised to p columns (40 % continuous, 20 % counts,
20 % binary, 20 % four-level nominal), MCAR 20 % in every column. n ∈ {300, 1000, 3000, 10000}
at p = 10 and p ∈ {10, 25, 50, 100} at n = 1000, three data sets per point. Methods: deepImp
point and draw mode PMM (m = 5), missRanger, missForest, mice (m = 5), rMIDAS2 (m = 5), VIM
kNN; seconds and NRMSE / PFC. Timings on `ol19ns19001` with one thread per process under the
load of the other shards, as in E1.

Two additions on the Mac (one process at a time, idle machine): `e6_scaling.R threads <T>` times
deepImp point on the n-axis data sets with T ∈ {1, 2, 4, 8} torch threads, and `e6_old_new.R`
reruns the six grid points of the round-2 scaling study (`../case_scaling.R`, same data) with
1.2.0 at its defaults next to the 1.1.0 timings stored in `../case_scaling_results.rds`.

**Hypotheses written down before the runs (2026-11-26).**

1. deepImp point grows about linearly in n and more than linearly in p. Its ratio to missRanger
   falls with n (E1: 7 at n = 500, 2.3 at n = 2000) and is below 3 at n = 10000.
2. Draw mode with m = 5 costs 15 to 20 times point mode at every grid point.
3. rMIDAS2 is the fastest of the three neural arms at every grid point.
4. 1.2.0 is at least five times faster than 1.1.0 at every round-2 grid point (the S3 target).
5. One thread is the fastest setting, or within 10 % of it, up to n = 3000.

    E6_REPS=3 MIDAS2_PORT_OFFSET=100 R_LIBS=$HOME/deepimp-v3/Rlib nohup bash run.sh e6_scaling.R 6 > out/logs/e6_run.log 2>&1 &

**Outcome of the two Mac additions (2026-11-26, Apple M1 Max, one process at a time; in
`e6_mac_results.rds`).**

- Hypothesis 4, met. Seconds for one point imputation, 1.1.0 (round 2: small architecture, 50
  epochs) against 1.2.0 at its defaults, same data: n = 300 / 1000 / 3000 at p = 15: 93 → 17,
  279 → 35, 839 → 52 (5.5, 8.1 and 16 times faster); p = 10 / 25 / 50 at n = 1000: 191 → 26,
  455 → 64, 906 → 138 (7.3, 7.1, 6.6 times).
- Hypothesis 5, met and stronger than stated. Seconds at n = 300 / 1000 / 3000 / 10000 (p = 10):
  one thread 11 / 23 / 36 / 47; two 11 / 24 / 41 / 49; four 14 / 30 / 47 / 50; eight 15 / 30 /
  46 / 55. One thread is the fastest setting or within 3 % of it at every size, also at
  n = 10000. The runtime grows far less than linearly in n (a factor 4 for 33 times the rows),
  because the automatic batch size keeps the number of optimiser steps per epoch constant.

**Outcome of the server grid (2026-11-26, 21 tasks, 21.9 core-hours, no failures; in
`e6_results.rds`; timed under the load of ten E1x shards).**

Seconds (means over three data sets); deepImp point / draw mode PMM (m = 5) / missRanger /
missForest / mice (m = 5) / rMIDAS2 (m = 5) / kNN:

| n | p | point | PMM | missRanger | missForest | mice | rMIDAS2 | kNN |
|--:|--:|--:|--:|--:|--:|--:|--:|--:|
| 300 | 10 | 21 | 360 | 2.4 | 1.2 | 2.8 | 2.2 | 0.4 |
| 1000 | 10 | 52 | 918 | 7.6 | 4.5 | 4.7 | 4.4 | 0.7 |
| 3000 | 10 | 80 | 742 | 49 | 16 | 9.8 | 9.6 | 1.7 |
| 10000 | 10 | 94 | 1320 | 201 | 79 | 29 | 31 | 8.3 |
| 1000 | 25 | 133 | 2260 | 21 | 8.1 | 30 | 3.9 | 2.0 |
| 1000 | 50 | 280 | 4650 | 62 | 26 | 159 | 4.9 | 3.9 |
| 1000 | 100 | 622 | 12700 | 158 | 92 | 906 | 7.3 | 9.1 |

- Hypothesis 1, partly met. In n the growth is far below linear (a factor 4.4 for 33 times the
  rows), not "about linear" as written. In p it is about proportional (a factor 12 from p = 10 to
  p = 100; forests about 20, mice 193). The ratio to missRanger falls with n as expected: 9.1,
  6.8, 1.6 and 0.47 at n = 300, 1000, 3000 and 10000. At n = 10000 point mode is faster than
  missRanger and close to missForest.
- Hypothesis 2, met at five of the seven grid points. Draw mode costs 17, 18, 9, 14 times point
  mode along n and 17, 17, 20 times along p; at n = 3000 and 10000 it is cheaper than expected.
  In absolute terms draw mode at p = 100 takes 3.5 hours for five imputations.
- Hypothesis 3, met. rMIDAS2 is the fastest neural arm at every grid point and nearly flat in p
  (4.4 s at p = 10, 7.3 s at p = 100).
- Not anticipated: accuracy. Along n, the NRMSE of point mode goes from 6 % above missRanger
  (n = 300) to 2 % below (n = 10000). Along p at n = 1000 it falls behind: 0.741 / 0.708 / 0.722 /
  0.817 at p = 10 / 25 / 50 / 100 against 0.741 / 0.674 / 0.646 / 0.647 for missRanger and
  0.794 / 0.721 / 0.679 / 0.677 for rMIDAS2. The forests and the joint autoencoder gain from
  additional columns, the per-column networks do not, and at p = 100 point mode is 26 % behind
  missRanger. Wide tables with few rows per predictor are outside the range in which the
  defaults are competitive; this goes into the article as a limit (runtime section, discussion).

## E11 Real data (R2.G2)

`e11_real.R`. `mice::boys` (n = 748, 9 variables, 24 % genuinely missing) and the NHANES subset
of round 2 (educational version, deduplicated by ID, columns with at most 50 % missing, fixed
subsample of n = 2500). Ordered factors are passed as plain factors to every method. Mask and
recover: 10 % of the observed cells deleted completely at random on top of the genuine
missingness, 10 mask replicates per data set, the ten methods of E1, scored on the deleted cells
with the E3 metrics (no correlation error: the full data are incomplete). Inference exhibit, one
run per data set without extra deletion: m = 10, Rubin-pooled coefficients with 95 % intervals for
`lm(hgt ~ age + reg)` and `glm(I(gen >= G4) ~ age + hgt)` (boys), `lm(BPSysAve ~ Age + BMI +
Gender)` and `glm(Diabetes ~ Age + BMI + Gender)` (NHANES), from deepImp PMM and normal, mice,
missRanger-PMM, Amelia and rMIDAS2, next to the complete cases and the single imputations of
deepImp point and missForest with naive intervals. There is no truth for these coefficients; the
exhibit shows whether the methods agree.

**Hypotheses written down before the runs (2026-11-26).**

1. deepImp point is within 5 % of the lowest NRMSE on both data sets (round 2 with 1.1.0: 0.28
   against 0.27 on boys, 0.71 against 0.69 on NHANES).
2. deepImp PMM has a higher NRMSE and a lower Wasserstein distance than deepImp point on both.
3. rMIDAS2 has a higher NRMSE than missRanger and deepImp point on both.
4. For every coefficient of the inference exhibit, the deepImp PMM estimate lies inside the 95 %
   interval of mice and vice versa.

    E11_REPS=10 MIDAS2_PORT_OFFSET=100 R_LIBS=$HOME/deepimp-v3/Rlib nohup bash run.sh e11_real.R 6 > out/logs/e11_run.log 2>&1 &

**Outcome (22 tasks, no failure, 20.1 core-hours; 10 mask replicates per data set and one
inference task each).**

| Method | boys NRMSE | boys PFC | boys Wasserstein | NHANES NRMSE | NHANES PFC | NHANES Wasserstein |
|---|---|---|---|---|---|---|
| deepImp point | 0.263 | 0.507 | 0.091 | 0.678 | 0.353 | 0.253 |
| missForest | 0.273 | 0.509 | 0.108 | 0.686 | 0.340 | 0.326 |
| missRanger | 0.296 | 0.509 | 0.116 | 0.705 | 0.347 | 0.350 |
| deepImp PMM | 0.315 | 0.540 | 0.087 | 0.909 | 0.436 | 0.092 |
| rMIDAS2 | 0.591 | 0.520 | 0.254 | 0.879 | 0.426 | 0.419 |
| mice | 0.390 | 0.540 | 0.101 | 0.988 | 0.446 | 0.103 |

1. Met. deepImp point has the lowest NRMSE of the ten methods on both data sets (boys 0.263
   against 0.273 for missForest, NHANES 0.678 against 0.686). Its PFC is level with the forests;
   the lowest PFC is IRMI's on boys (0.484) and missForest's on NHANES (0.340).
2. Met. PMM draws raise the NRMSE (0.315 and 0.909) and lower the Wasserstein distance (boys 0.087
   against 0.091, NHANES 0.092 against 0.253).
3. Met. rMIDAS2 has the highest NRMSE of all methods on boys (0.591) and lies behind both forests
   and deepImp point on NHANES (0.879).
4. Met. For all 13 coefficients of the four models the deepImp PMM estimate lies inside the 95 %
   interval of mice and the mice estimate inside that of deepImp PMM. The models with a heavily
   incomplete variable separate multiple from single imputation: coefficient of `hgt` in the boys
   logistic model 0.049 (-0.025, 0.123) from deepImp PMM, 0.066 (0.004, 0.128) from mice, 0.061
   (-0.002, 0.123) from the complete cases, against 0.150 (0.094, 0.206) from one point-mode
   completion and 0.132 (0.077, 0.186) from one missForest completion.

Runtime per call (server, one thread per shard): deepImp point 86 s (boys) and 206 s (NHANES),
deepImp PMM with m = 5 31 and 47 minutes, the forests 3 to 62 s.

## E7 Sensitivity (R3.6)

`e7_sens.R`. deepImp point mode, one setting changed at a time around the 1.2.0 defaults, on the
E1 cells `lin_mar30_n500` and `nl_mar30_n500` (same data and deletion) and on boys with 10 % of
the observed cells masked (as E11), 10 data sets each, the same seed for every variant.

- Architecture: `hidden` (64, 32), (64), (512, 256, 128) against the default (256, 128, 64);
  `dropout` 0 and 0.3 (default 0.1); batch normalisation off; GLM offset off.
- Optimisation: learning rate 1e-4 and 1e-2 (default 1e-3); plateau schedule; weight decay 1e-4
  and 1e-2; batch size 32 and 128 (default `"auto"`); patience 3 and 25 (default 10); warm starts
  off.
- Starting values: mean and hot deck (default kNN).
- Sweeps: 1, 2, 3, 5 and 10 with the stopping rule switched off (`eps = 1e-12`); sweep 0 is the
  kNN start itself.

Output: NRMSE and PFC with the paired difference to the default (and its standard error),
seconds, sweeps run and the median epochs per fit.

**Hypotheses written down before the runs (2026-11-26).**

1. Sweeps (R3.6): the first sweep brings most of the gain over the kNN start; from sweep 3 on
   NRMSE and PFC change by less than 2 %, and ten sweeps are not better than three.
2. On `lin` no setting except the GLM offset changes the NRMSE by more than 3 %; without the
   offset it is worse.
3. On `nl` capacity matters: the two smaller architectures are worse than the default, the larger
   one is not better by more than 2 %. Learning rate 1e-4 is worse at patience 10.
4. Starting values, batch size, the schedule and weight decay 1e-4 stay within 2 % everywhere.
5. Patience 25 costs time without a gain above 2 %.

    E7_REPS=10 R_LIBS=$HOME/deepimp-v3/Rlib nohup bash run.sh e7_sens.R 10 > out/logs/e7_run.log 2>&1 &

**Outcome (`ol19ns19001`, 2026-11-26 13:14 to 14:1x, 30/30 tasks, no failure, 8.6 core-hours).**
Results in `e7_results.rds`, table in `e7_sens_summary.log`. Change of the NRMSE against the
default in percent (lin / nl / boys); the paired standard error of these changes is 0.6-1.4 %,
so changes below about 3 % are noise. The variant `sweeps_3` differs from the default only in the
switched-off stopping rule and deviates by -0.4 / -2.6 / +0.8 %.

1. Partly. The first sweep brings the whole gain over the kNN start (NRMSE 0.92 → 0.58 on `nl`,
   0.42 → 0.27 on boys, 0.81 → 0.71 on `lin`). On `nl` and boys nothing changes afterwards (all
   sweeps within 2.4 % of each other), and ten sweeps are not better than three. On `lin`, not
   anticipated, the NRMSE rises with every sweep: 0.705 (1), 0.726 (2), 0.739 (3), 0.750 (5),
   0.772 (10). One sweep is 5.0 % better than the default there (6 SE). On `nl` one sweep has a
   higher PFC than the default (0.377 against 0.361, 2 SE). The chain does not converge to a
   better point; between one and three sweeps there is no consistent winner.
2. Partly. On `lin` no setting moves the NRMSE by more than 3 % (largest: `hidden = 64` -2.8 %).
   Without the GLM offset it is not worse there (-0.3 %); on boys it is 6.0 % worse.
3. Not met. Capacity does not matter on `nl`: (64, 32) -1.9 %, (64) +1.7 %, (512, 256, 128)
   -1.4 %. Learning rate 1e-4 is not worse (-2.1 %) at 2.3 times the runtime.
4. Not met for the starting values, met for the rest. Mean start: +0.2 / -6.2 / +2.9 %; hot
   deck: -1.3 / -3.9 / +19.3 %. Batch size, schedule and weight decay stay within 2.6 %.
5. Partly. Patience 25 doubles the runtime (1.9-2.1 times) and gains 3.5 % on `nl`, nothing
   elsewhere.

Further: on `nl` dropout 0 (-3.4 %), no batch normalisation (-3.5 %) and no warm starts (-4.6 %,
at 2.3 times the runtime) are better than the default; none of them is on the other two data
sets. Runtime only: weight decay doubles it (1.8-2.0 times; the optimiser path with decay is
slower), batch size 128 halves it (0.37-0.54), patience 3 gives 0.55-0.68, no batch normalisation
0.68-0.75. Median epochs per fit: 15-23 in a first sweep, 2-5 in later (warm) sweeps.

Reading for the paper: the defaults are robust in the sense that no single change helps on all
three data sets; architecture size is irrelevant in the range tested; the starting values and
the number of sweeps are the settings that move results, in data-dependent directions. The
default of three sweeps is not supported over one sweep; this is reported, and the default stays
as released in 1.2.0.

## E5 Seed variability (R3.3)

`e5_seeds.R`. The first 20 data sets of the E1 cells `lin_mar30_n500` and `nl_mar30_n500`
(same data and deletion), each imputed with 10 seeds by deepImp point, missRanger and missForest.
A one-way random-effects decomposition splits the variance of NRMSE and PFC into the part between
data sets and the part between seeds within a data set. The pairwise claims of E1 get paired
tests with Holm's adjustment in the analysis script (`paper_tables.R`); E1's 20 replicates per cell are
independent data sets, each with its own deletion pattern and seed.

**Hypotheses written down before the runs (2026-11-26).**

1. For deepImp point the seed accounts for less than 25 % of the variance of NRMSE in both cells;
   its seed standard deviation is larger than that of the forests.
2. On `nl` deepImp point is below missRanger for all ten seeds in at least 90 % of the data sets.
   On `lin` the sign depends on the seed in a large share of the data sets.

    E5_DATASETS=20 E5_SEEDS=10 R_LIBS=$HOME/deepimp-v3/Rlib nohup bash run.sh e5_seeds.R 10 > out/logs/e5_run.log 2>&1 &

**Outcome (`ol19ns19001`, 2026-11-26, 40/40 tasks, no failure, 3.1 core-hours).** Results in
`e5_results.rds`, table in `e5_seeds_summary.log`.

1. Partly. Seed share of the variance of the NRMSE of deepImp point: 22 % (`lin`), 27 % (`nl`);
   of the PFC 35 % and 26 %. Its seed standard deviation of the NRMSE is 0.017-0.019, against
   0.031 between data sets and 0.004-0.006 for the two forests (seed share 2-4 %).
2. Partly. On `nl` deepImp point is below missRanger in 97 % of the 200 (data set, seed) pairs
   and below missForest in all of them; all ten seeds agree in 70 % of the data sets, not 90 %.
   On `lin` (in this cell deepImp is 3.8 % behind missRanger on average) it is below missRanger
   in 10 % of the pairs, and all seeds agree in half of the data sets.

## E8 Censoring rules of impNNetCoDa() (R2.6)

`e8_coda.R`, on the Mac (needs robCompositions). No competitor rerun. The block design of Templ
(2021) (`../coda_data_gen.R`, 10 parts, n = 200, 20 compositions); per part the values below its
10 %, 30 % or 50 % quantile are rounded to zero, with the quantile as the detection limit.
`correction` = `"truncate"`, `"expectation"`, `"none"` at the package defaults otherwise.
Measures on the replaced cells: the share of imputed values above their detection limit, the
geometric mean of imputed over true value, the ratio of the standard deviations of the log
values; over all parts the mean absolute error of the variation matrix, and the mean Aitchison
distance between imputed and true rows that had zeros.

**Hypotheses written down before the runs (2026-11-26).**

1. `"truncate"` and `"expectation"` leave no imputed value above its limit (up to round-off);
   `"none"` leaves a share above it that grows with the rate.
2. `"truncate"` piles imputed values at the limit: imputed over true above 1 and the smallest
   spread of the three rules. `"expectation"` lies below the limit, closer to the true level.
3. The variation-matrix error differs little between the rules at 10 % and more at 50 %, where
   `"expectation"` is the best of the three.

    E8_REPS=20 bash run.sh e8_coda.R 4 > out/logs/e8_run.log 2>&1

**Outcome (Mac, 2026-11-26 13:26 to 13:33, 60/60 tasks, no failure, 0.5 core-hours).** Results in
`e8_results.rds`, table in `e8_coda_summary.log`.

| rate | rule | above limit | at limit | imputed / true | SD ratio | variation error | Aitchison distance |
|---|---|---|---|---|---|---|---|
| 10 % | truncate | 0.00 | 0.54 | 1.13 | 1.02 | 0.76 | 0.17 |
| | expectation | 0.00 | 0.00 | 1.04 | 0.98 | 0.78 | 0.11 |
| | none | 0.86 | 0.00 | 1.86 | 1.14 | 0.84 | 0.66 |
| 30 % | truncate | 0.00 | 0.80 | 1.33 | 0.83 | 0.96 | 0.54 |
| | expectation | 0.00 | 0.00 | 1.17 | 0.91 | 0.86 | 0.41 |
| | none | 0.92 | 0.00 | 2.34 | 0.88 | 1.17 | 1.38 |
| 50 % | truncate | 0.00 | 0.85 | 1.50 | 0.65 | 1.17 | 0.98 |
| | expectation | 0.00 | 0.00 | 1.34 | 0.69 | 1.08 | 0.86 |
| | none | 0.95 | 0.00 | 2.58 | 0.87 | 1.36 | 1.99 |

1. Met. No imputed value above its limit with `"truncate"` and `"expectation"`; with `"none"`
   86 %, 92 % and 95 %. That share is far larger than expected: the networks see only observed
   values, all above the limit, and do not extrapolate below it.
2. Partly. `"truncate"` sets 54-85 % of the imputed values exactly at the limit and imputes
   13-50 % too high; `"expectation"` lies below the limit and 4-34 % too high. The spread under
   `"truncate"` is the smallest of the three rules at 30 % and 50 %, not at 10 %.
3. Partly. The variation-matrix error differs little at 10 % (0.76-0.84), but `"truncate"` is
   best there by a small margin; `"expectation"` is best at 30 % and 50 %. Its Aitchison distance
   is the smallest at every rate.

Reading for the paper: censoring is necessary; `"expectation"` is the better rule once rounded
zeros are frequent or ties at the limit matter; all rules impute too high, increasingly with the
rate. At 30 % and 50 % `impKNNa()` fails on these data and the documented fallback to `knn`
starting values takes over (checked on the first composition; none at 10 %).

## E9 Deployability (R3.G, R3.5a-b)

`e9_deploy.sh`, on `ol19ns19001` (Ubuntu 24.04, R 4.3.3 with only the base and recommended
packages in its own libraries, Python 3.12). deepImp and rMIDAS2 are each installed into an empty
R library by the documented route, with binary packages from the Posit Public Package Manager:
`install.packages("deepImp")` plus libtorch (CPU build) for deepImp; `install.packages()` of
rMIDAS2, arrow and reticulate plus `rMIDAS2::install_backend()` (a Python virtual environment
filled by pip) for rMIDAS2. Recorded: steps, wall-clock time, number of R and Python packages,
disk use, and the time of a first imputation. rMIDAS (TensorFlow through reticulate) is described
from its documentation and not installed. Output in `e9_deploy.log`.

**Outcome (2026-11-26, three runs, all in `e9_deploy.log`).**

| | deepImp 1.2.0 | rMIDAS2 0.2.0 |
|---|---|---|
| R packages | 40, 120 MB, 87 s | 31 (with arrow and reticulate), 99 MB, 46-48 s |
| Backend | libtorch 2.8.0 CPU build, 68 s; library then 923 MB | Python virtual environment |
| Documented installer | worked | `rMIDAS2::install_backend()` stopped after 1 s: reticulate accepts no installed Python as a virtualenv starter (the system Python 3.12 has `venv` but no `pip` module) and asks for `sudo apt install python3-venv python3-pip python3-dev` or `reticulate::install_python()` |
| Fallback | | run 2: `reticulate::install_python()` failed to build Python 3.12.16 after 470 s (and wrote to `~/.pyenv`, removed afterwards); run 3: `python3 -m venv` plus `pip install midasverse-midas-api` by hand worked in 62 s |
| Disk of the backend | 803 MB | 5978 MB (65 Python packages; the default PyTorch wheel for Linux carries the CUDA libraries). The environment of the benchmark runs, built with the CPU-only wheel, has 1478 MB; on the Mac (W0.2) 898 MB |
| First imputation (iris with 60 missing cells) | 6.4 s | 5.5 s (includes the start of the server) |

Recursive hard dependencies outside base and recommended packages (CRAN, 2026-11-26): deepImp
39, rMIDAS2 15, mice 52, missRanger 4, missForest 12, VIM 16, Amelia 3, torch 23. rMIDAS is no
longer on CRAN (archived 2026-11-11, "requires archived package 'mltools'").

Reading for the paper: both neural packages carry a runtime of about a gigabyte or more; deepImp's
comes through one R package into the R library, rMIDAS2's is a separate Python stack whose
documented installer did not work on this machine without root. The failure is specific to this
machine's Python setup and has to be reported as such.

## Run record of 2026-11-26 (E1x, E5, E6, E7, E8, E9, E11)

**Smoke tests (Mac, one replicate per study under separate study names, deleted afterwards).** All
arms of E1x (four cells, including a tune cell), E6 (n = 300), E7 (two data sets, eleven
variants), E8 (three rates) and E11 (boys, mask and inference task) ran without a failure. Found
and changed before the runs: E8 counted imputed values a rounding error above the limit as
"above" (23-33 % under `"truncate"`); the measure now uses a relative tolerance of 1e-6 and a
separate share "at the limit".

**Server runs, started 2026-11-26 13:13** on `ol19ns19001` in two chains, 16 shards in total under
`nice -n 10`: chain A with 6 shards (E6, then E11; rMIDAS2 servers on ports 8801-8806 through
`MIDAS2_PORT_OFFSET=100`), chain B with 10 shards (E7, E5, E1x). NHANES 2.1.4 was added to the
server library. Stopping: `pkill -u matthias -f "[r]un.sh"` first, then the shard lines
(`pkill -u matthias -f "[e]1x_ext.R --args run"` etc.) and `pkill -u matthias -f midas2_api`.

**Mac runs, started 2026-11-26 13:12**, one process at a time: `e6_old_new.R`, the thread runs of
`e6_scaling.R`, then E8 with 4 shards.

**Finished.** No task failed in any study.

| Study | Chain | Finished | Core-hours |
|---|---|---|---|
| E7 | B | 2026-11-26 14:08 | 8.6 |
| E5 | B | 2026-11-26 14:28 | 3.1 |
| E6 | A | 2026-11-26 18:12 | 21.9 |
| E1x | B | 2026-11-26 22:19 (started 14:28) | 74.1 |
| E8 | Mac | 2026-11-26 | 0.5 |
| E11 | A | 2026-11-26 23:48 (started 18:12) | 20.1 |

The E11 result file was fetched on 2026-11-27 (the VPN connection of the Mac had dropped during
the night); the article tables were first built from the 20 tasks available at 22:23 and rebuilt
from the complete file.
