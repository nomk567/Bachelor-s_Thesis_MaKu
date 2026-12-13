# Replication code: Do the Estimated Positive Effects of Making Music Replicate? Doubly Robust Estimates and Partial Conjunction Tests for Academic Performance, Cognitive Skills, Well-Being and Life Outcomes

<!-- TODO: thesis title, name, university, year -->
Code for the bachelor thesis "&lt;Do the Estimated Positive Effects of Making Music Replicate? Doubly Robust Estimates and Partial Conjunction Tests for Academic Performance, Cognitive Skills, Well-Being and Life Outcomes&gt;" (&lt;2026&gt;). AIPW estimates (Super Learner,
5-fold cross-fitting) of the effect of musical activity in NELS:88, ECLS-K, NEPS SC4 and SOEP.

## 1. Data

The data cannot be shared here.

| Survey | Access | Files used |
|---|---|---|
| NELS:88 | <[https://nces.ed.gov/onlinecodebook](https://nces.ed.gov/datalab/onlinecodebook/session/codebook/5c1a4baf-9dd3-41f3-ae03-ae7363505069)> → download as CSV  → Download NELS 1988-92 v1.0 CSV Dataset| `nels_88_92_stmeg_v1_0.csv` |
| ECLS-K:1998-99 | <[https://nces.ed.gov/onlinecodebook](https://nces.ed.gov/datalab/onlinecodebook/session/codebook/7dfcb720-53d9-4545-bd6e-b3518445e06e)> → download as CSV → Download ECLSK 1998-99 v1.0 CSV Dataset | `ECLSK_98_99_K8_CHILD_v1_0.csv` |
| NEPS SC4 | data use agreement with LIfBi, <https://www.neps-data.de>; version &lt;16.0.0&gt;, doi:&lt;10.5157/NEPS:SC4:16.0.0&gt; | `SC4_NEPScomp_{Demography,Resources,Personality,Competency,LearningEnv}_1-0-0.dta` |
| SOEP | data use agreement with the SOEP research data centre; SOEP-Core v41 EU edition, [doi:10.5684/soep.core.v41eu](https://doi.org/10.5684/soep.core.v41eu) | Stata files of `soepdata/` |

Folder layout:
```
<data_dir>/
├── nels_88_92_stmeg_v1_0.csv
├── ECLSK_98_99_K8_CHILD_v1_0.csv
├── NEPS/    # SC4 .dta files
└── SOEP/    # content of soepdata/ (incl. raw/)
```

## 2. Software

R 4.6.1 with AIPW 0.6.9.3, SuperLearner 2.0.42, glmnet 5.1, ranger 0.18.0, plus dplyr, haven, vctrs:
```r
install.packages(c("AIPW", "SuperLearner", "glmnet", "ranger", "dplyr", "haven", "vctrs"))
```
Other versions can change the estimates slightly (seed fixed at 20261106).

## 3. Setup

Set `data_dir` and `work_dir` in **`paths.R`** (or in your own `paths_local.R`, which overrides it)
and run all scripts with the repository folder as working directory.

## 4. Running

1. **Cleaning** (any order): `NELS_Cleaning.R`, `ECLS_Cleaning.R`, `NEPS_Cleaning.R`, `SOEP_Cleaning.R`
   → cleaned files in `work_dir`.
2. **Estimation**: run each `*_AIPW.R` once with `spec <- "main"` and once with
   `spec <- "rob_learners"`; `NELS_AIPW.R` also with `spec <- "rob_trunc"`. A `main` run takes
   several hours per survey.
3. **`partial_con_tests.R`**: partial conjunction tests across the surveys (needs the `main` runs).
4. **`summary_stats.R`**: descriptive tables (needs the `main` runs; `spec` must be `"main"` in all
   four AIPW scripts).

## 5. Output

Results go to `<results_dir>/<DATASET> Results/<spec>_<n>learners_g<bound>/`:

| File | Content |
|---|---|
| `_00_run_info` | settings and package versions |
| `_01_main` | effects per outcome (`ate`, `se`, CI, `p`, `q_sharp`) |
| `_02_sample` | sample sizes, missing outcomes |
| `_03_balance` | standardised mean differences before/after weighting |
| `_04_overlap` | propensity score distribution |
| `_05_indices`, `_05_index_components` | summary indices (ICW, KLM) |
| `_06_sens` | robustness values (`main` only) |
| `_08_desc_*` | summary statistics |

PCT results go to `<results_dir>/PCT Results/`. `ate` is in SD units of the outcome; `ate_raw` in
original units (risk difference for binary outcomes). Indices are oriented so that higher = better.
