# NELS_AIPW.R
# AIPW effect of school band, orchestra or choir in grade 10 (F1S41BA) on
# grade-12 outcomes. Input from NELS_Cleaning.R; needs aipw_helpers.R.
#
# Designs (built by the cleaning script)
#   main     F1S41BA -> grade-12 outcomes (grade-8 music in W)
#   placebo  F1S41BA -> grade-8 science/history scores and smoking, students
#            without music in grade 8
#   alt      BYP60B (music classes outside school, grade 8) -> grade-12 outcomes

source("paths.R")
source("aipw_helpers.R")
run_start <- Sys.time()

dataset      <- "NELS"
in_file      <- nels_clean
results_root <- results_dir    # -> <results_dir>/NELS Results/<spec folder>

# ---- Which run ---------------------------------------------------------------
#   main          4 learners, truncation 0.025, main design, robustness values
#   rob_learners  mean + glm, 0.025: learner check, placebo and alternative
#                 treatment
#   rob_trunc     mean + glm, 0.01, main design (the only dataset where the
#                 mean + glm fit has propensity scores below 0.025)
spec <- "main"

learners_main <- c("SL.mean", "SL.glm", "SL.glmnet", "SL.ranger")   # order fixes the
learners_rob  <- c("SL.mean", "SL.glm")                             # random numbers
specs <- list(
  main         = list(sl_libs = learners_main, g_bound = 0.025, designs = "main", sens = TRUE),
  rob_learners = list(sl_libs = learners_rob,  g_bound = 0.025,
                      designs = c("main", "placebo", "alt"), sens = FALSE),
  rob_trunc    = list(sl_libs = learners_rob,  g_bound = 0.01,  designs = "main", sens = FALSE))

s <- use_spec(specs, spec)
sl_libs      <- s$sl_libs
g_bound      <- s$g_bound
designs      <- s$designs
sens_designs <- if (s$sens) "main" else character(0)   # robustness values
out_file     <- file.path(results_root, paste(dataset, "Results"), s$folder,
                          paste0(dataset, "_01_main.csv"))

# ---- Settings (identical in all four scripts) --------------------------------
k_split <- 5
seed    <- 20261106
index_types     <- c("icw", "klm")   # ICW = main index, KLM = appendix
index_min_share <- 0.5               # index NA if < 50% of its components observed

# ---- Dataset-specific settings ------------------------------------------------
cluster_var <- "SCH_ID"              # base-year school

# Outcome families (sharpened q-values within each family)
outcome_families <- list(
  tests     = c("F22XMSTD", "F22XRSTD", "F22XSSTD", "F22XCOMP"),
  grades    = "F2RGPA",
  expect    = c("F2S67A", "F2S67A_vhigh"),                         # college chances
  qualif    = c("F2S44B_took", "F2S44C_took", "F2S60A", "F2S60A_2plus"),  # SAT, ACT, applications
  behaviour = c("F2S9A", "F2S9A_7plus", "F2S9B", "F2S9B_any", "F2S9C",
                "F2S9C_7plus", "F2S24C", "F2S24C_often"),
  risk      = c("F2S80", "F2S80_smokes", "F2S81B", "F2S81B_any", "F2S82",
                "F2S82_any", "F2S83B", "F2S83B_any"),              # substance use
  lifegoals = c("F2S67F", "F2S67F_vhigh"),                         # happy family life
  pl_tests  = c("BY2XSSTD", "BY2XHSTD"),                           # placebo
  pl_risk   = c("BYS43", "BYS43_smokes"))                          # placebo
# Index components = family without the outcomes that only recode or average
# other components (dummies of a score, the composite F22XCOMP)
index_drop <- c("F22XCOMP", "F2S67A_vhigh", "F2S67F_vhigh", "F2S60A_2plus",
                "F2S9A_7plus", "F2S9B_any", "F2S9C_7plus", "F2S24C_often",
                "F2S80_smokes", "F2S81B_any", "F2S82_any", "F2S83B_any",
                "BYS43_smokes")
index_families <- lapply(outcome_families, setdiff, y = index_drop)

# ---- Run -------------------------------------------------------------------------
an <- readRDS(in_file)
slots <- c("data", "covariates", "nominal", "outcomes", "higher")
get_design <- function(d) {
  a <- if (d == "main") an[slots] else an[[d]]
  if (is.null(a)) NULL else a[slots]
}

cfg <- mget(pipeline_settings)
out <- lapply(designs, function(d) estimate_design(get_design(d), d, cfg))
write_exports(out, cfg)
