# NEPS_AIPW.R
# AIPW effect of making music in grade 9 (t34009g > 0, wave 1) on outcomes in
# grades 10-12 and later. Input from NEPS_Cleaning.R; needs aipw_helpers.R.
#
# Designs (built by the cleaning script)
#   main     music in wave 1 -> later outcomes
#   placebo  music in wave 1 -> wave-1 measures (tests, grade-8 grades,
#            aspirations, well-being, Big Five, height in wave 2)
#   lagged   as main, with the wave-1 placebo measures as covariates (value
#            added; without GPA_G8 and HEIGHT_W2)

source("paths.R")
source("aipw_helpers.R")
run_start <- Sys.time()

dataset      <- "NEPS"
in_file      <- neps_clean
results_root <- results_dir    # -> <results_dir>/NEPS Results/<spec folder>

# ---- Which run ---------------------------------------------------------------
#   main          4 learners, truncation 0.025, main and lagged design,
#                 robustness values for main
#   rob_learners  mean + glm, 0.025: learner check and placebo.

spec <- "main"

learners_main <- c("SL.mean", "SL.glm", "SL.ranger", "SL.glmnet")   # order fixes the
learners_rob  <- c("SL.mean", "SL.glm")                             # random numbers
specs <- list(
  main         = list(sl_libs = learners_main, g_bound = 0.025,
                      designs = c("main", "lagged"), sens = TRUE),
  lagged       = list(sl_libs = learners_main, g_bound = 0.025,
                      designs = "lagged", sens = FALSE),
  lagged_glm   = list(sl_libs = learners_rob,  g_bound = 0.025,
                      designs = "lagged", sens = FALSE),
  rob_learners = list(sl_libs = learners_rob,  g_bound = 0.025,
                      designs = c("main", "placebo"), sens = FALSE))
#spec <- "lagged"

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
cluster_var <- NULL                  # no school ID in the data: SEs not clustered

# Outcome families (sharpened q-values within each family); placebo outcomes
# (wave 1) have their own pl_* families
outcome_families <- list(
  tests       = c("MATH12", "READ12", "RMCOMP12", "READ9", "SCI11"),
  grades      = c("GER_G10", "MATH_G10", "GPA_G10", "GER_G12", "MATH_G12", "GPA_G12"),
  expect      = c("ASP_STU_ABI", "EXP_STU_ABI", "ASP_PAR_ABI", "EXP_PAR_ABI"),
  qualif      = "ABITUR",
  behaviour   = "ILLDAYS",                                         # missed school days
  personality = c("BF_EXTRA", "BF_AGREE", "BF_CONSC", "BF_NEURO", "BF_OPEN",
                  "LOC_INT", "LOC_EXT"),
  health      = c("HEALTH", "BMI"),
  wellbeing   = c("LIFESAT", "SELFEST", "SC_SCHOOL", "SC_GERMAN", "SC_MATH"),
  risk        = c("SMOKE_EVER", "ALCOHOL", "DRUNK", "DRUNK_any"),
  activity    = "SPORT",
  pl_tests       = c("MATH9_W1", "SCI9_W1"),
  pl_grades      = c("GER_G8", "MATH_G8", "GPA_G8"),
  pl_expect      = c("ASP_ABI_W1", "EXP_ABI_W1"),
  pl_wellbeing   = c("LIFESAT_W1", "SELFEST_W1", "SC_SCHOOL_W1", "SC_GERMAN_W1",
                     "SC_MATH_W1"),
  pl_personality = c("BF_EXTRA_W1", "BF_AGREE_W1", "BF_CONSC_W1", "BF_NEURO_W1",
                     "BF_OPEN_W1"))
# Index components = family without the outcomes that only recode or average
# other components (composite, grade averages, DRUNK_any) and without the
# parents' expectations. "neither" outcomes (BMI, extraversion) are left out
# by make_index().
index_drop <- c("RMCOMP12", "GPA_G10", "GPA_G12", "GPA_G8", "DRUNK_any",
                "ASP_PAR_ABI", "EXP_PAR_ABI")
index_families <- lapply(outcome_families, setdiff, y = index_drop)
# personality index = Big Five; own locus-of-control index
index_families$personality <- c("BF_EXTRA", "BF_AGREE", "BF_CONSC", "BF_NEURO", "BF_OPEN")
index_families <- append(index_families, list(locus = c("LOC_INT", "LOC_EXT")),
                         after = which(names(index_families) == "personality"))

# ---- Run -------------------------------------------------------------------------
an <- readRDS(in_file)
slots <- c("data", "covariates", "nominal", "outcomes", "higher")
# Big Five directions (the cleaning script codes them all "neither")
bf_direction <- c(BF_EXTRA = "neither", BF_AGREE = "better", BF_CONSC = "better",
                  BF_NEURO = "worse",   BF_OPEN  = "better")
bf_direction <- c(bf_direction, setNames(bf_direction, paste0(names(bf_direction), "_W1")))
get_design <- function(d) {
  a <- if (d == "main") an[slots] else an[[d]]
  if (is.null(a)) return(NULL)
  a <- a[slots]
  hit <- intersect(names(bf_direction), names(a$higher))
  a$higher[hit] <- bf_direction[hit]
  a
}

cfg <- mget(pipeline_settings)
out <- lapply(designs, function(d) estimate_design(get_design(d), d, cfg))
write_exports(out, cfg)
