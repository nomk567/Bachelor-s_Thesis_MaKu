# ECLS_AIPW.R
# AIPW effect of music lessons outside school in grade 3 (P5MUSIC) on grade-5
# and grade-8 outcomes. Input from ECLS_Cleaning.R; needs aipw_helpers.R.
#
# Designs (built by the cleaning script)
#   main        P5MUSIC -> grade-5/8 outcomes
#   placebo     P5MUSIC -> birth weight, low birth weight, kindergarten BMI
#   placebo_lag P5MUSIC -> grade-1 reading/math; only children without
#               lessons by grade 1, grade-1 tests not in W
#   alt         P6MUSIC (grade 5) -> grade-8 outcomes, grade-3 covariates in W

source("paths.R")
source("aipw_helpers.R")
run_start <- Sys.time()

dataset      <- "ECLS"
in_file      <- ecls_clean
results_root <- results_dir    # -> <results_dir>/ECLS Results/<spec folder>

# ---- Which run ---------------------------------------------------------------
#   main          4 learners, truncation 0.025, main design, robustness values
#   rob_learners  mean + glm, 0.025: learner check, placebo and alternative
#                 treatment
spec <- "main"

learners_main <- c("SL.mean", "SL.glm", "SL.glmnet", "SL.ranger")   # order fixes the
learners_rob  <- c("SL.mean", "SL.glm")                             # random numbers
specs <- list(
  main         = list(sl_libs = learners_main, g_bound = 0.025, designs = "main", sens = TRUE),
  rob_learners = list(sl_libs = learners_rob,  g_bound = 0.025,
                      designs = c("main", "placebo", "placebo_lag", "alt"), sens = FALSE))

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
cluster_var <- "S1_ID"               # base-year school

# Outcome families (sharpened q-values within each family)
outcome_families <- list(
  tests        = c("C6R4MSCL", "C6R4RSCL", "C6R2SSCL", "C7R4MSCL", "C7R4RSCL",
                   "C7R2SSCL", "C6_RMCOMP", "C7_RMCOMP"),
  grades       = c("T6ARSLIT", "T6ARSMAT", "T6ARSSCI", "T7ARSORL", "T7ARSWRT",
                   "T7ARSMAT", "T7ARSSCI"),                         # teacher ratings
  grades_other = c("P7SCHGRD", "P7SCHGRD_A", "C7MTHGD", "C7MTHGD_vtrue",
                   "C7GRDENG", "C7GRDENG_vtrue"),                   # parent/self-reported
  expect       = c("C7HOWFAR", "C7HOWFAR_ba", "P7EXPECT", "P7EXPECT_ba",
                   "P6EXPECT", "P6EXPECT_ba"),
  qualif       = c("G7HONORS_yes", "C7SMADV_yes"),
  behaviour    = c("G7TARDY", "G7TARDY_some", "G7ABSENT", "G7ABSENT_some",
                   "G7WKDONE", "G7WKDONE_low", "C7HRSWRK", "P6OFTDHW",
                   "P7SUSPND_yes", "T6LEARN", "T6CONTRO", "T6EXTERN"),
  personality  = c("C7LOCUS", "C7PLANS", "C7PLANS_top", "C7NOPLAN", "C7NOPLAN_agree"),
  health       = c("P7HSCALE", "P7HSCALE_exc", "P6HSCALE", "P6HSCALE_exc",
                   "C7BMI", "C6BMI"),
  wellbeing    = c("C7SATISF", "C7SATISF_top", "C7SAD", "C7SAD_often", "C7CONCPT"),
  risk         = c("P7FIGHTS", "P7FIGHTS_any"),
  activity     = c("C7EXERCS", "C7EXERCS_5plus"),
  pl_birth     = c("BWEIGHT", "LOWBW"),                             # placebo
  pl_health    = "C2BMI",                                           # placebo
  pl_lag       = c("C4R4RSCL", "C4R4MSCL"))                         # placebo_lag

# Index components = family without the outcomes that only recode or average
# other components (dummies of a score, reading + math composites). "neither"
# outcomes (BMI, homework hours, birth weight) are left out by make_index().
index_drop <- c("C6_RMCOMP", "C7_RMCOMP", "C7HOWFAR_ba", "P7EXPECT_ba", "P6EXPECT_ba",
                "C7SATISF_top", "C7SAD_often", "C7PLANS_top", "C7NOPLAN_agree",
                "G7TARDY_some", "G7ABSENT_some", "G7WKDONE_low", "P7HSCALE_exc",
                "P6HSCALE_exc", "C7EXERCS_5plus", "P7FIGHTS_any")
index_families <- lapply(outcome_families, setdiff, y = index_drop)
# grades index: teacher ratings, math and science merged per grade (add_ms_ratings)
index_families$grades       <- c("T6ARSLIT", "T6ARSMS", "T7ARSORL", "T7ARSWRT", "T7ARSMS")
index_families$grades_other <- NULL   # reported grades: no index

# ---- Merged math/science teacher rating ----------------------------------------
# In grades 5 and 8 each child was rated by EITHER the math OR the science
# teacher. T<g>ARSMS = the available rating, z-standardised within its subject
# with the control group's mean and SD. Index component only (a$index_only);
# the separate math and science ratings stay single outcomes.
add_ms_ratings <- function(a) {
  for (g in c(6, 7)) {
    m  <- paste0("T", g, "ARSMAT")
    s  <- paste0("T", g, "ARSSCI")
    nm <- paste0("T", g, "ARSMS")
    if (!all(c(m, s) %in% a$outcomes)) next          # e.g. grade 5 in the alt design
    ctrl <- a$data$D == 0
    zc <- function(x) (x - mean(x[ctrl], na.rm = TRUE)) / stats::sd(x[ctrl], na.rm = TRUE)
    zm <- zc(a$data[[m]])
    zs <- zc(a$data[[s]])
    a$data[[nm]] <- ifelse(is.na(zm), zs, ifelse(is.na(zs), zm, (zm + zs) / 2))
    a$index_only <- c(a$index_only, nm)
    a$higher[nm] <- "better"
  }
  a
}

# ---- Run -------------------------------------------------------------------------
an <- readRDS(in_file)
slots <- c("data", "covariates", "nominal", "outcomes", "higher")
get_design <- function(d) {
  a <- if (d == "main") an[slots] else an[[d]]
  if (is.null(a)) NULL else add_ms_ratings(a[slots])
}

cfg <- mget(pipeline_settings)
out <- lapply(designs, function(d) estimate_design(get_design(d), d, cfg))
write_exports(out, cfg)
