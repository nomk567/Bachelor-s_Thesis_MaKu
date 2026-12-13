# SOEP_AIPW.R
# AIPW effect of making music (youth questionnaire, jl0074) on tests, grades,
# expectations, personality, life goals and leisure. Input from SOEP_Cleaning.R;
# needs aipw_helpers.R.
#
# Designs (built below; treatment `treat` unless stated)
#   ext      main design: base set (without bula_ew) + father + household at
#            age 5 + frame (state, sample, track recommendation)
#   base     base set: child, mother, household
#   early    only characteristics fixed early (birth, age 5) + frame
#   rob      ext + parental care, help, conflict and school contact
#   placebo  ext covariates -> birth weight, low birth weight, preterm birth
#   alt      treat_school (jl0143, music at school), ext covariates
suppressPackageStartupMessages(library(haven))
source("paths.R")
source("aipw_helpers.R")
run_start <- Sys.time()

dataset      <- "SOEP"
in_file      <- soep_clean
results_root <- results_dir    # -> <results_dir>/SOEP Results/<spec folder>

# ---- Which run ---------------------------------------------------------------
#   main          4 learners, truncation 0.025, ext design, robustness values
#   rob_learners  mean + glm, 0.025, all designs: learner check, covariate
#                 sets, placebo and alternative treatment
spec <- "main"

learners_main <- c("SL.mean", "SL.glm", "SL.ranger", "SL.glmnet")   # order fixes the
learners_rob  <- c("SL.mean", "SL.glm")                             # random numbers
specs <- list(
  main         = list(sl_libs = learners_main, g_bound = 0.025, designs = "ext", sens = TRUE),
  rob_learners = list(sl_libs = learners_rob,  g_bound = 0.025,
                      designs = c("ext", "base", "early", "rob", "placebo", "alt"),
                      sens = FALSE))

s <- use_spec(specs, spec)
sl_libs      <- s$sl_libs
g_bound      <- s$g_bound
designs      <- s$designs
sens_designs <- if (s$sens) "ext" else character(0)    # robustness values
out_file     <- file.path(results_root, paste(dataset, "Results"), s$folder,
                          paste0(dataset, "_01_main.csv"))

# ---- Settings (identical in all four scripts) --------------------------------
k_split <- 5
seed    <- 20261106
index_types     <- c("icw", "klm")   # ICW = main index, KLM = appendix
index_min_share <- 0.5               # index NA if < 50% of its components observed

# ---- Dataset-specific settings ------------------------------------------------
cluster_var <- "mpid"                # SE clustered by mother

# ---- 1. Data -----------------------------------------------------------------
d <- as.data.frame(zap_labels(read_dta(in_file)))
cat("Rows in", in_file, ":", nrow(d), "\n")
d <- d[!is.na(d$treat), ]                 # missing covariates: indicator method
d$k_by  <- d$k_gebjahr - round(mean(d$k_gebjahr, na.rm = TRUE))   # centred birth year
d$k_by2 <- d$k_by^2

# ---- 2. Covariate sets  -----------------------
base_cov <- c("k_female", "k_by", "k_by2", "k_mig", "firstborn", "num_sib",
              "m_agebirth", "m_mig", "m_edu_low", "m_edu_high",
              "z_m_consc", "z_m_extra", "z_m_agree", "z_m_open", "z_m_neuro",
              "m_cult_monthly", "m_music_monthly",
              "lhinc", "lhinc2", "hgroom", "books_gt50", "books_gt200",
              "regtyp", "bula_ew")
father_cov <- c("no_father_id", "f_agebirth", "f_mig",
                "z_f_consc", "z_f_extra", "z_f_agree", "z_f_open", "z_f_neuro")
age5_cov <- c("z_m6_isei", "m6_fulltime", "m6_parttime",
              "f6_edu_low", "f6_edu_high", "z_f6_isei", "f6_fulltime", "f6_parttime",
              "e_lhinc", "e_lhinc2", "e_single", "e_roompp")
frame_cov <- c("bula", "k_psample", "rec_real", "rec_gym", "rec_none")
rob_extra <- c("par_care", "par_nohelp", "par_conflict",
               "p_evening", "p_office", "p_visit", "p_involved")
nominal_all <- c("regtyp", "bula_ew", "bula", "k_psample")

ext_cov   <- c(setdiff(base_cov, "bula_ew"), father_cov, age5_cov, frame_cov)
early_cov <- c("k_female", "k_by", "k_by2", "k_mig", "firstborn", "num_sib",
               "m_agebirth", "m_mig", "no_father_id", "f_agebirth", "f_mig",
               "m6_edu_low", "m6_edu_high", age5_cov, "regtyp", frame_cov)
rob_cov   <- c(ext_cov, rob_extra)

# ---- 3. Outcomes and direction -------------------------------------------------
outcomes <- c("analog", "matrize", "rechenz", "cog_total",
              "g_jl0152", "g_jl0154", "g_jl0156", "gpa",
              "y_consc", "y_open", "y_agree", "y_extra", "y_neuro",
              "tv_freq", "tv_daily", "read_freq", "read_daily",
              "aim_degree", "aim_abitur", "p_job", "p_success")
placebo_outcomes <- c("b_weightb", "b_lowbw", "b_preterm")

# grades: 1 = sehr gut -> lower = better
higher_is_worse   <- c("g_jl0152", "g_jl0154", "g_jl0156", "gpa", "y_neuro",
                       "b_lowbw", "b_preterm")
higher_is_neither <- c("y_extra", "tv_freq", "tv_daily", "b_weightb")
higher_of <- function(v) {
  h <- setNames(rep("better", length(v)), v)
  h[v %in% higher_is_worse]   <- "worse"
  h[v %in% higher_is_neither] <- "neither"
  h
}

# Outcome families (sharpened q-values within each family; SOEP has
# no outcome for qualif, behaviour and health)
outcome_families <- list(
  tests       = c("analog", "matrize", "rechenz", "cog_total"),   # cognitive tests
  grades      = c("g_jl0152", "g_jl0154", "g_jl0156", "gpa"),
  expect      = c("aim_degree", "aim_abitur"),
  personality = c("y_consc", "y_open", "y_agree", "y_extra", "y_neuro"),
  lifegoals   = c("p_job", "p_success"),
  leisure     = c("tv_freq", "tv_daily", "read_freq", "read_daily"),
  pl_birth    = c("b_weightb", "b_lowbw", "b_preterm"))           # placebo
# Index components = family without the total test score, the grade average
# and the dummies of a score in the same family. "neither" outcomes are left
# out by make_index().
index_drop <- c("cog_total", "gpa", "aim_abitur", "tv_daily", "read_daily")
index_families <- lapply(outcome_families, setdiff, y = index_drop)

# Keeps the variables that exist and are not empty; warns about the others.
present <- function(v, what) {
  ok <- v %in% names(d)
  ok[ok] <- vapply(v[ok], function(x) any(!is.na(d[[x]])), logical(1))
  if (any(!ok))
    warning(what, " not in the data or empty, skipped: ", paste(v[!ok], collapse = ", "))
  v[ok]
}
# placebo outcomes must never be covariates
stopifnot(!any(placebo_outcomes %in% c(rob_cov, early_cov, base_cov)))

# ---- 4. Designs ------------------------------------------------------------------
make_design <- function(treat_var, cov, out) {
  stopifnot(treat_var %in% names(d))
  dd <- d[d[[treat_var]] %in% c(0, 1), , drop = FALSE]
  dd$D <- as.integer(dd[[treat_var]])
  cov <- present(cov, "Covariates")
  out <- present(out, "Outcomes")
  list(data = dd, covariates = cov, nominal = intersect(nominal_all, cov),
       outcomes = out, higher = higher_of(out))
}
design_spec <- list(
  ext     = list("treat",        ext_cov,   outcomes),
  base    = list("treat",        base_cov,  outcomes),
  early   = list("treat",        early_cov, outcomes),
  rob     = list("treat",        rob_cov,   outcomes),
  placebo = list("treat",        ext_cov,   placebo_outcomes),
  alt     = list("treat_school", ext_cov,   outcomes))

get_design <- function(nm) {
  if (nm == "alt" && !"treat_school" %in% names(d)) {
    message("treat_school not in the data -- design 'alt' skipped")
    return(NULL)
  }
  x <- design_spec[[nm]]
  a <- make_design(x[[1]], x[[2]], x[[3]])
  if (length(a$outcomes) == 0) {
    message("Design '", nm, "': no outcomes in the data -- skipped")
    return(NULL)
  }
  cat("\nDesign", nm, "| treatment:", x[[1]], "\n")
  a
}

# ---- 5. Run ------------------------------------------------------------------------
cfg <- mget(pipeline_settings)
out <- lapply(designs, function(nm) estimate_design(get_design(nm), nm, cfg))
write_exports(out, cfg)
