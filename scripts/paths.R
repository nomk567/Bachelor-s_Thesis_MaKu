# paths.R
# All folders and file names used by the scripts. Every script runs
# source("paths.R"), so the working directory must be the repository folder.
#
# To replicate: set data_dir and work_dir below (results_dir can stay as it is).
# Your own paths can instead go into a file paths_local.R next to this one: it
# is read at the end and overrides the values here, and .gitignore keeps it out
# of the repository.

# ---- Folders -----------------------------------------------------------------
data_dir    <- "path/to/data"   # raw data, layout as in README section 1
work_dir    <- "path/to/work"   # cleaned analysis files (microdata: never commit)
results_dir <- "results"        # result tables; relative = inside the repository

# ---- Your own paths (optional, not in the repository) ---------------------------
if (file.exists("paths_local.R")) source("paths_local.R")

# ---- Raw data (change only if your downloads are named differently) -----------
nels_raw <- file.path(data_dir, "nels_88_92_stmeg_v1_0.csv")
ecls_raw <- file.path(data_dir, "ECLSK_98_99_K8_CHILD_v1_0.csv")
neps_dir <- file.path(data_dir, "NEPS")   # SC4 .dta files
soep_dir <- file.path(data_dir, "SOEP")   # SOEP-Core v41eu soepdata folder

# ---- Cleaned analysis files: written by *_Cleaning.R, read by *_AIPW.R ----------
nels_clean <- file.path(work_dir, "nels_analysis.rds")
ecls_clean <- file.path(work_dir, "ecls_analysis.rds")
neps_clean <- file.path(work_dir, "neps_analysis.rds")
soep_clean <- file.path(work_dir, "soep_analysis.dta")
soep_log   <- file.path(work_dir, "soep_cleaning.log")   # "" = no log file

# ---- Checks ----------------------------------------------------------------------
if (!dir.exists(data_dir))
  stop("data_dir not found: ", data_dir, " -- set it in paths.R")
dir.create(work_dir,    recursive = TRUE, showWarnings = FALSE)
dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)
