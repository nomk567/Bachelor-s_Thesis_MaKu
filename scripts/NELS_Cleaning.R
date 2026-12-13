# nels_01_clean.R
# NELS:88 -- missing codes, treatment, outcomes, analysis sample.
#
# Output: nels_analysis.rds = list(data, covariates, nominal, outcomes, higher,
#                                  placebo, alt, cluster_var)
#   main    : F1S41BA (school music, grade 10) -> grade-12 outcomes
#   placebo : same treatment, outcomes measured in grade 8 (before it):
#             science and history test scores, cigarettes per day. Only
#             students WITHOUT music in grade 8 (no band/orchestra/choir, no
#             music classes outside school), so earlier music cannot explain
#             a difference -> AIPW "effect" should be ~0
#   alt     : alternative treatment BYP60B (parent: child attends music
#             classes outside school, grade 8) -> grade-12 outcomes
#   Each design is a complete list(data, covariates, nominal, outcomes, higher)
#   and can be passed to run_all() directly.

source("paths.R")
source("aipw_helpers.R")
in_file  <- nels_raw
out_file <- nels_clean

# school ID for the clustered standard errors (base-year school)
cluster_var <- "SCH_ID"

nels <- read.csv(in_file)
names(nels) <- toupper(names(nels))   # make variable names case-insensitive
nels <- clean_id(nels, cluster_var)   # stops if the ID is not in the file

# ---- Covariates (all base year 1988, i.e. before the 1990 treatment) --------
covariates <- c(
  "SEX", "BIRTHYR",                                             # demographics
  "BY2XCOMP", "BYGRADS", "BYS74",                               # prior achievement
  "BYS49", "BYS48A", "BYS48B",                                  # expectations
  "BYPARED", "BYFAMINC", "BYS4OCC", "BYS7OCC", "BYS4A", "BYS7A",# family SES
  "BYS35M", "BYS35A", "BYS35B", "BYS35C", "BYS35D", "BYS35E",   # home resources
  "BYS35F", "BYS35H",
  "BYP61AA", "BYP61BA", "BYP61CA", "BYP61DA", "BYP61EA",        # parent culture
  "BYS36A", "BYS36B", "BYS36C",                                 # parent-child talk
  "BYS38A", "BYS38B", "BYS38C", "BYS38D",                       # parenting rules
  "BYS39A", "BYS39B", "BYS39C",                                 # relationship
  "BYFCOMP", "BYS32", "BYS33",                                  # family structure
  "G8REGON", "G8URBAN", "G8CTRL", "G8LUNCH",                    # school
  "BYCNCPT1", "BYLOCUS1",                                       # psychological
  "BYS75", "BYS76", "BYS77", "BYHOMEWK")                        # school behaviour

# Unordered categories -> dummies in build_W() (not one linear term)
nominal <- c("BYS49", "BYS4OCC", "BYS7OCC", "BYS4A", "BYS7A", "BYFCOMP",
             "G8REGON", "G8URBAN", "G8CTRL")

# Real missing codes only (missing / multiple response / refused).
# "Don't know" and legitimate skips are information and are not listed:
#   BYS49 6 (don't know)          -> own level (nominal)
#   BYS4OCC 99, BYS7OCC 99        -> own level (no mother / father in household)
#   BYS4A 9, BYS7A 9              -> own level
#   BYPARED 7, BYS48A 7, BYS48B 7 -> <var>_DK dummy (see below)
cov_miss <- list(
  BIRTHYR  = 98,            BY2XCOMP = c(99.98, 99.99), BYGRADS  = 9.8,
  BYS74    = c(6, 8),       BYS49    = c(96, 98),
  BYPARED  = 98,            BYFAMINC = 98,
  BYS4OCC  = c(97, 98),     BYS7OCC  = 98,
  BYS4A    = c(7, 8),       BYS7A    = c(7, 8),
  BYS35M   = c(6, 8),       BYS35A   = c(6, 8),       BYS35B = c(8, 9),
  BYS35C   = c(6, 8),       BYS35D   = c(6, 8),       BYS35E = c(6, 8),
  BYS35F   = c(6, 8),       BYS35H   = c(6, 8),
  BYP61AA  = c(6, 8),       BYP61BA  = c(6, 8),       BYP61CA = c(6, 8),
  BYP61DA  = c(6, 8),       BYP61EA  = c(6, 8),
  BYS36A   = c(6, 8),       BYS36B   = c(6, 8),       BYS36C = c(6, 8),
  BYS38A   = c(6, 8),       BYS38B   = c(6, 8),       BYS38C = c(6, 8),
  BYS38D   = c(6, 8),
  BYS39A   = c(6, 8),       BYS39B   = c(6, 8),       BYS39C = c(6, 8),
  BYS48A   = 98,            BYS48B   = 98,
  BYFCOMP  = 98,            BYS32    = c(96, 98),     BYS33  = c(96, 98),
  G8REGON  = 8,             G8LUNCH  = 998,
  BYCNCPT1 = 99.98,         BYLOCUS1 = 8,
  BYS75    = c(6, 8),       BYS76    = c(6, 8),       BYS77  = c(6, 8),
  BYHOMEWK = 98)
# No explicit codes (only "." = NA): SEX, G8URBAN, G8CTRL
stopifnot(all(names(cov_miss) %in% covariates))

dk_codes <- c(BYPARED = 7, BYS48A = 7, BYS48B = 7)   # "don't know" -> dummy

# ---- Outcomes (second follow-up 1992) ----------------------------------------
# Real missing codes only (6 multiple response, 7 refused, 8 missing, 99.98/
# 99.99 test codes). "." is already NA after read.csv/as.numeric -- never put
# "." into c(): it turns the vector into text and recode_missing() fails.
# Legitimate skips (9) are NOT listed: see skip_to_zero below.
outcome_miss <- list(
  # Test scores and grades (continuous, higher = better)
  F22XMSTD = c(99.98, 99.99),   # math standardised score (T-score)
  F22XRSTD = c(99.98, 99.99),   # reading
  F22XSSTD = c(99.98, 99.99),   # science
  F22XCOMP = c(99.98, 99.99),   # reading + math composite
  F2RGPA   = 999.98,            # teacher-given GPA
  # Expectations: 1 very low ... 5 very high
  F2S67A   = 8,                 # chances to graduate from college
  F2S67F   = c(6, 8),           # chances to have a happy family life
  # College preparation
  F2S44B   = c(6, 7, 8),        # SAT: 1 not thought about, 2 no plans,
  F2S44C   = c(6, 7, 8),        #      3 already took, 4 plan to take (ACT same)
  F2S60A   = c(6, 7, 8),        # schools applied to: 0 none ... 3 five or more
  # School behaviour: 0 never ... 5 over 15 times
  F2S9A    = c(6, 8),           # late for class
  F2S9B    = c(6, 8),           # skipped classes
  F2S9C    = c(6, 8),           # days skipped school
  F2S24C   = c(6, 8),           # class without homework: 1 usually ... 4 never
  # Health behaviour
  F2S80    = c(6, 8),           # cigarettes: 0 don't smoke ... 5 2+ packs/day
  F2S81B   = c(6, 8),           # alcohol, 12 months: 0 none ... 3 20+ occasions
  F2S82    = 8,                 # 5+ drinks in a row: 0 none ... 5 10+ times
  F2S83B   = c(6, 8))           # marijuana, 12 months: 0 none ... 3 20+ occasions

# Legitimate skip (9) -> 0. For alcohol and marijuana the skip most likely
# follows "never used" (-> 0 occasions). For F2S60A (604 cases)
skip_to_zero <- c("F2S60A", "F2S81B", "F2S83B")

# Unordered answer categories: no numeric score, only the dummy below.
nominal_outcomes <- c("F2S44B", "F2S44C")

# Reverse the score so that higher = more often without homework (5 - code).
reverse_outcomes <- c(F2S24C = 5)

binary_defs <- list(
  F2S67A_vhigh = list(var = "F2S67A", one = 5),     # college chances very high (86%)
  F2S67F_vhigh = list(var = "F2S67F", one = 5),     # happy family very high (42%)
  F2S44B_took  = list(var = "F2S44B", one = 3),     # already took SAT (41%)
  F2S44C_took  = list(var = "F2S44C", one = 3),     # already took ACT (32%)
  F2S60A_2plus = list(var = "F2S60A", one = 2:3),   # applied to 2+ schools (41%)
  F2S9A_7plus  = list(var = "F2S9A",  one = 3:5),   # late 7+ times (23%)
  F2S9B_any    = list(var = "F2S9B",  one = 1:5),   # ever skipped class (51%)
  F2S9C_7plus  = list(var = "F2S9C",  one = 3:5),   # skipped school 7+ days (26%)
  F2S24C_often = list(var = "F2S24C", one = 1:2),   # often/usually no homework (17%)
  F2S80_smokes = list(var = "F2S80",  one = 1:5),   # smokes (21%)
  F2S81B_any   = list(var = "F2S81B", one = 1:3),   # any alcohol (77%)
  F2S82_any    = list(var = "F2S82",  one = 1:5),   # any binge drinking (29%)
  F2S83B_any   = list(var = "F2S83B", one = 1:3))   # any marijuana (19%)
# More cut-offs (e.g. cumulative P(Y >= k)) = more lines of the same form.

# What "higher" means, for reading the results table (score and dummy).
higher_is_worse <- c("F2S9A", "F2S9B", "F2S9C", "F2S24C",
                     "F2S80", "F2S81B", "F2S82", "F2S83B")

absent_y <- setdiff(names(outcome_miss), names(nels))
if (length(absent_y) > 0) {
  warning("Outcomes not in the file, skipped: ", paste(absent_y, collapse = ", "))
  outcome_miss <- outcome_miss[setdiff(names(outcome_miss), absent_y)]
}
binary_defs <- Filter(function(d) d$var %in% names(outcome_miss), binary_defs)
score_outcomes <- setdiff(names(outcome_miss), nominal_outcomes)
outcomes <- c(score_outcomes, names(binary_defs))

# ---- Treatment ---------------------------------------------------------------
# F1S41BA (first follow-up 1990): 2 -> D = 0, 3/4 -> D = 1; all other codes
# (incl. 1, 8 missing, 9 legitimate skip) -> row excluded.
# If 1 = "school does not offer it", excluding it is right: those students
# could not be treated
treatment <- "F1S41BA"

# ---- Optional take-up design --------------------------------------------------
# NULL (default) = participation design: everyone with a valid F1S41BA, i.e.
#   10th-grade participants (incl. those who already did music in 8th grade)
#   vs non-participants.
# Set baseline_music to the base-year (8th-grade) music item and
# baseline_none to its code(s) for "no music" -> only students WITHOUT music
#   in 8th grade stay in the sample, so D = 1 means taking up music by 10th
#   grade (take-up design)
baseline_music <- NULL   # e.g. "BYMUS_SCH" (derived below: band/orchestra
baseline_none  <- NULL   # or choir in grade 8) with baseline_none <- 0

# ---- prior music in grade 8 ----------------------------------------------
# BYS82E band or orchestra / BYS82F chorus or choir (student, grade 8):
#   1 did not participate, 2 participated as member, 3 as officer;
#   6 multiple response, 8 missing
# BYP60B (parent): "Has your eighth grader attended classes outside of his or
#   her regular school to study ... music?" 1 yes, 2 no; 6 multiple, 8 missing
# TRUE: BYMUS_SCH and BYMUS_OUT are covariates in the main design. The effect
#   is then that of school music in grade 10 GIVEN the grade-8 music history
#   (as use_prior_music in ECLS-K). FALSE = old covariate set.
use_prior_music <- TRUE
prior_miss <- list(BYS82E = c(6, 8), BYS82F = c(6, 8), BYP60B = c(6, 8))

# ---- placebo outcomes (grade 8, BEFORE the treatment; NOT covariates) -----
#   BY2XSSTD science / BY2XHSTD history-citizenship-geography standardised
#            score (T-score); 99.98 missing, 99.99 test not completed
#   BYS43    cigarettes per day: 0 don't smoke, 1 1-5, 2 about 1/2 pack,
#            3 more than 1/2 but less than 2 packs, 4 2+ packs; 8 missing
placebo_miss <- list(BY2XSSTD = c(99.98, 99.99), BY2XHSTD = c(99.98, 99.99),
                     BYS43 = c(6, 8))
placebo_binary <- list(BYS43_smokes = list(var = "BYS43", one = 1:4))  # smokes (~6%)

# ---- alternative treatment -------------------------------------------------
# BYP60B = 1 -> D = 1, 2 -> D = 0 (base year, i.e. the covariates are measured
# in the same year as this treatment -- same caveat as NEPS wave 1)
alt_treatment <- "BYP60B"

absent_v3 <- setdiff(c(names(prior_miss), names(placebo_miss)), names(nels))
if (length(absent_v3) > 0)
  warning("variables not in the file (affected parts skipped): ",
          paste(absent_v3, collapse = ", "))
prior_miss   <- prior_miss[setdiff(names(prior_miss), absent_v3)]
placebo_miss <- placebo_miss[setdiff(names(placebo_miss), absent_v3)]

# ---- Recode ------------------------------------------------------------------
stopifnot(all(c(covariates, treatment) %in% names(nels)))
n_raw <- nrow(nels)

# the new items are read as numbers first ("." -> NA)
v3_vars <- c(names(prior_miss), names(placebo_miss))
nels <- nels %>% mutate(across(all_of(v3_vars), ~ suppressWarnings(as.numeric(.x))))
nels <- recode_missing(nels, c(cov_miss, outcome_miss, prior_miss, placebo_miss))
for (v in names(dk_codes)) nels <- flag_code(nels, v, dk_codes[[v]], "DK")

# ---- derived prior-music covariates and placebo dummy ---------------------
# BYMUS_SCH: 1 = member/officer in band/orchestra OR choir, 0 = neither (both
# answered "did not participate"), NA otherwise
if (all(c("BYS82E", "BYS82F") %in% names(nels))) {
  e <- nels$BYS82E; f <- nels$BYS82F
  nels$BYMUS_SCH <- ifelse(e %in% 2:3 | f %in% 2:3, 1L,
                           ifelse(e %in% 1 & f %in% 1, 0L, NA_integer_))
}
if ("BYP60B" %in% names(nels))
  nels$BYMUS_OUT <- ifelse(nels$BYP60B %in% 1, 1L,
                           ifelse(nels$BYP60B %in% 2, 0L, NA_integer_))
prior_vars <- intersect(c("BYMUS_SCH", "BYMUS_OUT"), names(nels))
for (nm in names(placebo_binary)) {
  x <- nels[[placebo_binary[[nm]]$var]]
  if (!is.null(x))
    nels[[nm]] <- ifelse(is.na(x), NA_integer_, as.integer(x %in% placebo_binary[[nm]]$one))
}
placebo_outcomes <- intersect(c("BY2XSSTD", "BY2XHSTD", "BYS43", names(placebo_binary)),
                              names(nels))
# order matters: skips -> dummies (original codes) -> reversal
for (v in intersect(skip_to_zero, names(outcome_miss)))
  nels[[v]][nels[[v]] %in% 9] <- 0
for (nm in names(binary_defs)) {
  x <- nels[[binary_defs[[nm]]$var]]
  nels[[nm]] <- ifelse(is.na(x), NA_integer_, as.integer(x %in% binary_defs[[nm]]$one))
}
for (v in intersect(names(reverse_outcomes), names(outcome_miss)))
  nels[[v]] <- reverse_outcomes[[v]] - nels[[v]]
covariates <- c(covariates, paste0(names(dk_codes), "_DK"))
base_covariates <- covariates                       # without prior music
if (use_prior_music) covariates <- c(covariates, prior_vars)
stopifnot(!any(placebo_outcomes %in% covariates))   # placebo never in W

# ---- Analysis sample: base-year participants with valid treatment -----------
nels_an <- nels %>%
  mutate(F1S41BA = suppressWarnings(as.numeric(F1S41BA))) %>%
  filter(!is.na(G8URBAN),               # "." = not in the base year
         F1S41BA %in% c(2, 3, 4)) %>%
  mutate(D = as.integer(F1S41BA %in% c(3, 4)))

if (!is.null(baseline_music)) {
  stopifnot(baseline_music %in% names(nels_an), !is.null(baseline_none))
  n_before <- nrow(nels_an)
  nels_an  <- nels_an[nels_an[[baseline_music]] %in% baseline_none, ]
  cat("Take-up design: kept", nrow(nels_an), "of", n_before,
      "students without music in grade 8\n")
  covariates <- setdiff(covariates, baseline_music)   # constant now
}

# ---- Report ------------------------------------------------------------------
cat("Raw N:", n_raw, "\n")
cat("Analysis sample (base year, valid treatment):", nrow(nels_an), "\n")
report_clusters(nels_an[[cluster_var]], cluster_var)   # schools in the sample
# every base-year participant has a school ID. Rows without one mean that
# the filter !is.na(G8URBAN) let non-participants through (it cannot catch a
# "." that read.csv kept as text).
no_id <- sum(missing_id(nels_an[[cluster_var]]))
if (no_id > 0)
  warning(no_id, " rows of the analysis sample have no ", cluster_var,
          ": check that they are base-year participants (G8URBAN = ",
          paste(utils::head(unique(nels_an$G8URBAN[missing_id(nels_an[[cluster_var]])]), 5),
                collapse = ", "), ")")
print(table(F1S41BA = nels_an$F1S41BA, D = nels_an$D))
cat("Complete cases on all covariates:",
    sum(complete.cases(nels_an[covariates])), "\n")
cat("Observed outcomes:\n")
print(colSums(!is.na(nels_an[outcomes])))
# Range check: any value outside the valid range (e.g. GPA > 4) is a missing
# code that is still in the list above.
cat("Outcome ranges after recoding:\n")
print(t(sapply(nels_an[outcomes], range, na.rm = TRUE)))
cat("Share = 1 for the dummies:\n")
print(round(colMeans(nels_an[names(binary_defs)], na.rm = TRUE), 3))

miss_share <- sort(100 * colMeans(is.na(nels_an[covariates])), decreasing = TRUE)
cat("\nTop 15 covariates by share missing (%):\n")
print(round(head(miss_share, 15), 1))

# direction of each outcome (dummies inherit it from their source item)
src <- c(setNames(score_outcomes, score_outcomes),
         vapply(binary_defs, `[[`, character(1), "var"))
higher <- ifelse(src %in% higher_is_worse, "worse", "better")
names(higher) <- names(src)

# ---- placebo design ----------------------------------------------------------
# Same treatment and covariates (without the prior-music variables, which are
# constant in this sample); only students without any music in grade 8.
placebo <- NULL
if (length(placebo_outcomes) > 0 && length(prior_vars) == 2) {
  pl_data <- nels_an %>% filter(BYMUS_SCH %in% 0, BYMUS_OUT %in% 0)
  pl_higher <- setNames(ifelse(placebo_outcomes %in% c("BYS43", "BYS43_smokes"),
                               "worse", "better"), placebo_outcomes)
  placebo <- list(data = pl_data, covariates = base_covariates, nominal = nominal,
                  outcomes = placebo_outcomes, higher = pl_higher)
  cat("\n--- Placebo design: students without music in grade 8 ---\n")
  print(table(D = pl_data$D))
  print(colSums(!is.na(pl_data[placebo_outcomes])))
  print(t(sapply(pl_data[placebo_outcomes], range, na.rm = TRUE)))
}

# ---- alternative design: treatment BYP60B (grade 8, outside school) -------
# Base-year participants with a valid BYP60B (F1S41BA may be missing). The
# school-music item BYMUS_SCH is left out of W: it is measured at the same
# time as this treatment.
alt <- NULL
if ("BYMUS_OUT" %in% names(nels)) {
  alt_data <- nels %>%
    filter(!is.na(G8URBAN), BYMUS_OUT %in% c(0, 1)) %>%
    mutate(D = BYMUS_OUT)
  alt <- list(data = alt_data, covariates = base_covariates, nominal = nominal,
              outcomes = outcomes, higher = higher)
  cat("\n--- Alternative design: BYP60B (music classes outside school, grade 8) ---\n")
  print(table(BYP60B = alt_data$BYP60B, D = alt_data$D))
  if ("F1S41BA" %in% names(alt_data))
    print(table(BYP60B = alt_data$D,
                F1S41BA_music = suppressWarnings(as.numeric(alt_data$F1S41BA)) %in% 3:4))
}
if (use_prior_music && length(prior_vars) > 0) {
  cat("\nPrior music (grade 8) by treatment (grade 10):\n")
  for (v in prior_vars) print(table(nels_an[[v]], D = nels_an$D, useNA = "ifany",
                                    dnn = c(v, "D")))
}

saveRDS(list(data = nels_an, covariates = covariates, nominal = nominal,
             outcomes = outcomes, higher = higher,
             placebo = placebo, alt = alt,
             cluster_var = cluster_var), out_file)
