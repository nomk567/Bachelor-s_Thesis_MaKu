# ECLS-K:1998-99 (K-8 child file) -- missing codes, treatment, outcome.
# Same structure as nels_01_clean.R. Rows are NOT dropped for missing
# covariates here
#
# Output: ecls_analysis.rds = list(data, covariates, nominal, outcomes, higher,
#                                  rounds, placebo, placebo_lag, alt, cluster_var)
#   main design   : data ... higher
#   placebo       : same sample and covariates, outcomes measured BEFORE or
#                   unaffected by the treatment: birth weight (BWEIGHT, LOWBW)
#                   and spring-K BMI (C2BMI) -> AIPW "effect" should be ~0
#   placebo_lag   : spring-grade-1 reading/math scores as pseudo-outcomes
#                   (C4R4RSCL, C4R4MSCL); C4 tests removed from the covariates;
#                   only children WITHOUT music lessons by grade 1 (MUSIC_G1 = 0)
#   alt           : alternative treatment P6MUSIC (same item, grade 5); grade-3
#                   covariates added (pre-treatment there), grade-8 outcomes only
#   Each design is a complete list(data, covariates, nominal, outcomes, higher)
#   and can be passed to run_all() directly.
#
# TIMING (checked against variable list)
#   Treatment P5MUSIC  round 5, spring grade 3 (2002): "Outside of school hours
#                      in the past year, has CHILD participated in music
#                      lessons, for example piano, instrumental music or
#                      singing lessons?" -> window spring 2001 - spring 2002
#   Covariates         rounds 1, 2, 4 and base-year composites only:
#                      P1/R1 = fall K 1998; P2/C2/T2/S2/A2/F2/R2 = spring K
#                      1999; P4/C4/T4 = spring grade 1 (2000); WK = base-year
#                      (K) composites; GENDER, DOBYY, RACE, CREGION, KURBAN_R
#                      = time-invariant / sample frame
#                      -> all measured BEFORE the treatment window. Caveat:
#                      8% (K) / 11.5% (G1) had ever taken music lessons
#                      already (P2MUSIC, P4MUSIC); for them K/G1 measures can
#                      be partly affected by earlier lessons (see
#                      use_prior_music / new_starters).
#   Outcomes           C6/T6/P6 = round 6, spring grade 5 (2004);
#                      C7/G7/P7/T7 = round 7, spring grade 8 (2007)

source("paths.R")
source("aipw_helpers.R")
in_file  <- ecls_raw
out_file <- ecls_clean

# ---- Settings ----------------------------------------------------------------
# TRUE : -1 ("not applicable") is treated like a missing code. With
#        covariate_missing = "indicator" this keeps the rows and adds a
#        <var>_NA dummy (e.g. no father figure: WKDADED_NA = 1). With "drop" it
#        removes them, e.g. all children without a father figure and all
#        children not assessed in English in reading (C2R4RSCL = -1).
# FALSE: -1 is kept as a numeric value (only sensible for nominal variables).
na_not_applicable <- TRUE

# TRUE: also use the grade-3 covariates. The codebook meant them for the
# alternative design with treatment in grade 5; with P5MUSIC (grade 3) they
# are measured in the same round as the treatment -> possibly post-treatment.
use_grade3 <- FALSE

# MUSIC_G1 = 1 if the child had EVER taken music
# lessons outside school by spring K (P2MUSIC) or spring grade 1 (P4MUSIC).
#   use_prior_music = TRUE : MUSIC_G1 is a covariate (main). The effect is then
#                            that of lessons in grade 3 given the earlier
#                            lesson history (strong proxy for family taste).
#   new_starters    = TRUE : sensitivity -- sample restricted to children
#                            WITHOUT lessons by grade 1 (MUSIC_G1 = 0), i.e.
#                            the effect of starting lessons. Overrides the
#                            covariate (MUSIC_G1 is constant then).
use_prior_music <- TRUE
new_starters    <- FALSE

# TRUE = the 12 CES-D items enter as one mean score P2CESD (1-4, at least
# 9 items answered); FALSE = 12 separate items.
cesd_as_scale <- TRUE

# school ID for the clustered standard errors (base-year school)
cluster_var <- "S1_ID"

ecls <- read.csv(in_file)
names(ecls) <- toupper(names(ecls))   # make variable names case-insensitive
ecls <- clean_id(ecls, cluster_var)   # stops if the ID is not in the file

# ---- Missing-value codes per variable ---------
# "." (nonresponse to the entire instrument) is already NA in R. Codes are
# applied only where the variable list lists them: -1 can be a real value for
# continuous variables, so there is no blanket recoding.
cesd_items <- c("P2BOTHER", "P2APPETI", "P2BLUE", "P2KPMIND", "P2DEPRES",
                "P2EFFORT", "P2FEARFL", "P2RESTLS", "P2TALKLS", "P2LONELY",
                "P2SAD", "P2NOTGO")   # 12 CES-D items, all 1 never ... 4 most of
                                      # the time; codes -1/-7/-8/-9 (verified)

code_groups <- list(
  list(codes = -9, vars = c(
    "GENDER", "DOBYY", "R2_KAGE", "T2RARSLI", "T2RARSMA", "T2RARSGE",
    "P2NUMSIB", "P1HTOTAL", "CREGION", "S2KSCTYP", "S2KMINOR",
    "S2KENRLS", "S2KFLNCH", "T2CONTRO", "T2LEARN", "T2EXTERN", "T2INTERN",
    "T2INTERP", "P2LEARN", "P2CONTRO", "P2SADLON", "P2IMPULS", "RACE",
    "WKLANGST", "F2SPECS")),
  list(codes = c(-1, -9), vars = c(
    "P1AGEENT", "C2R4RSCL", "C2R4MSCL", "C4R4RSCL", "C4R4MSCL", "C2RGSCAL",
    "C4RGSCAL", "WKPARED", "WKMOMED", "WKDADED", "WKMOMSCR", "WKDADSCR",
    "P1HMEMP", "P1HDEMP", "WKHEARLY", "WKHMOMAR", "P1HMAFB", "P1DISABL",
    "WKCAREPK")),
  list(codes = c(-8, -9), vars = "P1FIRKDG"),
  list(codes = c(-7, -8, -9), vars = c(
    "T2GFTTAL", "P2FSTAMP", "P4HOUSIT", "P2FOODHH", "P1CHLBOO", "P1CHLAUD",
    "P1SINGSO", "P1READBO", "P1HELPAR", "P1TELLST", "P1CHORES", "P1EXPECT",
    "P4EXPECT", "P4BELRDG", "P4RRELSV", "P2MARSTA", "P4TARDY")),
  list(codes = c(-1, -7, -8, -9), vars = c(
    "T4CHRDGP", "P2CONCRT", "P2LIBRAR", "P2HOMECM", "P2MUSEUM", "P2CULTUR",
    "P4HLPHWK", "P2TVRULE", "P2PARGRP", "P2GOTOBD", cesd_items, "P2HOWCHD",
    "P2HEALTH", "P2SAFEPL"))
)

# ---- pre-treatment covariates ------------------
# Activities: "Outside of school hours, has CHILD EVER participated in ..."
#   (1 yes, 2 no) -- spring K (P2, HEQ300-380) and spring grade 1 (P4, HEQ060)
act_k  <- c("P2MUSIC", "P2DANCE", "P2ATHLET", "P2CLUB", "P2ARTCRF", "P2ORGANZ",
            "P2DRAMA", "P2CRAFTS")
act_g1 <- c("P4MUSIC", "P4DANCE", "P4ATHLET", "P4CLUB", "P4ARTCRF", "P4ORGANZ")
# Fall-K household roster: person 2 = focal child; persons 3-17 others
#   P1REL_n relation to child (3 sister, 4 brother), P1AGE_n age in years
roster_rel <- paste0("P1REL_", 3:17)
roster_age <- paste0("P1AGE_", 2:17)

new_groups <- list(
  list(codes = c(-1, -7, -8, -9), vars = c(
    act_k,
    "P2WARMCL",   # DWQ010 warm, close times together: 1 completely ... 4 not at all true
    "P2HRDWRM",   # DWQ030 hard to be warm after a long day: 1 completely ... 4 not at all true
    "P2SPANK",    # DWQ100 times spanked in the past week (95 = never spanked)
    "P2NUMTV",    # DWQ080 hours of TV/video on school days (95 = no TV)
    "P2CHPLAC",   # INQ300 child born in the US: 1 yes, 2 no
    "P4MOMCOB")), # FSQ240 mother's country of birth (1 = United States)
  list(codes = c(-7, -8, -9), vars = c(
    act_g1,
    "P1GAMES", "P1SPORT", "P1BUILD", "P1NATURE",  # HEQ010 1 not at all ... 4 every day
    "P4CHREAD",   # HEQ030 child reads outside school: 1 never ... 4 every day
    "P4BELMTH",   # PIQ100 math compared with class: 1 much worse ... 5 much better
    "A2OFTMUS")), # A2 Q10E music in K class: 1 never ... 5 daily (teacher)
  list(codes = c(-1, -7, -8), vars = c(roster_rel, roster_age))
)
new_raw <- unlist(lapply(new_groups, `[[`, "vars"))

# New raw variables that only feed derived covariates (not used directly)
input_only <- c(setdiff(act_k, c("P2DRAMA", "P2CRAFTS")), act_g1,
                "P4MOMCOB", roster_rel, roster_age)
if (cesd_as_scale) input_only <- c(input_only, cesd_items)

# Variables without explicit missing codes (only "." / NA)
no_code_vars <- c("WKSESL", "WKINCOME", "WKPOV_R", "P2HFAMIL", "KURBAN_R",
                  "A2CLASS")

# Unordered categories -> dummies in build_W() (checked against the codebook:
# race, region, school type, locale, family type, marital status incl.
# 7 = no bio/adoptive parent, employment status, AM/PM/all-day class,
# housing arrangement). All other covariates are binary, ordinal or continuous.
nominal <- c("RACE", "CREGION", "S2KSCTYP", "KURBAN_R", "P2HFAMIL",
             "P2MARSTA", "P1HMEMP", "P1HDEMP", "A2CLASS", "P4HOUSIT")

# grade-3 (round 5) covariates are defined and recoded ALWAYS, because the
# alternative design (treatment P6MUSIC, grade 5) needs them as pre-treatment
# covariates. In the MAIN design (P5MUSIC) they are only used if use_grade3.
g3_groups <- list(
  list(codes = -9, vars = c(
    "C5R4RSCL", "C5R4MSCL", "C5R2SSCL", "T5ARSLIT", "T5ARSMAT", "A5CLSZ",
    "T5LEARN", "T5CONTRO", "T5EXTERN", "T5INTERN", "C5SDQRDC", "C5SDQMTR",
    "C5SDQSBC", "C5SDQEXR", "C5SDQINR", "P5NUMSIB")),
  list(codes = c(-7, -8, -9), vars = "C5ATTLVL"),
  list(codes = c(-1, -9), vars = c(
    "P5HMEMP", "P5HDEMP", "S5PUPRI", "S5ENRLS", "S5MINOR", "S5FLNCH",
    "R5REGION", "R5URBAN")),
  list(codes = -1, vars = c("W3MOMSCR", "W3DADSCR")),
  list(codes = c(-7, -8, -9), vars = c(
    "P5CHLBOO", "P5CONCRT", "P5MUSEUM", "P5LIBRAR", "P5HOMECM", "P5SINGSO",
    "P5READBO", "P5HELPAR", "P5EXPECT", "P5BELRDG", "P5CURMAR")),
  list(codes = c(-1, -7, -8, -9), vars = c("P5TVRULE", "P5DEPRES"))
)
g3_no_code <- c("W3SESL", "W3PARED", "W3INCCAT", "W3POVRTY", "P5HFAMIL")
g3_nominal <- c("R5REGION", "R5URBAN", "P5HMEMP", "P5HDEMP", "P5HFAMIL",
                "P5CURMAR")

absent_g3 <- setdiff(c(unlist(lapply(g3_groups, `[[`, "vars")), g3_no_code),
                     names(ecls))
if (length(absent_g3) > 0) {
  if (use_grade3) stop("use_grade3 = TRUE, but not in the data: ",
                       paste(absent_g3, collapse = ", "))
  warning("Grade-3 covariates not in the file (alternative design runs ",
          "without them): ", paste(absent_g3, collapse = ", "))
  g3_groups <- Filter(function(g) length(g$vars) > 0,
                      lapply(g3_groups, function(g) {
                        g$vars <- setdiff(g$vars, absent_g3); g }))
  g3_no_code <- setdiff(g3_no_code, absent_g3)
}
g3_codes <- unlist(
  lapply(g3_groups, function(g) setNames(rep(list(g$codes), length(g$vars)), g$vars)),
  recursive = FALSE)
if (!na_not_applicable) g3_codes <- lapply(g3_codes, setdiff, y = -1)
g3_covariates <- c(names(g3_codes), g3_no_code)
nominal_all   <- unique(c(nominal, g3_nominal))   # for the alternative design

# ---- placebo outcome inputs (NOT covariates) -----------------------------
# Birth weight: fall K (P1 CHQ005, pounds + ounces); P2/P4 (SPQ060/065) only
# for respondents new in that round (-1 = not applicable otherwise).
# C2BMI: spring-K BMI composite (valid 4-33 in the codebook; -8, -9 missing).
placebo_miss <- list(
  P1WEIGHP = c(-7, -8, -9),     P1WEIGHO = c(-7, -8, -9),
  P2WEIGHP = c(-1, -7, -8, -9), P2WEIGHO = c(-1, -7, -8, -9),
  P4WEIGHP = c(-1, -7, -8, -9), P4WEIGHO = c(-1, -7, -8, -9),
  C2BMI    = c(-1, -7, -8, -9))
absent_pl <- setdiff(names(placebo_miss), names(ecls))
if (length(absent_pl) > 0) {
  warning("Placebo inputs not in the file, skipped: ", paste(absent_pl, collapse = ", "))
  placebo_miss <- placebo_miss[setdiff(names(placebo_miss), absent_pl)]
}

# ---- alternative treatment -----------------------------------------------
# P6MUSIC (spring grade 5, HEQ020D, same wording as P5MUSIC): 1 yes, 2 no,
# -7/-8/-9 excluded. Codebook: 3,332 yes / 7,652 no.
alt_treatment <- "P6MUSIC"
has_alt <- alt_treatment %in% names(ecls)
if (!has_alt) warning("P6MUSIC not in the file -- alternative design skipped")

if (use_grade3) nominal <- c(nominal, g3_nominal)

absent_new <- setdiff(new_raw, names(ecls))
if (length(absent_new) > 0)
  warning("New covariate inputs not in the file, skipped: ",
          paste(absent_new, collapse = ", "))
new_groups <- lapply(new_groups, function(g) {
  g$vars <- setdiff(g$vars, absent_new); g })
code_groups <- c(code_groups, Filter(function(g) length(g$vars) > 0, new_groups))

# One list entry per variable: name = variable, value = vector of missing codes
miss_codes <- unlist(
  lapply(code_groups, function(g) setNames(rep(list(g$codes), length(g$vars)), g$vars)),
  recursive = FALSE)
if (!na_not_applicable) miss_codes <- lapply(miss_codes, setdiff, y = -1)

raw_covariates <- c(names(miss_codes), no_code_vars)
if (use_grade3) raw_covariates <- c(raw_covariates, g3_covariates)

# ---- Treatment ---------------------------------------------------------------
# P5MUSIC (spring grade 3, HEQ020D): music lessons outside school hours in the
# past year (piano, instrumental music or singing lessons).
# 1 = yes -> D = 1, 2 = no -> D = 0, else (-7, -8, -9, .) excluded.
treatment <- "P5MUSIC"

# ---- Outcomes: grade 5 (round 6, 2004) and grade 8 (round 7, 2007) -----------
# Missing codes are listed per variable, because C7CONCPT and C7LOCUS have
# negative VALID values (-4..2, -3..2): there only -9 is a missing code.
# (All codes and category values verified against the full codebook.)
std_codes <- c(-1, -7, -8, -9)
outcome_miss <- list(
  # S1 Test scores, IRT scale scores (higher = better)
  C6R4MSCL = -9, C6R4RSCL = -9, C6R2SSCL = -9,      # grade 5 math, reading, science
  C7R4MSCL = -9, C7R4RSCL = -9, C7R2SSCL = -9,      # grade 8
  # S2 Teacher ratings 1-5 (academic rating scale, higher = better)
  T6ARSLIT = -9, T6ARSMAT = -9, T6ARSSCI = -9,      # grade 5 (math/science: subsample)
  T7ARSORL = -9, T7ARSWRT = -9, T7ARSMAT = -9, T7ARSSCI = -9,   # grade 8
  #    Grades (weak matches)
  P7SCHGRD = c(6, std_codes),   # 1 mostly A ... 5 mostly F; 6 = school gives no grades -> NA
  C7MTHGD  = std_codes,         # "good grades in math": 1 not at all ... 4 very true
  C7GRDENG = std_codes,         # same for English
  # S3 Expectations and wellbeing
  C7HOWFAR = std_codes,         # 1 < high school ... 7 PhD; -8 don't know (16%) -> NA
  P7EXPECT = std_codes,         # parent expectation 1 < HS ... 6 PhD (grade 8)
  P6EXPECT = std_codes,         # same, grade 5
  C7SATISF = std_codes,         # satisfied with self, 1 strongly disagree ... 4 strongly agree
  C7CONCPT = -9,                # self-concept composite (valid -4..2!)
  C7SAD    = std_codes,         # feel sad, 1 not at all ... 4 very true (higher = worse)
  C7PLANS  = std_codes,         # can make plans work, 1-4
  C7NOPLAN = std_codes,         # plans do not work out, 1-4 (higher = worse)
  C7LOCUS  = -9,                # locus of control composite (valid -3..2!)
  # S4 Track-like proxies (yes/no -> dummy only)
  G7HONORS = c(3, std_codes),   # 1 yes, 2 no; 3 = no honors class available -> NA
  C7SMADV  = std_codes,         # advanced summer school, 1 yes, 2 no
  # S5 Behaviour
  G7TARDY  = std_codes,         # 1 never ... 5 all the time (higher = worse)
  G7ABSENT = std_codes,         # same
  G7WKDONE = c(1, std_codes),   # 1 = no homework assigned -> NA; 2 never ... 6 all the time
  C7HRSWRK = std_codes,         # homework hours per week (continuous)
  P6OFTDHW = std_codes,         # homework 1 never ... 5 5+ times a week (grade 5)
  P7SUSPND = std_codes,         # ever suspended, 1 yes, 2 no; -1 not applicable -> NA
  # S6 Health
  P7HSCALE = std_codes,         # child health 1 excellent ... 5 poor (reversed below)
  P6HSCALE = std_codes,         # same, grade 5
  C7BMI    = std_codes,         # BMI (implausible values removed below)
  C6BMI    = std_codes,
  C7EXERCS = std_codes,         # exercise: 1 = 0 days ... 8 = 7 days
  P7FIGHTS = std_codes,         # fights, 1 not true ... 3 certainly true (higher = worse)
  # S7 Teacher-rated composites, grade 5 (1-4)
  T6LEARN  = -9, T6CONTRO = -9,
  T6EXTERN = -9)                # externalising problems (higher = worse)

# Helper variables: not outcomes themselves, only used to build composites
helper_miss <- list(C6R4MTSC = -9, C6R4RTSC = -9, C7R4MTSC = -9, C7R4RTSC = -9)

# Implausible values -> NA
valid_range <- list(C7BMI = c(10, 60), C6BMI = c(10, 60),   # codebook max 207 / 58
                    C7HRSWRK = c(0, 60))                    # codebook max 165 h/week

# Yes/no items: analysed only as dummies (a 1/2 score would run backwards)
binary_only <- c("G7HONORS", "C7SMADV", "P7SUSPND")

# Rescaling of scores (applied AFTER the dummies, which use ORIGINAL codes)
transform <- list(
  P7SCHGRD = function(x) 6 - x,   # -> 1 mostly F ... 5 mostly A (higher = better)
  P7HSCALE = function(x) 6 - x,   # -> 1 poor ... 5 excellent
  P6HSCALE = function(x) 6 - x,
  G7WKDONE = function(x) x - 1,   # -> 1 never ... 5 all the time
  C7EXERCS = function(x) x - 1)   # -> days of exercise 0 ... 7

# Dummies, DERIVED in addition to the scores; "one" = ORIGINAL codes.
# Shares of 1 among valid answers from the codebook.
binary_defs <- list(
  P7SCHGRD_A     = list(var = "P7SCHGRD", one = 1),     # mostly A's (48%)
  C7MTHGD_vtrue  = list(var = "C7MTHGD",  one = 4),     # good math grades very true (32%)
  C7GRDENG_vtrue = list(var = "C7GRDENG", one = 4),     # (32%)
  C7HOWFAR_ba    = list(var = "C7HOWFAR", one = 5:7),   # expects 4-year degree+ (86%)
  P7EXPECT_ba    = list(var = "P7EXPECT", one = 4:6),   # (76%)
  P6EXPECT_ba    = list(var = "P6EXPECT", one = 4:6),   # (76%)
  C7SATISF_top   = list(var = "C7SATISF", one = 4),     # strongly agree (41%)
  C7SAD_often    = list(var = "C7SAD",    one = 3:4),   # mostly/very true (8%)
  C7PLANS_top    = list(var = "C7PLANS",  one = 4),     # strongly agree (19%)
  C7NOPLAN_agree = list(var = "C7NOPLAN", one = 3:4),   # agree (16%)
  G7HONORS_yes   = list(var = "G7HONORS", one = 1),     # recommended for honors (27%)
  C7SMADV_yes    = list(var = "C7SMADV",  one = 1),     # advanced summer school (6%)
  G7TARDY_some   = list(var = "G7TARDY",  one = 3:5),   # tardy some of the time+ (8%)
  G7ABSENT_some  = list(var = "G7ABSENT", one = 3:5),   # absent some of the time+ (19%)
  G7WKDONE_low   = list(var = "G7WKDONE", one = 2:4),   # homework done at most sometimes (25%)
  P7SUSPND_yes   = list(var = "P7SUSPND", one = 1),     # ever suspended (13%)
  P7HSCALE_exc   = list(var = "P7HSCALE", one = 1),     # health excellent (54%)
  P6HSCALE_exc   = list(var = "P6HSCALE", one = 1),     # (49%)
  C7EXERCS_5plus = list(var = "C7EXERCS", one = 6:8),   # exercise 5+ days (57%)
  P7FIGHTS_any   = list(var = "P7FIGHTS", one = 2:3))   # fights somewhat/certainly true (7%)

# Composites (as the codebook suggests): reading + math T-score average,
# mirrors NELS F22XCOMP; only if both tests are available.
composites <- list(
  C6_RMCOMP = c("C6R4RTSC", "C6R4MTSC"),
  C7_RMCOMP = c("C7R4RTSC", "C7R4MTSC"))

# Direction of every outcome, for reading the results (default "better")
higher_is_worse <- c("C7SAD", "C7SAD_often", "C7NOPLAN", "C7NOPLAN_agree",
                     "G7TARDY", "G7TARDY_some", "G7ABSENT", "G7ABSENT_some",
                     "G7WKDONE_low", "P7SUSPND_yes", "P7FIGHTS", "P7FIGHTS_any",
                     "T6EXTERN")
higher_is_neither <- c("C7BMI", "C6BMI", "C7HRSWRK")

# ---- Check presence -----------------------------------------------------------
absent <- setdiff(c(raw_covariates, treatment), names(ecls))
if (length(absent) > 0)
  stop("Variables not found in the data: ", paste(absent, collapse = ", "))
absent_y <- setdiff(c(names(outcome_miss), names(helper_miss)), names(ecls))
if (length(absent_y) > 0) {
  warning("Outcome variables not in the file, skipped: ", paste(absent_y, collapse = ", "))
  outcome_miss <- outcome_miss[setdiff(names(outcome_miss), absent_y)]
  helper_miss  <- helper_miss[setdiff(names(helper_miss), absent_y)]
}
binary_defs <- Filter(function(d) d$var %in% names(outcome_miss), binary_defs)
composites  <- Filter(function(v) all(v %in% names(helper_miss)), composites)
score_outcomes <- setdiff(names(outcome_miss), binary_only)
outcomes <- c(score_outcomes, names(composites), names(binary_defs))

# ---- Recode ------------------------------------------------------------------
n_raw <- nrow(ecls)
ecls <- ecls %>%
  mutate(across(all_of(c(no_code_vars, g3_no_code, treatment,
                         if (has_alt) alt_treatment)),
                ~ suppressWarnings(as.numeric(.x))))
ecls <- recode_missing(ecls, c(miss_codes, g3_codes, outcome_miss, helper_miss,
                               placebo_miss))

# order matters: plausibility -> dummies (original codes) -> rescaling -> composites
for (v in intersect(names(valid_range), names(outcome_miss))) {
  r <- valid_range[[v]]
  ecls[[v]][!is.na(ecls[[v]]) & (ecls[[v]] < r[1] | ecls[[v]] > r[2])] <- NA
}
for (nm in names(binary_defs)) {
  x <- ecls[[binary_defs[[nm]]$var]]
  ecls[[nm]] <- ifelse(is.na(x), NA_integer_, as.integer(x %in% binary_defs[[nm]]$one))
}
for (v in intersect(names(transform), names(outcome_miss))) {
  ecls[[v]] <- transform[[v]](ecls[[v]])
}
for (nm in names(composites)) {
  ecls[[nm]] <- rowMeans(ecls[composites[[nm]]])   # NA unless all parts present
}

# ---- derived pre-treatment covariates ------------------------------------
has <- function(v) all(v %in% names(ecls))
derived <- character(0)

# Activities "ever by spring grade 1": 1 if yes in K or G1, 0 if no in at least
# one round and never yes, NA if both rounds missing (G1 "ever" includes K)
ever_by_g1 <- function(k, g1) {
  a <- ecls[[k]]; b <- ecls[[g1]]
  ifelse(a %in% 1 | b %in% 1, 1L, ifelse(a %in% 2 | b %in% 2, 0L, NA_integer_))
}
act_pairs <- list(MUSIC_G1    = c("P2MUSIC",  "P4MUSIC"),   # music lessons
                  DANCE_G1    = c("P2DANCE",  "P4DANCE"),   # dance lessons
                  ATHLET_G1   = c("P2ATHLET", "P4ATHLET"),  # organised sports
                  CLUB_G1     = c("P2CLUB",   "P4CLUB"),    # clubs, scouts
                  ARTCRF_G1   = c("P2ARTCRF", "P4ARTCRF"),  # art lessons
                  PERFARTS_G1 = c("P2ORGANZ", "P4ORGANZ"))  # choirs, dance/theatre programmes
for (nm in names(act_pairs)) {
  if (has(act_pairs[[nm]])) {
    ecls[[nm]] <- ever_by_g1(act_pairs[[nm]][1], act_pairs[[nm]][2])
    derived <- c(derived, nm)
  }
}
# K-only activity items (no G1 counterpart) stay raw: 1 yes / 2 no -> 0/1
for (v in intersect(c("P2DRAMA", "P2CRAFTS"), names(ecls)))
  ecls[[v]] <- ifelse(is.na(ecls[[v]]), NA_integer_, as.integer(ecls[[v]] == 1))

# Child born in the US (P2CHPLAC 1 yes / 2 no) -> 0/1
if (has("P2CHPLAC"))
  ecls$P2CHPLAC <- ifelse(is.na(ecls$P2CHPLAC), NA_integer_,
                          as.integer(ecls$P2CHPLAC == 1))
# Mother foreign-born (P4MOMCOB, spring G1): 1 = born outside the 50 states/DC.
# US territories (e.g. 195 Puerto Rico) count as foreign here
if (has("P4MOMCOB")) {
  ecls$MOMFOREIGN <- ifelse(is.na(ecls$P4MOMCOB), NA_integer_,
                            as.integer(ecls$P4MOMCOB != 1))
  derived <- c(derived, "MOMFOREIGN")
}

# Number of OLDER siblings in the household (fall-K roster): persons 3-17 with
# relation sister/brother (any type: full, half, step, adoptive, foster) and a
# higher age in years than the focal child (person 2). Same-age siblings
# (twins) do not count. NA if the fall-K parent interview is missing.
if (has(c(roster_rel, roster_age))) {
  rel <- as.matrix(ecls[roster_rel])
  age <- as.matrix(ecls[paste0("P1AGE_", 3:17)])
  child_age <- ecls$P1AGE_2
  is_sib <- matrix(rel %in% c(3, 4), nrow = nrow(rel))
  older  <- is_sib & !is.na(age) & age > child_age   # child_age recycled by row
  ecls$OLDSIB <- ifelse(is.na(child_age), NA_real_, rowSums(older))
  derived <- c(derived, "OLDSIB")
}

# Count items with special codes
if (has("P2SPANK")) ecls$P2SPANK[ecls$P2SPANK %in% 95] <- 0   # 95 = never spanked
if (has("P2NUMTV")) {
  ecls$P2NUMTV[ecls$P2NUMTV %in% 95] <- 0                     # 95 = no TV
  ecls$P2NUMTV[!is.na(ecls$P2NUMTV) & ecls$P2NUMTV > 24] <- NA
}

# CES-D mean score (all 12 items worded in the same direction)
if (cesd_as_scale) {
  n_ans <- rowSums(!is.na(ecls[cesd_items]))
  ecls$P2CESD <- ifelse(n_ans >= 9, rowMeans(ecls[cesd_items], na.rm = TRUE), NA_real_)
  derived <- c(derived, "P2CESD")
}

# ---- placebo outcomes (NOT added to `derived`, i.e. never covariates) ---
# Birth weight in pounds: P1; P2/P4 only for respondents new in that round.
# Missing ounces with valid pounds -> 8 oz (midpoint), so the case is kept.
bw_from <- function(p, o) {
  if (!has(c(p, o))) return(rep(NA_real_, nrow(ecls)))
  ifelse(is.na(ecls[[p]]), NA_real_,
         ecls[[p]] + ifelse(is.na(ecls[[o]]), 8, ecls[[o]]) / 16)
}
first_valid <- function(...) Reduce(function(a, b) ifelse(is.na(a), b, a), list(...))
ecls$BWEIGHT <- first_valid(bw_from("P1WEIGHP", "P1WEIGHO"),
                            bw_from("P2WEIGHP", "P2WEIGHO"),
                            bw_from("P4WEIGHP", "P4WEIGHO"))
ecls$BWEIGHT[!is.na(ecls$BWEIGHT) & (ecls$BWEIGHT < 1 | ecls$BWEIGHT > 14)] <- NA
ecls$LOWBW <- ifelse(is.na(ecls$BWEIGHT), NA_integer_,
                     as.integer(ecls$BWEIGHT < 5.5))           # < 2,500 g
if (has("C2BMI"))                                              # codebook min 4
  ecls$C2BMI[!is.na(ecls$C2BMI) & (ecls$C2BMI < 10 | ecls$C2BMI > 40)] <- NA
placebo_outcomes <- intersect(c("BWEIGHT", "LOWBW", "C2BMI"), names(ecls))
placebo_lag_outcomes <- intersect(c("C4R4RSCL", "C4R4MSCL"), names(ecls))

# Final covariate list
covariates <- c(setdiff(raw_covariates, input_only), derived)
if (!use_prior_music || new_starters) covariates <- setdiff(covariates, "MUSIC_G1")
nominal    <- intersect(nominal, covariates)

# ---- Analysis sample -----------------------------------------------------------
ecls_an <- ecls %>%
  filter(P5MUSIC %in% c(1, 2)) %>%
  mutate(D = as.integer(P5MUSIC == 1))
if (new_starters) {
  if (!"MUSIC_G1" %in% names(ecls_an)) stop("new_starters needs P2MUSIC and P4MUSIC")
  cat("new_starters = TRUE: dropping", sum(!ecls_an$MUSIC_G1 %in% 0),
      "children with music lessons by grade 1 or unknown history\n")
  ecls_an <- ecls_an %>% filter(MUSIC_G1 %in% 0)
}

# ---- Timing check: round in which each covariate was assessed --------------------
round_of <- function(v) {
  fixed <- c(GENDER = "time-invariant composite", DOBYY = "time-invariant composite",
             RACE = "time-invariant composite", CREGION = "sample frame (base year)",
             KURBAN_R = "sample frame (base year)")
  if (v %in% names(fixed)) return(fixed[[v]])
  if (v %in% c(names(act_pairs), "OLDSIB", "MOMFOREIGN", "P2CESD")) return("derived (fall K - spring G1)")
  p <- substr(v, 1, 2)
  switch(p,
    P1 = , R1 = "R1 fall K 1998",
    P2 = , C2 = , T2 = , S2 = , A2 = , F2 = , R2 = "R2 spring K 1999",
    P4 = , C4 = , T4 = "R4 spring G1 2000",
    WK = "base-year composite (K 1998-99)",
    P5 = , C5 = , T5 = , S5 = , A5 = , R5 = , W3 = "R5 spring G3 2002 (= treatment round!)",
    "CHECK")
}
rounds <- vapply(covariates, round_of, character(1))
cat("\nCovariates by assessment round (treatment: P5MUSIC, spring G3 2002):\n")
print(table(rounds))
if (!use_grade3 && any(grepl("R5|CHECK", rounds)))
  stop("Covariates from the treatment round or unknown round: ",
       paste(names(rounds)[grepl("R5|CHECK", rounds)], collapse = ", "))
# placebo outcomes must never be covariates
stopifnot(!any(c(placebo_outcomes, "P1WEIGHP", "P1WEIGHO") %in% covariates))

# ---- higher-is labels for the extra outcomes ------------------------------
higher_of <- function(v) {
  h <- setNames(rep("better", length(v)), v)
  h[v %in% c(higher_is_worse, "LOWBW")] <- "worse"
  h[v %in% c(higher_is_neither, "BWEIGHT", "C2BMI")] <- "neither"
  h
}

# ---- placebo design (same sample and covariates as the main design) -------
placebo <- list(data = ecls_an, covariates = covariates, nominal = nominal,
                outcomes = placebo_outcomes, higher = higher_of(placebo_outcomes))

# ---- lagged placebo (pseudo-outcomes C4 reading/math, spring grade 1) ----
# Grade-3 lessons cannot change grade-1 scores. Children with lessons by grade
# 1 are excluded (earlier lessons could have changed the scores), and the
# grade-1 tests are taken out of W (otherwise outcome = covariate).
lag_drop <- c("C4R4RSCL", "C4R4MSCL", "C4RGSCAL", "MUSIC_G1")
placebo_lag <- NULL
if (length(placebo_lag_outcomes) > 0 && "MUSIC_G1" %in% names(ecls)) {
  lag_data <- ecls %>%
    filter(P5MUSIC %in% c(1, 2), MUSIC_G1 %in% 0) %>%
    mutate(D = as.integer(P5MUSIC == 1))
  lag_cov <- setdiff(covariates, lag_drop)
  placebo_lag <- list(data = lag_data, covariates = lag_cov,
                      nominal = intersect(nominal, lag_cov),
                      outcomes = placebo_lag_outcomes,
                      higher = higher_of(placebo_lag_outcomes))
}

# ---- alternative design: treatment P6MUSIC (grade 5) -----------------------
# Covariates: main set + grade-3 covariates (now pre-treatment) + prior music
# (MUSIC_G1, MUSIC_P5 = lessons in grade 3) if use_prior_music.
# Outcomes: grade 8 only -- grade-5 outcomes are measured in the treatment round.
alt <- NULL
if (has_alt) {
  alt_data <- ecls %>%
    filter(P6MUSIC %in% c(1, 2)) %>%
    mutate(D        = as.integer(P6MUSIC == 1),
           MUSIC_P5 = ifelse(P5MUSIC %in% 1, 1L,
                             ifelse(P5MUSIC %in% 2, 0L, NA_integer_)))
  alt_cov <- unique(c(setdiff(covariates, "MUSIC_G1"), g3_covariates,
                      if (use_prior_music) intersect(c("MUSIC_G1", "MUSIC_P5"),
                                                     names(alt_data))))
  alt_out <- outcomes[grepl("^(C7|G7|P7|T7)", outcomes)]
  alt <- list(data = alt_data, covariates = alt_cov,
              nominal = intersect(nominal_all, alt_cov),
              outcomes = alt_out, higher = higher_of(alt_out))
  alt_rounds <- vapply(setdiff(alt_cov, "MUSIC_P5"), round_of, character(1))
  if (any(grepl("CHECK", alt_rounds)))
    stop("Alternative design: covariates of unknown round: ",
         paste(names(alt_rounds)[grepl("CHECK", alt_rounds)], collapse = ", "))
}

# ---- Report ------------------------------------------------------------------
cat("Raw N:", n_raw, "\n")
cat("Analysis sample (valid treatment):", nrow(ecls_an), "\n")
report_clusters(ecls_an[[cluster_var]], cluster_var)   # schools in the sample
print(table(P5MUSIC = ecls_an$P5MUSIC, D = ecls_an$D))
if ("MUSIC_G1" %in% names(ecls_an)) {
  cat("Music lessons by grade 1 (rows) x music lessons in grade 3 (cols):\n")
  print(table(MUSIC_G1 = ecls_an$MUSIC_G1, D = ecls_an$D, useNA = "ifany"))
}
cat("Covariates:", length(covariates), "| nominal:", length(nominal),
    "| new derived:", paste(derived, collapse = ", "), "\n")
cat("Complete cases on all covariates:",
    sum(complete.cases(ecls_an[covariates])), "\n")
cat("Ranges of the new count variables:\n")
print(t(sapply(ecls_an[intersect(c("OLDSIB", "P2SPANK", "P2NUMTV", "P2CESD"),
                                 names(ecls_an))], range, na.rm = TRUE)))
cat("Outcomes:", length(outcomes), "\n")
cat("Observed outcomes:\n")
print(colSums(!is.na(ecls_an[outcomes])))
# Range check: anything outside the documented valid range is a code still missing
cat("Outcome ranges after recoding:\n")
print(t(sapply(ecls_an[outcomes], range, na.rm = TRUE)))
cat("Share = 1 for the dummies:\n")
print(round(colMeans(ecls_an[names(binary_defs)], na.rm = TRUE), 3))

miss_share <- sort(100 * colMeans(is.na(ecls_an[covariates])), decreasing = TRUE)
cat("\nTop 15 covariates by share missing (%):\n")
print(round(head(miss_share, 15), 1))

higher <- higher_of(outcomes)

# ---- report the extra designs --------------------------------------------
cat("\n--- Placebo design (main sample) ---\n")
print(colSums(!is.na(ecls_an[placebo_outcomes])))
print(t(sapply(ecls_an[placebo_outcomes], range, na.rm = TRUE)))
if (!is.null(placebo_lag)) {
  cat("\n--- Lagged placebo: children without lessons by grade 1 ---\n")
  print(table(D = placebo_lag$data$D))
  cat("Covariates:", length(placebo_lag$covariates), "\n")
}
if (!is.null(alt)) {
  cat("\n--- Alternative design: P6MUSIC (grade 5) ---\n")
  print(table(P6MUSIC = alt$data$P6MUSIC, D = alt$data$D))
  print(table(MUSIC_P5 = alt$data$MUSIC_P5, D = alt$data$D, useNA = "ifany"))
  cat("Covariates:", length(alt$covariates), "| outcomes:", length(alt$outcomes), "\n")
}

saveRDS(list(data = ecls_an, covariates = covariates, nominal = nominal,
             outcomes = outcomes, higher = higher, rounds = rounds,
             placebo = placebo, placebo_lag = placebo_lag, alt = alt,
             cluster_var = cluster_var), out_file)
