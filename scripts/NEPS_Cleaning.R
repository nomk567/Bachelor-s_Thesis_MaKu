source("paths.R")
source("aipw_helpers.R")
suppressPackageStartupMessages(library(haven))

out_file <- neps_clean

neps_files <- c(
  "SC4_NEPScomp_Demography_1-0-0.dta",
  "SC4_NEPScomp_Resources_1-0-0.dta",
  "SC4_NEPScomp_Personality_1-0-0.dta",
  "SC4_NEPScomp_Competency_1-0-0.dta",
  "SC4_NEPScomp_LearningEnv_1-0-0.dta")                    

#Settings
treat_var  <- "t34009g"
treat_wave <- 1
max_days   <- 31
# Unused settings
treat_zero_codes <- numeric(0)
sci_w1_var <- ""
extra_cov     <- character(0)
extra_nominal <- character(0)

#Covariates
cov_wave1 <- c(                       # all taken from wave 1
  "t34005a",              # books at home, 1 ... 6
  "t34009a", "t34009b",   # museum / cinema
  "t34009d",              # theatre
  "p34001a_g1", "p34001c_g1",   # parent's reading time, working / non-working day
  "p30300a",                    # economic situation
  paste0("p51200", 1:8),        # assets
  "p44614a", "p44614b", "p44614c",   # attitudes
  "p73170y", "p73175y",         # year of birth, respondent / partner
  "p741001", "p742001",         # household size, persons under 14
  "p732103",                    # number of siblings
  "p294402",                    # help with homework
  extra_cov)
cov_wave1_nominal <- c(
  "t73113a_g1", "t73114a_g1",   # who is "mother" / "father"
  "p727001_d",                  # track recommendation after primary school
  "p731901", "p731951",         # employment, respondent / partner
  "p731802_g1", "p731852_g1",   # highest education
  "p731110",                    # marital status
  "pf00010", "pf00020",         # ideal / expected activity after school
  extra_nominal)
# Inputs of derived covariates (wave 1; not used directly)
cov_input <- c(
  "t531035",                    # pocket money in EUR -> LOG_POCKET
  "p731904_g3", "p731954_g14",  # occupation ISCO-88 -> major group
  "p512301", "p512303", "p512304",   # assets: EUR, classes below / above 50,000
  "p512601", "p512603", "p512604",   # debt:   EUR, classes below / above 50,000
  "p731915", "p731965",         # state benefits, respondent / partner
  "p751001_g1")                 # district code -> federal state
# Time-invariant, any wave (first valid value in the order given)
sex_vars   <- c("t700001", "h765110", "p700010", "tx80501")   # 1 male, 2 female
byear_vars <- c("t70004y", "h76612y", "tx8050y")
mig_var    <- "t400500_g1"      # generation status (derived variable)
school_id  <- "id_i"            # school ID (wave 1) for clustered SEs, if present
check_var  <- "t27111a"         # music-school lessons outside school (waves 3-8)

# Parent-interview variables (to flag students without a parent interview)
parent_vars <- grep("^p", c(cov_wave1, cov_wave1_nominal, cov_input), value = TRUE)

#Outcomes
o <- function(name, var, waves = NULL) list(name = name, var = var, waves = waves)

main_spec <- list(
  o("READ9",  "re_sc1", 2),      # wave 2, spring grade 9
  o("MATH12", "ma_sc1", 7),      # wave 7 math test
  o("READ12", "re_sc1", 7),      # wave 7 reading test
  o("GER_G10",  "t724111", 3), o("MATH_G10", "t724112", 3),   # Halbjahr
  o("GER_G12",  "t724101", 7), o("MATH_G12", "t724102", 7),   # Jahresende
  o("ASP_STU_raw", "t31035b", 3), o("EXP_STU_raw", "t31135b", 3),
  o("ASP_PAR_raw", "p31035e", c(5, 7)), o("EXP_PAR_raw", "p31135e", c(5, 7)),
  # Wellbeing and self-concept, grade 12
  o("LIFESAT",   "t514001",    7),
  o("SELFEST",   "t66003a_g1", 7),
  o("SC_SCHOOL", "t66002a_g1", 7),
  o("SC_GERMAN", "t66000a_g1", 7),
  o("SC_MATH",   "t66001a_g1", 7),
  # Personality
  o("BF_EXTRA", "t66800a_g1", 11), o("BF_AGREE", "t66800b_g1", 11),
  o("BF_CONSC", "t66800c_g1", 11), o("BF_NEURO", "t66800d_g1", 11),
  o("BF_OPEN",  "t66800e_g1", 11),
  o("LOC_INT",  "t67010a_g1", 13), o("LOC_EXT",  "t67010b_g1", 13),
  o("ABITUR_raw", "tf11105", 16:3),
  # Health and behaviour
  o("HEALTH_raw", "t521000", 7),
  o("WEIGHT", "t520000", 8), o("HEIGHT", "t520001", 8),
  o("SMOKE_raw", "t525030", c(7, 8, 9)),
  o("ALCOHOL",   "t525200", c(7, 8, 9)),
  o("DRUNK",     "t525201", c(7, 8, 9)),
  o("SPORT",     "t261000", 7),
  o("ILLDAYS",   "t523000", 7))

placebo_spec <- list(
  o("MATH9_W1", "ma_sc1", 1),                                 # wave 1 math test
  o("HEIGHT_W2", "t520001", 2),                               # body height, cm
  o("GER_G8", "t724101", 1), o("MATH_G8", "t724102", 1),      # last annual report
  o("ASP_W1_raw", "t31035a", 1), o("EXP_W1_raw", "t31135a", 1),   # 4 = Abitur
  o("LIFESAT_W1",   "t514001",    1),
  o("SELFEST_W1",   "t66003a_g1", 1),
  o("SC_SCHOOL_W1", "t66002a_g1", 1),
  o("SC_GERMAN_W1", "t66000a_g1", 1),
  o("SC_MATH_W1",   "t66001a_g1", 1),
  o("BF_EXTRA_W1", "t66800a_g1", 1), o("BF_AGREE_W1", "t66800b_g1", 1),
  o("BF_CONSC_W1", "t66800c_g1", 1), o("BF_NEURO_W1", "t66800d_g1", 1),
  o("BF_OPEN_W1",  "t66800e_g1", 1))
if (nzchar(sci_w1_var)) placebo_spec <- c(placebo_spec, list(o("SCI9_W1", tolower(sci_w1_var), 1)))
all_spec <- c(main_spec, placebo_spec)

# Direction of every outcome, default higher means better
higher_is_worse   <- c("SMOKE_EVER", "ALCOHOL", "DRUNK", "DRUNK_any", "ILLDAYS", "LOC_EXT")
bf <- paste0("BF_", c("EXTRA", "AGREE", "CONSC", "NEURO", "OPEN"))
higher_is_neither <- c("BMI", "HEIGHT_W2", bf, paste0(bf, "_W1"))

#Read
need <- unique(c(treat_var, cov_wave1, cov_wave1_nominal, cov_input,
                 sex_vars, byear_vars, mig_var, school_id, check_var,
                 vapply(all_spec, `[[`, character(1), "var")))

file_path <- function(f)
  file.path(neps_dir, if (grepl("\\.dta$", f, ignore.case = TRUE)) f else paste0(f, ".dta"))
found <- file.exists(vapply(neps_files, file_path, character(1)))
if (any(!found))
  message("Files not found in ", neps_dir, ", skipped: ",
          paste(neps_files[!found], collapse = ", "))
if (!any(found)) stop("None of the NEPS files found in ", neps_dir)
files <- neps_files[found]

hdr <- lapply(files, function(f) names(haven::read_dta(file_path(f), n_max = 0)))
names(hdr) <- files

wle_vars <- grep("_sc1$", need, value = TRUE)
neg_to_na <- function(x, var) {
  if (var == treat_var) return(x)
  cut <- if (var %in% wle_vars) -19.99 else 0
  x[!is.na(x) & x < cut] <- NA
  x
}

store <- list()
for (f in files) {
  orig <- hdr[[f]]
  low  <- tolower(orig)
  vars <- intersect(need, low)
  if (length(vars) == 0) next
  if (!"id_t" %in% low) { message(f, ": no ID_t, skipped"); next }
  d <- haven::read_dta(file_path(f),
                       col_select = dplyr::all_of(orig[low %in% c("id_t", "wave", vars)]))
  d <- as.data.frame(haven::zap_labels(d))
  names(d) <- tolower(names(d))
  d[] <- lapply(d, function(x) suppressWarnings(as.numeric(x)))
  id   <- sprintf("%.0f", d$id_t)               # character key (no 1e+06)
  wave <- if ("wave" %in% names(d)) d$wave else rep(NA_real_, nrow(d))
  cat(f, ":", nrow(d), "rows,", length(vars), "variables",
      if (!"wave" %in% names(d)) "(no wave variable)", "\n")
  for (v in vars)
    store[[v]] <- rbind(store[[v]],
                        data.frame(id_t = id, wave = wave, value = neg_to_na(d[[v]], v)))
}
not_found <- setdiff(need, names(store))
if (length(not_found) > 0)
  warning("Variables not found in any file: ", paste(not_found, collapse = ", "))

pick <- function(var, waves = NULL) {
  d <- store[[var]]
  if (is.null(d)) return(NULL)
  d <- d[!is.na(d$value), ]
  if (!is.null(waves)) {
    if (all(is.na(d$wave))) {
      message(var, ": no wave information in its file -- used as it is")
    } else {
      d <- d[d$wave %in% waves, ]
      d <- d[order(match(d$wave, waves)), ]
    }
  }
  d <- d[!duplicated(d$id_t), ]
  stats::setNames(d$value, d$id_t)
}

#Treatment and analysis sample
tr <- pick(treat_var, treat_wave)
if (is.null(tr)) stop("Treatment ", treat_var, " not found in: ", paste(files, collapse = ", "))
n_raw <- length(unique(store[[treat_var]]$id_t[store[[treat_var]]$wave %in% treat_wave |
                                                 is.na(store[[treat_var]]$wave)]))
cat("\nTreatment", treat_var, "(days with music in the last month), wave", treat_wave, "\n")
cat("Negative codes (missing / filter; set treat_zero_codes if one means 'no music'):\n")
print(table(tr[tr < 0]))
cat("Valid days:\n")
print(table(tr[tr >= 0]))

is_zero <- tr == 0 | tr %in% treat_zero_codes
is_pos  <- tr >= 1 & tr <= max_days
if (any(tr > max_days))
  cat(sum(tr > max_days), "answers above", max_days, "days -> excluded\n")
ok   <- is_zero | is_pos
base <- data.frame(ID_t = names(tr)[ok],
                   D    = as.integer(is_pos[ok]),
                   MUSIC_DAYS = ifelse(is_pos[ok], unname(tr[ok]), 0),  # not a covariate
                   stringsAsFactors = FALSE)

# Adds one variable to `base` (NA if not found)
add <- function(name, var, waves = NULL) {
  v <- pick(var, waves)
  base[[name]] <<- if (is.null(v)) NA_real_ else unname(v[base$ID_t])
}
first_valid <- function(...) Reduce(function(a, b) ifelse(is.na(a), b, a), list(...))
signed_log  <- function(x) sign(x) * log1p(abs(x))
dummy <- function(x, one) ifelse(is.na(x), NA_integer_, as.integer(x %in% one))

#Covariates
for (v in c(cov_wave1, cov_wave1_nominal, cov_input)) add(v, v, treat_wave)
for (v in c(sex_vars, byear_vars, mig_var)) add(v, v)          # any wave
add("ID_i", school_id, treat_wave)
add("MUSICSCHOOL", check_var, c(3, 5, 7, 8))

base$SEX     <- do.call(first_valid, unname(as.list(base[sex_vars])))
base$BIRTHYR <- do.call(first_valid, unname(as.list(base[byear_vars])))
base$PARENT_INT <- as.integer(rowSums(!is.na(base[parent_vars])) > 0)
base$MIG <- ifelse(is.na(base[[mig_var]]), NA_integer_, as.integer(base[[mig_var]] > 0))
base$LOG_POCKET <- log1p(base$t531035)
base$OCC_RESP <- floor(base$p731904_g3 / 1000)
base$OCC_PART <- floor(base$p731954_g14 / 1000)
eur_class <- function(eur, below, above) {
  cl <- ifelse(eur == 0, 0,
               findInterval(eur, c(0, 5000, 10000, 30000, 50000, 1e5, 2e5, 5e5, 1e6)))
  first_valid(cl, below, above)
}
base$ASSET_CL <- eur_class(base$p512301, base$p512303, base$p512304)
base$DEBT_CL  <- eur_class(base$p512601, base$p512603, base$p512604)
# Net wealth (open answers only): can be negative -> signed log
base$NETWEALTH <- signed_log(base$p512301 - base$p512601)
# Household receives state benefits (respondent or partner; 1 yes, 2 no)
base$TRANSFER <- ifelse(base$p731915 %in% 1 | base$p731965 %in% 1, 1L,
                        ifelse(base$p731915 %in% 2 | base$p731965 %in% 2, 0L, NA_integer_))
# Federal state from the district code (first two digits of the 5-digit key)
base$STATE <- floor(base$p751001_g1 / 1000)

derived         <- c("SEX", "BIRTHYR", "PARENT_INT", "MIG", "LOG_POCKET",
                     "ASSET_CL", "DEBT_CL", "NETWEALTH", "TRANSFER")
derived_nominal <- c("OCC_RESP", "OCC_PART", "STATE")

covariates <- c(cov_wave1, cov_wave1_nominal, derived, derived_nominal)
nominal    <- c(cov_wave1_nominal, derived_nominal)

empty <- covariates[vapply(covariates, function(v) all(is.na(base[[v]])), logical(1))]
if (length(empty) > 0)
  warning("Covariates not in the data or empty, skipped: ", paste(empty, collapse = ", "))
covariates <- setdiff(covariates, empty)
nominal    <- intersect(nominal, covariates)

#Outcomes
for (s in all_spec) add(s$name, s$var, s$waves)

# order: plausibility -> dummies (original codes) -> rescaling -> composites
base$BMI <- base$WEIGHT / (base$HEIGHT / 100)^2
base$BMI[!is.na(base$BMI) & (base$BMI < 12 | base$BMI > 60)] <- NA
base$ILLDAYS[!is.na(base$ILLDAYS) & base$ILLDAYS > 20] <- NA    # 4 school weeks

base$ASP_STU_ABI <- dummy(base$ASP_STU_raw, 6)      # wants the Abitur
base$EXP_STU_ABI <- dummy(base$EXP_STU_raw, 6)      # expects the Abitur
base$ASP_PAR_ABI <- dummy(base$ASP_PAR_raw, 3)      # parent wants the Abitur
base$EXP_PAR_ABI <- dummy(base$EXP_PAR_raw, 3)
# ABITUR = 1 if Abitur/FHR is reported in any wave or school episode;
# 0 only if the student is still observed at or after abi_cutoff without it;
# NA otherwise (left the panel before the regular Abitur date)
abi_cutoff <- 9   # wave by which students on the regular track have finished the Abitur
ab   <- store[["tf11105"]]
ab   <- ab[!is.na(ab$value) & ab$wave %in% 3:16, ]
got  <- tapply(ab$value %in% 1:2, ab$id_t, any)
last <- tapply(ab$wave, ab$id_t, max)
got  <- unname(got[base$ID_t]); last <- unname(last[base$ID_t])
base$ABITUR <- ifelse(got %in% TRUE, 1L,
                      ifelse(!is.na(last) & last >= abi_cutoff, 0L, NA_integer_))
base$SMOKE_EVER  <- dummy(base$SMOKE_raw, 1)
base$DRUNK_any   <- dummy(base$DRUNK, 2:5)          # ever been drunk
base$ASP_ABI_W1  <- dummy(base$ASP_W1_raw, 4)       # placebo: wants the Abitur, wave 1
base$EXP_ABI_W1  <- dummy(base$EXP_W1_raw, 4)

for (v in c("GER_G10", "MATH_G10", "GER_G12", "MATH_G12", "GER_G8", "MATH_G8")) {
  base[[v]][!is.na(base[[v]]) & !base[[v]] %in% 1:6] <- NA
  base[[v]] <- 7 - base[[v]]                        # -> 1 insufficient ... 6 very good
}
base$HEALTH <- 6 - base$HEALTH_raw                  # -> 1 very poor ... 5 very good

both <- function(a, b) rowMeans(cbind(a, b))        # NA unless both are present
z    <- function(x) as.numeric(scale(x))
base$GPA_G10  <- both(base$GER_G10, base$MATH_G10)
base$GPA_G12  <- both(base$GER_G12, base$MATH_G12)
base$GPA_G8   <- both(base$GER_G8,  base$MATH_G8)
base$RMCOMP12 <- both(z(base$MATH12), z(base$READ12))   # mirrors NELS F22XCOMP

outcomes <- c("READ9", "MATH12", "READ12", "RMCOMP12",
              "GER_G10", "MATH_G10", "GPA_G10", "GER_G12", "MATH_G12", "GPA_G12",
              "ASP_STU_ABI", "EXP_STU_ABI", "ASP_PAR_ABI", "EXP_PAR_ABI", "ABITUR",
              "LIFESAT", "SELFEST", "SC_SCHOOL", "SC_GERMAN", "SC_MATH",
              "BF_EXTRA", "BF_AGREE", "BF_CONSC", "BF_NEURO", "BF_OPEN",
              "LOC_INT", "LOC_EXT",
              "HEALTH", "BMI", "SMOKE_EVER", "ALCOHOL", "DRUNK", "DRUNK_any",
              "SPORT", "ILLDAYS")
placebo_outcomes <- c("MATH9_W1", if (nzchar(sci_w1_var)) "SCI9_W1", "HEIGHT_W2",
                      "GER_G8", "MATH_G8", "GPA_G8",
                      "ASP_ABI_W1", "EXP_ABI_W1", "LIFESAT_W1", "SELFEST_W1",
                      "SC_SCHOOL_W1", "SC_GERMAN_W1", "SC_MATH_W1",
                      "BF_EXTRA_W1", "BF_AGREE_W1", "BF_CONSC_W1", "BF_NEURO_W1",
                      "BF_OPEN_W1")
has_data <- function(v) v[vapply(v, function(x) sum(!is.na(base[[x]])) > 0, logical(1))]
# plausibility: body height in cm
base$HEIGHT_W2[!is.na(base$HEIGHT_W2) & (base$HEIGHT_W2 < 120 | base$HEIGHT_W2 > 220)] <- NA
dropped <- setdiff(c(outcomes, placebo_outcomes), has_data(c(outcomes, placebo_outcomes)))
if (length(dropped) > 0)
  warning("Outcomes without any data, skipped: ", paste(dropped, collapse = ", "))
outcomes         <- has_data(outcomes)
placebo_outcomes <- has_data(placebo_outcomes)

higher_of <- function(v) {
  h <- stats::setNames(rep("better", length(v)), v)
  h[v %in% higher_is_worse]   <- "worse"
  h[v %in% higher_is_neither] <- "neither"
  h
}
# placebo outcomes and the treatment intensity must never be covariates
stopifnot(!any(c(placebo_outcomes, "MUSIC_DAYS", "MUSICSCHOOL", treat_var) %in% covariates))

#Designs
placebo <- list(data = base, covariates = covariates, nominal = nominal,
                outcomes = placebo_outcomes, higher = higher_of(placebo_outcomes))
# value-added: wave-1 measures as covariates (GPA_G8 left out: it is the mean
# of GER_G8 and MATH_G8; HEIGHT_W2 left out: wave 2, and not a prior outcome)
lag_cov <- c(covariates, setdiff(placebo_outcomes, c("GPA_G8", "HEIGHT_W2")))
lagged  <- list(data = base, covariates = lag_cov, nominal = nominal,
                outcomes = outcomes, higher = higher_of(outcomes))

#Report
cat("\nStudents with a treatment record in wave ", treat_wave, ": ", n_raw, "\n", sep = "")
cat("Analysis sample (valid treatment):", nrow(base), "| D = 1 (music on 1+ days):",
    sum(base$D), "| share:", round(mean(base$D), 3), "\n")
cat("Days with music among D = 1:\n")
print(summary(base$MUSIC_DAYS[base$D == 1]))
cat("With parent interview in wave 1:", sum(base$PARENT_INT), "\n")
cat("Treatment check: music-school lessons outside school (t27111a, first of",
    "waves 3/5/7/8; 1 yes, 2 no) by D:\n")
print(table(MUSICSCHOOL = base$MUSICSCHOOL, D = base$D, useNA = "ifany"))
cat("Sex by source (rows with a value):\n")
print(colSums(!is.na(base[sex_vars])))
cat("Covariates:", length(covariates), "| nominal:", length(nominal), "\n")
cat("Complete cases on all covariates:", sum(complete.cases(base[covariates])), "\n")
cat("Covariate ranges (a 4-digit code where a scale is expected is a coding problem):\n")
print(t(sapply(base[covariates], range, na.rm = TRUE)))
miss_share <- sort(100 * colMeans(is.na(base[covariates])), decreasing = TRUE)
cat("\nTop 15 covariates by share missing (%):\n")
print(round(head(miss_share, 15), 1))

cat("\nOutcomes:", length(outcomes), "| observed:\n")
print(colSums(!is.na(base[outcomes])))
cat("Outcome ranges after recoding (WLE scores should lie roughly in -6..6):\n")
print(t(sapply(base[outcomes], range, na.rm = TRUE)))
cat("Outcome observed, by treatment (differential attrition):\n")
print(round(sapply(base[outcomes], function(y) tapply(!is.na(y), base$D, mean)), 2))

cat("\n--- Placebo design (wave-1 measures) ---\n")
print(colSums(!is.na(base[placebo_outcomes])))
print(t(sapply(base[placebo_outcomes], range, na.rm = TRUE)))
has_school <- !all(is.na(base$ID_i))
if (has_school)
  cat("\nSchools (ID_i):", length(unique(base$ID_i)), "-> can be used as cluster_var\n")

saveRDS(list(data = base, covariates = covariates, nominal = nominal,
             outcomes = outcomes, higher = higher_of(outcomes),
             placebo = placebo, lagged = lagged,
             cluster_var = if (has_school) "ID_i" else NULL), out_file)

print(table(ABITUR = base$ABITUR, useNA = "ifany"))
