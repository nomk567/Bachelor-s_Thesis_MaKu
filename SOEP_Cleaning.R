suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
})

source("paths.R")
SOEP     <- soep_dir
LOG_FILE <- soep_log
OUT_FILE <- soep_clean
if (!dir.exists(SOEP)) stop("SOEP folder not found: ", SOEP)

REFAGE       <- 5       # global REFAGE
NEW_STARTERS <- 0       # global NEW_STARTERS
MV           <- -9:-1   # global MV "-9/-1"

EMULATE_STATA_FLOAT <- TRUE

if (nzchar(LOG_FILE)) sink(LOG_FILE, split = TRUE)


## ---- Helpers that mimic Stata ----------------------------------------------
say <- function(...) cat(..., "\n", sep = "")
tab <- function(..., name = NULL) {                            # tab ..., missing
  print(if (is.null(name)) table(..., useNA = "ifany") else table(..., useNA = "ifany", dnn = name))
}
dup_report <- function(x) {                                    # duplicates report
  k <- table(table(x, useNA = "ifany"))       # number of groups with 1, 2, ... copies
  copies <- as.integer(names(k)); obs <- copies * as.integer(k)
  print(data.frame(copies = copies, observations = obs, surplus = obs - as.integer(k)),
        row.names = FALSE)
}
summ <- function(d, vars) {                                    # summarize
  vars <- vars[vars %in% names(d)]
  if (!length(vars)) return(invisible(NULL))
  s <- t(vapply(vars, function(v) {
    x <- d[[v]]; x <- x[!is.na(x)]
    c(Obs = length(x),
      Mean = if (length(x)) mean(x) else NA,
      SD   = if (length(x) > 1) sd(x) else NA,
      Min  = if (length(x)) min(x) else NA,
      Max  = if (length(x)) max(x) else NA)
  }, numeric(5)))
  print(s)
}

# Stata float storage: round to single precision
fl <- function(x) {
  x <- as.numeric(x)
  x[!is.finite(x)] <- NA          # NaN/Inf are missing in Stata
  if (!EMULATE_STATA_FLOAT) return(x)
  ok <- !is.na(x)
  if (any(ok)) {
    x[ok] <- readBin(writeBin(x[ok], raw(), size = 4L), "double",
                     n = sum(ok), size = 4L)
  }
  x
}

# Stata comparison x > y, missing counts as +infinity
st_gt <- function(x, y) {
  x[is.na(x)] <- Inf
  y[is.na(y)] <- Inf
  x > y
}
inrange <- function(x, lo, hi) !is.na(x) & x >= lo & x <= hi  # Stata inrange()
inlist  <- function(x, ...) !is.na(x) & x %in% c(...)          # Stata inlist()

# gen y = value if cond      (y missing where cond is not true)
gen_if <- function(value, cond) {
  value[!(cond %in% TRUE)] <- NA
  value
}
# gen byte y = (cond) if valid
ind <- function(cond, valid) gen_if(as.integer(cond), valid)

# mvdecode vars, mv(...)
mvdecode <- function(d, vars, mv = MV) {
  for (v in vars) {
    x <- d[[v]]
    x[x %in% mv] <- NA
    d[[v]] <- x
  }
  d
}

# isid vars   (no missing values, no duplicates)
isid <- function(d, vars, what = "") {
  if (anyNA(d[vars]))
    stop(what, ": missing values in ", paste(vars, collapse = " "), call. = FALSE)
  if (vctrs::vec_duplicate_any(d[vars]))
    stop(what, ": ", paste(vars, collapse = " "),
         " do not uniquely identify the observations", call. = FALSE)
  invisible(TRUE)
}

# egen row functions
rmat       <- function(d, vars) as.matrix(d[vars])
row_nonmiss <- function(d, vars) rowSums(!is.na(rmat(d, vars)))
row_total  <- function(d, vars) rowSums(rmat(d, vars), na.rm = TRUE)   # missing -> 0
any_count  <- function(d, vars, value) rowSums(rmat(d, vars) == value, na.rm = TRUE)
row_mean   <- function(d, vars) {
  m <- rmat(d, vars)
  n <- rowSums(!is.na(m))
  out <- rowSums(m, na.rm = TRUE) / n
  out[n == 0] <- NA
  out
}
# egen z = std(x)   (sample SD, like Stata)
std <- function(x) {
  z <- (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
  fl(z)
}

# bysort by (sortvars): keep if _n == 1   (last = TRUE: keep if _n == _N)
keep_first <- function(d, by, sortvars, last = FALSE, what = "") {
  keys <- c(by, sortvars)
  o <- do.call(order, c(unname(as.list(d[keys])), list(na.last = TRUE)))
  d <- d[o, , drop = FALSE]
  n <- nrow(d)
  pick <- if (last) !duplicated(d[[by]], fromLast = TRUE) else !duplicated(d[[by]])
  if (n > 1) {
    same <- rep(TRUE, n - 1)                  # row i equal to row i+1 on all keys
    for (v in keys) {
      a <- d[[v]][-n]; b <- d[[v]][-1]
      same <- same & ((is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b))
    }
    tied <- if (last) c(FALSE, same) else c(same, FALSE)
    if (any(pick & tied))
      warning(what, ": ", sum(pick & tied), " groups have exact ties in (",
              paste(keys, collapse = " "), "); Stata's choice is arbitrary there",
              call. = FALSE)
  }
  d[pick, , drop = FALSE]
}

# merge 1:1 / m:1 by using ..., keep(master match) or keep(match)
# Stata keeps master values for non-key variables that exist in both files.
stata_merge <- function(master, using, by, type = c("m:1", "1:1"),
                        keep = c("master match", "match"), gen = NULL) {
  type <- match.arg(type); keep <- match.arg(keep)
  if (vctrs::vec_duplicate_any(using[by]))
    stop("merge ", type, ": ", paste(by, collapse = " "),
         " do not uniquely identify observations in the using data", call. = FALSE)
  if (type == "1:1" && vctrs::vec_duplicate_any(master[by]))
    stop("merge 1:1: ", paste(by, collapse = " "),
         " do not uniquely identify observations in the master data", call. = FALSE)
  common <- setdiff(intersect(names(master), names(using)), by)
  if (length(common)) using <- using[setdiff(names(using), common)]
  using$.in_using <- TRUE
  rel <- if (type == "1:1") "one-to-one" else "many-to-one"
  out <- if (keep == "match") {
    inner_join(master, using, by = by, na_matches = "na", relationship = rel)
  } else {
    left_join(master, using, by = by, na_matches = "na", relationship = rel)
  }
  matched <- !is.na(out$.in_using)
  out$.in_using <- NULL
  if (!is.null(gen)) out[[gen]] <- ifelse(matched, 3L, 1L)   # _merge codes 1 / 3
  out
}

## ---- Reading .dta files ----------------------------------------------------
.dta_vars  <- new.env()
.dta_cache <- new.env()
dta_file <- function(file) file.path(SOEP, paste0(file, ".dta"))

# describe using file, varlist  -> r(varlist)
dta_varlist <- function(file) {
  if (is.null(.dta_vars[[file]]))
    .dta_vars[[file]] <- names(read_dta(dta_file(file), n_max = 0))
  .dta_vars[[file]]
}

# use varlist using file  (file order, plain numeric vectors, no labels)
use_vars <- function(file, vars) {
  allv <- dta_varlist(file)
  vars <- unique(vars)
  miss <- setdiff(vars, allv)
  if (length(miss))
    stop("variable ", paste(miss, collapse = " "), " not found in ", file, ".dta",
         call. = FALSE)
  keep <- allv[allv %in% vars]
  id <- paste(file, paste(keep, collapse = " "))
  if (is.null(.dta_cache[[id]])) {
    d <- read_dta(dta_file(file), col_select = all_of(keep))
    d <- lapply(d[keep], function(x) {
      x <- zap_labels(x)
      if (is.double(x)) x[is.na(x)] <- NA      # .a-.z -> plain NA
      attributes(x) <- NULL
      x
    })
    .dta_cache[[id]] <- as_tibble(d)
  }
  .dta_cache[[id]]
}


## ---- Helper programs ----------------------------------------

# add_exact
add_exact <- function(d, file, idvars, newids, vars, prefix = "", keepcodes = FALSE) {
  u <- use_vars(file, c(idvars, vars))
  if (!keepcodes) u <- mvdecode(u, vars)
  old <- c(idvars, vars)
  new <- c(newids, paste0(prefix, vars))
  names(u) <- new[match(names(u), old)]
  isid(u, newids, file)
  stata_merge(d, u, by = newids, type = "m:1")
}

# nearest_wave
nearest_wave <- function(d, file, key, usekey, vars, tag, prefix = "",
                         ref = "syear_c", maxdist = 99, before = FALSE,
                         upper = NULL, keepcodes = FALSE) {
  sy <- paste0("syear_", tag)
  dv <- paste0("d_", tag)
  u <- use_vars(file, c(usekey, "syear", vars))
  if (!keepcodes) u <- mvdecode(u, vars)
  # keep only waves with at least one valid answer (v >= 0 & v < .)
  nvalid <- Reduce(`+`, lapply(vars, function(v) !is.na(u[[v]]) & u[[v]] >= 0))
  u <- u[nvalid > 0, , drop = FALSE]
  old <- c(usekey, "syear", vars)
  new <- c(key, sy, paste0(prefix, vars))
  names(u) <- new[match(names(u), old)]
  # joinby keeps master values for variables in both files
  common <- setdiff(intersect(names(d), names(u)), key)
  if (length(common)) u <- u[setdiff(names(u), common)]
  # only using rows with a key in master can be joined (speed only)
  u <- u[u[[key]] %in% d[[key]], , drop = FALSE]
  # joinby key using t, unmatched(master)
  j <- left_join(d, u, by = key, na_matches = "na", relationship = "many-to-many")
  dist <- abs(j[[sy]] - j[[ref]])
  if (before)          dist[st_gt(j[[sy]], j[[ref]])]   <- NA
  if (!is.null(upper)) dist[st_gt(j[[sy]], j[[upper]])] <- NA
  j[[dv]] <- as.integer(dist)
  j <- keep_first(j, "pid", c(dv, sy), what = paste("nearest_wave", tag))
  far <- st_gt(j[[dv]], maxdist)            # d > maxdist, missing d counts as far
  for (v in paste0(prefix, vars)) j[[v]][far] <- NA
  j[[sy]][far] <- NA
  j[[dv]][far] <- NA
  isid(j, "pid", paste("nearest_wave", tag))
  j
}

# mkscale: mean of 1-7 items, reversed items 8 - x
mkscale <- function(d, newvar, items, reverse = character(0), minitems = 1) {
  for (v in items) {
    if (!v %in% names(d)) {
      say(newvar, " not built, ", v, " not in the data")
      return(d)
    }
    x <- d[[v]]
    if (sum(!inrange(x, 1, 7) & !is.na(x)) > 0) {
      say(newvar, " not built, ", v, " has values outside 1-7")
      return(d)
    }
  }
  m <- do.call(cbind, lapply(items, function(v) if (v %in% reverse) 8 - d[[v]] else d[[v]]))
  n <- rowSums(!is.na(m))
  out <- rowSums(m, na.rm = TRUE) / n
  out[!(n >= minitems) | n == 0] <- NA
  d[[newvar]] <- fl(out)
  d
}

# add_childq
add_childq <- function(d, file, vars, minage, maxage, tag, prefix, latest = FALSE) {
  allv  <- dta_varlist(file)
  found <- vars[vars %in% allv]
  miss  <- setdiff(vars, allv)
  if (length(miss)) say(file, ": not found: ", paste(miss, collapse = " "))
  if (!length(found)) {
    say(file, ": none of the requested variables found")
    return(d)
  }
  sy <- paste0("syear_", tag)
  ag <- paste0("age_", tag)
  u <- use_vars(file, c("pid", "syear", found))
  u <- mvdecode(u, found)
  u <- stata_merge(u, use_vars("raw/ppfad", c("pid", "gebjahr")), by = "pid",
                   type = "m:1", keep = "match")
  u$.age <- as.integer(gen_if(u$syear - u$gebjahr, st_gt(u$gebjahr, 0)))
  u <- u[inrange(u$.age, minage, maxage), , drop = FALSE]
  u <- u[row_nonmiss(u, found) > 0, , drop = FALSE]
  u <- keep_first(u, "pid", "syear", last = latest, what = paste("add_childq", tag))
  names(u)[names(u) == "syear"] <- sy
  names(u)[names(u) == ".age"]  <- ag
  names(u)[match(found, names(u))] <- paste0(prefix, found)
  u <- u[names(u) %in% c("pid", sy, ag) | startsWith(names(u), prefix)]
  isid(u, "pid", file)
  d <- stata_merge(d, u, by = "pid", type = "1:1")
  say(file, " (", tag, "): ", sum(!is.na(d[[sy]])))
  d
}


## =============================================================================
## Youth questionnaire                                            
## =============================================================================
treat_var <- "jl0074"
jvars   <- c("jl0151", "jl0168", "jl0169", "jl0170", "jl0437")
contact <- c("jl0171", "jl0172", "jl0173", "jl0174", "jl0175")
engage  <- c("jl0138", "jl0139", "jl0140", "jl0141", "jl0142", "jl0143",
             "jl0144", "jl0145", "jl0146")
ygrades <- c("jl0152", "jl0154", "jl0156")
ybig5   <- paste0("jl0", 365:380)
yother  <- c("jl0058", "jl0066", "jl0131", "jl0223_h", "jl0224_h")
yvars   <- c(ygrades, ybig5, yother)

allj     <- dta_varlist("jugendl")
yfound   <- yvars[yvars %in% allj]
ymissing <- setdiff(yvars, allj)
say("Found:     ", paste(yfound, collapse = " "))
say("Not found: ", paste(ymissing, collapse = " "))
efound   <- engage[engage %in% allj]
say("School engagement items not found: ", paste(setdiff(engage, allj), collapse = " "))

df <- use_vars("jugendl", c("pid", "syear", treat_var, jvars, contact, yfound, efound))
names(df)[names(df) == "syear"] <- "syear_y"
say("School engagement items loaded: ", paste(efound, collapse = " "))

# Parent's contact with school (raw codes: 1 ticked, -2 not ticked)
df$p_evening  <- ind(df$jl0171 == 1, inlist(df$jl0171, 1, -2))
df$p_office   <- ind(df$jl0172 == 1, inlist(df$jl0172, 1, -2))
df$p_visit    <- ind(df$jl0173 == 1, inlist(df$jl0173, 1, -2))
df$p_involved <- ind(df$jl0174 == 1, inlist(df$jl0174, 1, -2))
df$p_none     <- ind(df$jl0175 == 1, inlist(df$jl0175, 1, -2))
pvars <- c("p_evening", "p_office", "p_visit", "p_involved", "p_none")
ticks <- row_total(df, pvars)                 # nothing ticked -> missing
for (p in pvars) df[[p]][ticks == 0] <- NA
df <- df[setdiff(names(df), contact)]

# Alternative treatment
if (!"jl0143" %in% names(df)) {
  say("jl0143 not in jugendl -- treat_school not built")
} else {
  df$treat_school <- ind(df$jl0143 == 1, inlist(df$jl0143, 1, -2))
  eticks <- any_count(df, efound, 1)         # nothing ticked in the battery
  df$treat_school[eticks == 0] <- NA
  tab(jl0143 = df$jl0143, treat_school = df$treat_school)
  tab(syear_y = df$syear_y, treat_school = df$treat_school)
}
if (length(efound)) df <- df[setdiff(names(df), efound)]

df <- mvdecode(df, c(treat_var, jvars, yfound))

# Treatment
df$treat <- ind(df$jl0074 == 1, inlist(df$jl0074, 1, 2))
tab(jl0074 = df$jl0074, treat = df$treat)

# Earliest treatment answer
say("duplicates report pid:"); dup_report(df$pid)
df$.notreat <- as.integer(is.na(df$treat))
df <- keep_first(df, "pid", c(".notreat", "syear_y"), what = "jugendl")
df$.notreat <- NULL
isid(df, "pid", "jugendl")


## =============================================================================
## Mother child questionnaire (age 9/10)                          
## =============================================================================
cl <- use_vars("childl", c("pid", "syear", "cld0031"))
cl <- stata_merge(cl, use_vars("raw/ppfad", c("pid", "gebjahr")), by = "pid",
                  type = "m:1", keep = "match")
cl$kidage <- fl(gen_if(cl$syear - cl$gebjahr, st_gt(cl$gebjahr, 0)))
cl <- cl[inlist(cl$kidage, 9, 10), , drop = FALSE]
cl <- mvdecode(cl, "cld0031", mv = -9:-1)
cl <- cl[!is.na(cl$cld0031), , drop = FALSE]
cl <- keep_first(cl, "pid", "syear", what = "childl")
isid(cl, "pid", "childl")
names(cl)[names(cl) == "syear"]   <- "syear_c"
names(cl)[names(cl) == "kidage"]  <- "c10_kidage"
names(cl)[names(cl) == "cld0031"] <- "c10_cld0031"
cl <- cl[names(cl) %in% c("pid", "syear_c") | startsWith(names(cl), "c10_")]

df <- stata_merge(df, cl, by = "pid", type = "1:1", gen = "m_childl")
tab(m_childl = df$m_childl)

# Reference year for all "current" covariates = year of the youth interview
names(df)[names(df) == "syear_c"] <- "syear_c10"
df$syear_c <- fl(df$syear_y)


## =============================================================================
## Child characteristics, parent IDs                             
## =============================================================================
df <- add_exact(df, "raw/ppfad", "pid", "pid", c("gebjahr", "migback", "sex"), prefix = "k_")

df$yr_ref <- as.integer(gen_if(df$k_gebjahr + REFAGE, !is.na(df$k_gebjahr)))

# Mother and father ID (bioparen)
momid <- "mnr1"
dadid <- gsub("m", "f", momid, fixed = TRUE)   # subinstr: "mnr1" -> "fnr1"
allbp <- dta_varlist("bioparen")
if (!dadid %in% allbp) {
  dadid <- "fnr1"
  if (!dadid %in% allbp) stop("father ID not found")
}
say("mother ID: ", momid, "  father ID: ", dadid)
df <- stata_merge(df, use_vars("bioparen", c("pid", momid, dadid)), by = "pid", type = "m:1")
names(df)[names(df) == momid] <- "mpid"
names(df)[names(df) == dadid] <- "fpid"
df$mpid[which(df$mpid < 0)] <- NA
df$fpid[which(df$fpid < 0)] <- NA
say("missing mpid: ", sum(is.na(df$mpid)))
say("missing fpid: ", sum(is.na(df$fpid)))

df <- add_exact(df, "ppathl", c("pid", "syear"), c("pid", "syear_c"), "psample", prefix = "k_")


## =============================================================================
## Mother characteristics                                          
## =============================================================================
df <- add_exact(df, "raw/ppfad", "pid", "mpid", c("gebjahr", "migback"), prefix = "m_")

# Education
df <- nearest_wave(df, "pgen", key = "mpid", usekey = "pid",
                   vars = c("pgisced97", "pgpsbil", "pgpbbil01", "pgpbbil02"),    
                   tag = "edu", prefix = "m_", keepcodes = TRUE)
df <- mvdecode(df, c("m_pgisced97", "m_pgpsbil"), mv = -9:-1)
df <- mvdecode(df, c("m_pgpbbil01", "m_pgpbbil02"), mv = c(-9:-3, -1))

# Big Five
bf <- paste0("plh0", 212:226)
df <- nearest_wave(df, "pl", key = "mpid", usekey = "pid", vars = bf, tag = "bf", prefix = "m_")

# Cultural participation and own music
df <- nearest_wave(df, "pl", key = "mpid", usekey = "pid", vars = c("pli0090_h", "pli0093_h"),
                   tag = "cult", prefix = "m_", before = TRUE)


## =============================================================================
## Father characteristics                                       
## =============================================================================
df <- add_exact(df, "raw/ppfad", "pid", "fpid", c("gebjahr", "migback"), prefix = "f_")
df <- nearest_wave(df, "pl", key = "fpid", usekey = "pid", vars = bf, tag = "fbf", prefix = "f_")


## =============================================================================
## Childhood SES characteristics (wave closest to child age REFAGE)  
## =============================================================================
ses <- c("pgisced97", "pgisei88", "pgisei08", "pgemplst", "pgtatzeit")
df <- nearest_wave(df, "pgen", key = "mpid", usekey = "pid", vars = ses, tag = "mses",
                   prefix = "m6_", ref = "yr_ref", upper = "syear_y")
df <- nearest_wave(df, "pgen", key = "fpid", usekey = "pid", vars = ses, tag = "fses",
                   prefix = "f6_", ref = "yr_ref", upper = "syear_y")


## =============================================================================
## Household, region, siblings                                      
## =============================================================================
df <- add_exact(df, "ppathl", c("pid", "syear"), c("pid", "syear_c"), "hid")
names(df)[names(df) == "hid"] <- "hid_c"
df <- add_exact(df, "hgen",    c("hid", "syear"), c("hid_c", "syear_c"), c("hghinc", "hgroom"))
df <- add_exact(df, "regionl", c("hid", "syear"), c("hid_c", "syear_c"), c("regtyp", "bula_ew", "bula"))

df <- nearest_wave(df, "hl", key = "hid_c", usekey = "hid", vars = "hlf0197", tag = "hl")

# intended: keep(master match) nogen  (see header)
df <- stata_merge(df, use_vars("biosib", c("pid", "num_sib", "pos_sib")), by = "pid", type = "m:1")
df <- mvdecode(df, c("num_sib", "pos_sib"))

# Household when child is young
df$kpid <- df$pid
df <- nearest_wave(df, "ppathl", key = "kpid", usekey = "pid", vars = "hid", tag = "hh6",
                   prefix = "e_", ref = "yr_ref", upper = "syear_y")
df$kpid <- NULL
df <- add_exact(df, "hgen",    c("hid", "syear"), c("e_hid", "syear_hh6"),
                c("hghinc", "hgroom", "hgtyp1hh"), prefix = "e_")
df <- add_exact(df, "hbrutto", c("hid", "syear"), c("e_hid", "syear_hh6"), "hhgr", prefix = "e_")


## =============================================================================
## Child information (bioagel, biopupil)        
## =============================================================================
# Birthweight placebo
df <- add_childq(df, "bioagel", vars = c("weightb", "birthpw"), minage = 0, maxage = 17,
                 tag = "birth", prefix = "b_")

# Mother reported marks etc. at age 9/10
behav <- paste0("behav", 1:18)
df <- add_childq(df, "bioagel",
                 vars = c("lamark", "matmark", "probgra3", "hwsupprt", "chhealth", "freqact6",
                          paste0("conscho", 1:7), behav),
                 minage = 9, maxage = 10, tag = "ma10", prefix = "c10b_")

# Child reported grades at age 11-14 (latest)
df <- add_childq(df, "biopupil", vars = c("lamark", "matmark"), minage = 11, maxage = 14,
                 tag = "pu", prefix = "pu_", latest = TRUE)


## =============================================================================
## Covariates                                                     
## =============================================================================
# Child
df$k_female  <- ind(df$k_sex == 2, !is.na(df$k_sex))
tab(k_migback = df$k_migback)
df$k_mig     <- ind(inlist(df$k_migback, 2, 3), !is.na(df$k_migback))
df$firstborn <- ind(df$pos_sib == 1, !is.na(df$pos_sib))

# Mother: age at birth, migration
df$m_agebirth <- fl(df$k_gebjahr - df$m_gebjahr)
df$m_mig      <- ind(inlist(df$m_migback, 2, 3), !is.na(df$m_migback))

# Mother: education (ISCED-97, 0-2 low, 3-4 middle, 5-6 high)
df$m_edu_low  <- ind(inrange(df$m_pgisced97, 0, 2), !is.na(df$m_pgisced97))
df$m_edu_mid  <- ind(inrange(df$m_pgisced97, 3, 4), !is.na(df$m_pgisced97))
df$m_edu_high <- ind(inrange(df$m_pgisced97, 5, 6), !is.na(df$m_pgisced97))

# Mother: Big Five (at least 2 of the 3 items answered)
df <- mkscale(df, "m_consc", c("m_plh0212", "m_plh0218", "m_plh0222"), reverse = "m_plh0218", minitems = 2)
df <- mkscale(df, "m_extra", c("m_plh0213", "m_plh0219", "m_plh0223"), reverse = "m_plh0223", minitems = 2)
df <- mkscale(df, "m_agree", c("m_plh0214", "m_plh0217", "m_plh0224"), reverse = "m_plh0214", minitems = 2)
df <- mkscale(df, "m_open",  c("m_plh0215", "m_plh0220", "m_plh0225"),                        minitems = 2)
df <- mkscale(df, "m_neuro", c("m_plh0216", "m_plh0221", "m_plh0226"), reverse = "m_plh0226", minitems = 2)

# Mother: culture and own music
tab(m_pli0090_h = df$m_pli0090_h)
tab(m_pli0093_h = df$m_pli0093_h)
df$m_cult_monthly  <- ind(inlist(df$m_pli0090_h, 1, 2, 3), !is.na(df$m_pli0090_h))
df$m_music_monthly <- ind(inlist(df$m_pli0093_h, 1, 2, 3), !is.na(df$m_pli0093_h))

# Father: age at birth, migration, Big Five
df$f_agebirth <- fl(gen_if(df$k_gebjahr - df$f_gebjahr, st_gt(df$f_gebjahr, 0)))
df$f_mig      <- ind(inlist(df$f_migback, 2, 3), !is.na(df$f_migback))
df <- mkscale(df, "f_consc", c("f_plh0212", "f_plh0218", "f_plh0222"), reverse = "f_plh0218", minitems = 2)
df <- mkscale(df, "f_extra", c("f_plh0213", "f_plh0219", "f_plh0223"), reverse = "f_plh0223", minitems = 2)
df <- mkscale(df, "f_agree", c("f_plh0214", "f_plh0217", "f_plh0224"), reverse = "f_plh0214", minitems = 2)
df <- mkscale(df, "f_open",  c("f_plh0215", "f_plh0220", "f_plh0225"),                        minitems = 2)
df <- mkscale(df, "f_neuro", c("f_plh0216", "f_plh0221", "f_plh0226"), reverse = "f_plh0226", minitems = 2)
df$no_father_id <- as.integer(is.na(df$fpid))
summ(df, "d_fbf")
if ("f_consc" %in% names(df))
  say("fpid known but f_consc missing: ", sum(!is.na(df$fpid) & is.na(df$f_consc)))

# Parents' SES at child age 5
for (p in c("m6", "f6")) {
  pv <- function(s) paste0(p, "_", s)
  # ISCED-1997: 0-2 low, 3-4 middle (reference), 5-6 high
  isced <- df[[pv("pgisced97")]]
  df[[pv("edu_low")]]  <- ind(inrange(isced, 0, 2), !is.na(isced))
  df[[pv("edu_high")]] <- ind(inrange(isced, 5, 6), !is.na(isced))
  # ISEI-88 if available, else ISEI-08 (0 / negative -> missing)
  i88 <- df[[pv("pgisei88")]]; i08 <- df[[pv("pgisei08")]]
  ok88 <- !is.na(i88) & i88 > 0; ok08 <- !is.na(i08) & i08 > 0
  df[[pv("isei")]] <- fl(ifelse(ok88, i88, ifelse(ok08, i08, NA)))
  say(pv("isei"), ": from ISEI-88 ", sum(ok88), ", from ISEI-08 ", sum(!ok88 & ok08),
      ", missing ", sum(!ok88 & !ok08))
  # pgemplst: 1 full-time, 2 part-time, 3 training, 4 marginal, 5 not employed,
  # 6 sheltered workshop (1998-2020), 7 short-time work / Kurzarbeit (2021-2023, SOEP v41).
  # 7 counts as neither full-time, part-time nor not employed.
  emp <- df[[pv("pgemplst")]]
  tab(emp, name = pv("pgemplst"))
  df[[pv("fulltime")]] <- ind(emp == 1,          !is.na(emp))
  df[[pv("parttime")]] <- ind(inlist(emp, 2, 4), !is.na(emp))
  df[[pv("notempl")]]  <- ind(emp == 5,          !is.na(emp))
  hrs <- df[[pv("pgtatzeit")]]
  h <- fl(gen_if(hrs, !is.na(hrs) & hrs >= 0))
  h[df[[pv("notempl")]] %in% 1 & is.na(h)] <- 0
  df[[pv("hours")]] <- h
}
summ(df, c("d_mses", "d_fses"))

# Household now
ln_pos <- function(x) {                      # ln(x) if x > 0 & x < .
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x) & x > 0
  out[ok] <- log(x[ok])
  out
}
df$lhinc       <- fl(ln_pos(df$hghinc))
df$lhinc2      <- fl(df$lhinc^2)
df$books_gt50  <- ind(df$hlf0197 >= 3, !is.na(df$hlf0197))
df$books_gt200 <- ind(df$hlf0197 >= 5, !is.na(df$hlf0197))

# Household at child age 5
df$e_lhinc  <- fl(ln_pos(df$e_hghinc))
df$e_lhinc2 <- fl(df$e_lhinc^2)
tab(e_hgtyp1hh = df$e_hgtyp1hh)
df$e_single <- ind(df$e_hgtyp1hh == 3, !is.na(df$e_hgtyp1hh))
df$e_roompp <- fl(gen_if(df$e_hgroom / df$e_hhgr,
                         !is.na(df$e_hgroom) & df$e_hgroom > 0 &
                           !is.na(df$e_hhgr)   & df$e_hhgr > 0))
df$e_kidage <- fl(df$syear_hh6 - df$k_gebjahr)
summ(df, c("e_kidage", "d_hh6"))

# Region and SOEP sample
tab(bula = df$bula)
tab(k_psample = df$k_psample)

# Track recommendation after primary school
tab(syear_y = df$syear_y, jl0151 = df$jl0151)
df$rec_real <- ind(df$jl0151 == 2, inrange(df$jl0151, 1, 4))
df$rec_gym  <- ind(df$jl0151 == 3, inrange(df$jl0151, 1, 4))
df$rec_none <- ind(df$jl0151 == 4, inrange(df$jl0151, 1, 4))

# Parent's school involvement
df$par_care     <- ind(inlist(df$jl0168, 1, 2),    inrange(df$jl0168, 1, 4))
df$par_nohelp   <- ind(df$jl0169 == 4,             inrange(df$jl0169, 1, 4))
df$par_conflict <- ind(inlist(df$jl0170, 1, 2, 3), inrange(df$jl0170, 1, 4))

df$c10_any_music <- ind(inrange(df$c10_cld0031, 1, 4), !is.na(df$c10_cld0031))

# Birthweight placebo outcomes
if ("b_weightb" %in% names(df)) {
  # implausible values -> missing
  df$b_weightb[!inrange(df$b_weightb, 400, 6000)] <- NA
  summ(df, "b_weightb")                                      # summarize ..., detail
  print(quantile(df$b_weightb, c(.01, .05, .1, .25, .5, .75, .9, .95, .99), na.rm = TRUE))
  df$b_lowbw <- ind(df$b_weightb < 2500, !is.na(df$b_weightb))
}
if ("b_birthpw" %in% names(df)) {
  tab(b_birthpw = df$b_birthpw)
  df$b_birthpw[!inrange(df$b_birthpw, 20, 45)] <- NA
  df$b_preterm <- ind(df$b_birthpw < 37, !is.na(df$b_birthpw))
}

# Age 9/10 grades reported by mother
for (v in c("lamark", "matmark")) {
  src <- paste0("c10b_", v)
  if (src %in% names(df)) df[[paste0("c10_g_", v)]] <- fl(gen_if(df[[src]], inrange(df[[src]], 1, 6)))
}
if (all(c("c10_g_lamark", "c10_g_matmark") %in% names(df)))
  df$c10_gpa <- fl(row_mean(df, c("c10_g_lamark", "c10_g_matmark")))
if ("c10b_probgra3" %in% names(df))
  df$c10_p_abi <- fl(gen_if(df$c10b_probgra3, inrange(df$c10b_probgra3, 1, 7)))
df <- mkscale(df, "c10_hyper",   c("c10b_behav2", "c10b_behav7", "c10b_behav11", "c10b_behav17", "c10b_behav18"),
              reverse = c("c10b_behav17", "c10b_behav18"), minitems = 3)
df <- mkscale(df, "c10_emot",    c("c10b_behav9", "c10b_behav12", "c10b_behav16"), minitems = 2)
df <- mkscale(df, "c10_conduct", c("c10b_behav4", "c10b_behav8"), minitems = 2)
df <- mkscale(df, "c10_peer",    c("c10b_behav5", "c10b_behav13", "c10b_behav15", "c10b_behav10"),
              reverse = "c10b_behav10", minitems = 3)
df <- mkscale(df, "c10_prosoc",  c("c10b_behav1", "c10b_behav3", "c10b_behav6", "c10b_behav14"), minitems = 3)
# Parents' school contact at 9/10: number of contact types ticked
cs <- paste0("c10b_conscho", 1:6)
if (all(cs %in% names(df))) {
  df$c10_contact_n <- as.integer(any_count(df, cs, 1))
  if ("syear_ma10" %in% names(df)) df$c10_contact_n[is.na(df$syear_ma10)] <- NA
}

# Age 11-14 self-reported grades (sensitivity only)
for (v in c("lamark", "matmark")) {
  src <- paste0("pu_", v)
  if (src %in% names(df)) df[[paste0("pu_g_", v)]] <- fl(gen_if(df[[src]], inrange(df[[src]], 1, 6)))
}
if (all(c("pu_g_lamark", "pu_g_matmark") %in% names(df)))
  df$pu_gpa <- fl(row_mean(df, c("pu_g_lamark", "pu_g_matmark")))


## =============================================================================
## Cognitive tests                                               
## =============================================================================
say("cogdj variables: ", paste(dta_varlist("cogdj"), collapse = " "))
cogv <- c("analog", "matrize", "rechenz")
cog <- use_vars("cogdj", c("pid", "syear", cogv))
cog <- mvdecode(cog, cogv, mv = -9:-1)
cog <- cog[row_nonmiss(cog, cogv) > 0, , drop = FALSE]
cog <- keep_first(cog, "pid", "syear", what = "cogdj")
names(cog)[names(cog) == "syear"] <- "syear_cog"
df <- stata_merge(df, cog, by = "pid", type = "1:1", gen = "m_cog")
tab(m_cog = df$m_cog)
df$cog_gap <- as.integer(df$syear_cog - df$syear_y)
tab(cog_gap = df$cog_gap)
df$cog_total <- fl(gen_if(row_total(df, cogv), row_nonmiss(df, cogv) == 3))


## =============================================================================
## Sample                                                  
## =============================================================================
tab(syear_y = df$syear_y, treat = df$treat)
say(nrow(df))
df <- df[!is.na(df$treat), , drop = FALSE]
say(nrow(df))
df <- df[!is.na(df$mpid), , drop = FALSE]
say(nrow(df))
if (NEW_STARTERS) {
  df <- df[df$c10_any_music %in% 0, , drop = FALSE]
  say(nrow(df))
}
tab(treat = df$treat)
if ("treat_school" %in% names(df)) tab(treat = df$treat, treat_school = df$treat_school)
if ("b_weightb" %in% names(df)) tab(syear_y = df$syear_y[!is.na(df$b_weightb)])
say("duplicates report mpid:"); dup_report(df$mpid)


## =============================================================================
## Outcomes from the youth questionnaire                           
## =============================================================================
# Youth Big Five
df <- mkscale(df, "y_consc", c("jl0365", "jl0371", "jl0375"),           reverse = "jl0371", minitems = 2)
df <- mkscale(df, "y_open",  c("jl0368", "jl0373", "jl0378", "jl0380"),                     minitems = 3)
df <- mkscale(df, "y_agree", c("jl0367", "jl0370", "jl0377"),           reverse = "jl0367", minitems = 2)
df <- mkscale(df, "y_extra", c("jl0366", "jl0372", "jl0376"),           reverse = "jl0376", minitems = 2)
df <- mkscale(df, "y_neuro", c("jl0369", "jl0374", "jl0379"),           reverse = "jl0379", minitems = 2)

# Grades
for (v in ygrades) {
  if (v %in% names(df)) {
    tab(df[[v]], name = v)
    df[[paste0("g_", v)]] <- fl(gen_if(df[[v]], inrange(df[[v]], 1, 6)))
  }
}
gvars <- grep("^g_", names(df), value = TRUE)       # egen gpa = rowmean(g_*)
if (length(gvars)) df$gpa <- fl(row_mean(df, gvars))

# Further outcomes
for (v in c("jl0058", "jl0066", "jl0131", "jl0223_h", "jl0224_h")) {
  if (v %in% names(df)) {
    tab(df[[v]], name = v)
    say("syear_y if !missing(", v, "):"); tab(syear_y = df$syear_y[!is.na(df[[v]])])
  }
}

# TV
if ("jl0058" %in% names(df)) {
  df$tv_freq  <- fl(gen_if(6 - df$jl0058, inrange(df$jl0058, 1, 5)))
  df$tv_daily <- ind(df$jl0058 == 1, inrange(df$jl0058, 1, 5))
}
# Reading
if ("jl0066" %in% names(df)) {
  df$read_freq  <- fl(gen_if(6 - df$jl0066, inrange(df$jl0066, 1, 5)))
  df$read_daily <- ind(df$jl0066 == 1, inrange(df$jl0066, 1, 5))
}
# Intended degree
if ("jl0131" %in% names(df)) {
  df$aim_degree <- fl(gen_if(df$jl0131, inrange(df$jl0131, 1, 4)))
  df$aim_abitur <- ind(df$jl0131 == 4, inrange(df$jl0131, 1, 4))
}
# Probabilities for having a job / success
if ("jl0223_h" %in% names(df)) df$p_job     <- fl(gen_if(10 * df$jl0223_h, inrange(df$jl0223_h, 0, 10)))
if ("jl0224_h" %in% names(df)) df$p_success <- fl(gen_if(10 * df$jl0224_h, inrange(df$jl0224_h, 0, 10)))


## =============================================================================
## Standardisation (on the final sample)                          
## =============================================================================
for (v in c("analog", "matrize", "rechenz", "cog_total",
            "y_consc", "y_open", "y_agree", "y_extra", "y_neuro",
            "g_jl0152", "g_jl0154", "g_jl0156", "gpa",
            "b_weightb", "tv_freq", "read_freq", "aim_degree", "p_job", "p_success")) {
  if (v %in% names(df)) df[[paste0("zs_", v)]] <- std(df[[v]])
}
# Parents' Big Five
for (s in c("consc", "extra", "agree", "open", "neuro")) {
  if (paste0("m_", s) %in% names(df)) df[[paste0("z_m_", s)]] <- std(df[[paste0("m_", s)]])
  if (paste0("f_", s) %in% names(df)) df[[paste0("z_f_", s)]] <- std(df[[paste0("f_", s)]])
}
for (v in c("m6_isei", "f6_isei", "c10_hyper", "c10_emot", "c10_conduct", "c10_peer", "c10_prosoc")) {
  if (v %in% names(df)) df[[paste0("z_", v)]] <- std(df[[v]])
}


## =============================================================================
## Checks and export                                            
## =============================================================================
isid(df, "pid", "final data")
tab(treat = df$treat)
summ(df, c("d_edu", "d_bf", "d_cult", "d_hl", "d_fbf", "d_mses", "d_fses", "d_hh6"))
for (v in c("d_edu", "d_bf", "d_cult", "d_hl")) tab(df[[v]], name = v)

mvars <- c("k_female", "k_gebjahr", "k_mig", "firstborn", "num_sib", "m_agebirth",
           "m_mig", "m_edu_low", "m_edu_mid", "m_edu_high", grep("^z_m_", names(df), value = TRUE),
           "m_cult_monthly", "m_music_monthly", "lhinc", "hgroom", "books_gt50",
           "books_gt200", "regtyp", "bula_ew")
say("--- number missing (misstable) ---")
print(vapply(mvars[mvars %in% names(df)], function(v) sum(is.na(df[[v]])), numeric(1)))
summ(df, grep("^zs_", names(df), value = TRUE))

say("\n--- more covariates (number non-missing) ---")
for (v in c("m6_edu_high", "f6_edu_high", "m6_isei", "f6_isei", "m6_fulltime", "f6_fulltime",
            "z_f_open", "f_agebirth", "e_lhinc", "e_single", "e_roompp", "bula", "k_psample",
            "rec_gym", "c10_gpa", "c10_hyper", "c10_contact_n", "pu_gpa", "par_care")) {
  if (v %in% names(df)) say(sprintf("%-14s non-missing: %6.0f", v, sum(!is.na(df[[v]]))))
}
say("\n--- placebo outcomes and alternative treatment ---")
for (v in c("b_weightb", "zs_b_weightb", "b_lowbw", "b_preterm", "treat_school")) {
  if (v %in% names(df)) say(sprintf("%-14s non-missing: %6.0f", v, sum(!is.na(df[[v]]))))
}
tsv <- c("m6_isei", "f6_isei", "e_lhinc", "rec_gym", "c10_gpa", "c10_hyper", "b_weightb")
tsv <- tsv[tsv %in% names(df)]
if (length(tsv)) {
  sp <- split(df[tsv], df$treat)               # tabstat ..., by(treat) statistics(mean count)
  print(do.call(rbind, lapply(names(sp), function(k) {
    m <- rbind(sapply(sp[[k]], function(x) mean(x, na.rm = TRUE)),
               sapply(sp[[k]], function(x) sum(!is.na(x))))
    rownames(m) <- paste0("treat=", k, c(" mean", " N"))
    m
  })))
}

# Final data: sorted by pid (as in Stata), value labels for treatment and merge indicators
df <- df[order(df$pid), , drop = FALSE]
merge_lbl <- c("Master only (1)" = 1L, "Using only (2)" = 2L, "Matched (3)" = 3L,
               "Missing updated (4)" = 4L, "Nonmissing conflict (5)" = 5L)
df$treat <- labelled(df$treat, c("no music" = 0L, "makes music" = 1L))
if ("treat_school" %in% names(df))
  df$treat_school <- labelled(df$treat_school, c("no school ensemble" = 0L, "school ensemble" = 1L))
df$m_childl <- labelled(df$m_childl, merge_lbl)
df$m_cog    <- labelled(df$m_cog, merge_lbl)

write_dta(df, OUT_FILE)
say("saved ", normalizePath(OUT_FILE), ": ", nrow(df), " observations, ", ncol(df), " variables")

rm(list = ls(envir = .dta_cache), envir = .dta_cache)
if (nzchar(LOG_FILE)) sink()
