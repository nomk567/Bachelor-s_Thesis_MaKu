# summary_stats.R
# Summary statistics of the covariates and outcomes for the appendix, one
# table per dataset (all designs stacked). Runs no estimation.
#
# The dataset's AIPW script is run only up to `cfg <- mget(pipeline_settings)`,
# so designs, covariate sets and samples are exactly those of the estimation.
# Values are the original values (missing values reported as % missing);
# nominal variables get one row per level, with the levels of build_W().
# The SMDs before and after weighting are read from <dataset>_03_balance.csv.
#
# Output: <dataset>_08_desc_covariates.csv and <dataset>_08_desc_outcomes.csv
# with n, % missing, mean, sd, quantiles, means and SDs by treatment group,
# smd_obs (on the observed values), var_ratio, and smd_raw / smd_ipw_cf of the
# column in W (smd_na_* for its _NA dummy).

`%||%` <- function(a, b) if (is.null(a)) b else a

# ---- 1. Designs from an AIPW script -------------------------------------------
designs_from_script <- function(script) {
  script <- normalizePath(script, mustWork = TRUE)
  exprs  <- parse(script, keep.source = FALSE)
  is_cfg <- vapply(exprs, function(e)
    grepl("^cfg\\s*<-", paste(deparse(e), collapse = " ")), logical(1))
  if (!any(is_cfg)) stop(script, ": no line `cfg <- mget(pipeline_settings)` found")
  old <- setwd(dirname(script))
  on.exit(setwd(old))
  env <- new.env(parent = globalenv())
  for (e in exprs[seq_len(which(is_cfg)[1] - 1)]) eval(e, env)
  list(dataset = env$dataset, designs = env$designs, get_design = env$get_design,
       out_dir = normalizePath(dirname(env$out_file), mustWork = FALSE))
}

# ---- 2. Statistics --------------------------------------------------------------
var_type <- function(x) {
  v <- unique(x[!is.na(x)])
  if (length(v) <= 2 && all(v %in% c(0, 1))) return("binary")
  if (length(v) <= 15 && all(v == round(v))) return("ordinal")
  "continuous"
}

na_if_nan <- function(x) { x[!is.finite(x)] <- NA_real_; x }

num_stats <- function(x, A, type) {
  x   <- suppressWarnings(as.numeric(x))
  obs <- !is.na(x)
  x1  <- x[obs & A == 1]
  x0  <- x[obs & A == 0]
  q   <- if (any(obs)) stats::quantile(x[obs], c(0, 0.01, 0.5, 0.99, 1), names = FALSE)
         else rep(NA_real_, 5)
  s   <- sqrt((stats::var(x1) + stats::var(x0)) / 2)
  out <- data.frame(
    n_obs = sum(obs), pct_missing = 100 * mean(!obs),
    pct_missing_treated = 100 * mean(!obs[A == 1]),
    pct_missing_control = 100 * mean(!obs[A == 0]),
    mean = mean(x[obs]), sd = stats::sd(x[obs]),
    min = q[1], p01 = q[2], median = q[3], p99 = q[4], max = q[5],
    mean_treated = mean(x1), mean_control = mean(x0),
    sd_treated = stats::sd(x1), sd_control = stats::sd(x0),
    smd_obs = (mean(x1) - mean(x0)) / s,
    var_ratio = stats::var(x1) / stats::var(x0))
  if (type %in% c("binary", "nominal level"))
    out[c("min", "p01", "median", "p99", "max", "var_ratio")] <- NA_real_
  out[] <- lapply(out, na_if_nan)
  out
}

# Levels as in build_W(): NA -> "MISSING", rare levels pooled into "RARE",
# reference = most frequent level
nominal_levels <- function(x, rare_n) {
  x <- as.character(x)
  x[is.na(x)] <- "MISSING"
  n_lvl <- table(x)
  rare  <- setdiff(names(n_lvl)[n_lvl < rare_n], "MISSING")
  if (length(rare) > 1) x[x %in% rare] <- "RARE"
  x
}

describe_covariates <- function(dd, covariates, nominal, rare_n) {
  A <- dd$D
  rows <- list()
  for (v in covariates) {
    if (v %in% nominal) {
      x   <- nominal_levels(dd[[v]], rare_n)
      tab <- table(x)
      ref <- names(which.max(tab))
      for (lv in names(tab)) {
        st <- num_stats(as.integer(x == lv), A, "nominal level")
        st$n_obs <- as.integer(tab[[lv]])
        st[c("pct_missing", "pct_missing_treated", "pct_missing_control")] <- NA_real_
        rows[[length(rows) + 1]] <- cbind(
          data.frame(variable = v, level = lv, is_reference = lv == ref,
                     type = "nominal level",
                     w_column = if (lv == ref || length(tab) < 2) NA_character_
                                else make.names(paste0(v, "_", lv)),
                     na_column = NA_character_),
          st)
      }
    } else {
      x  <- suppressWarnings(as.numeric(dd[[v]]))
      ty <- var_type(x)
      rows[[length(rows) + 1]] <- cbind(
        data.frame(variable = v, level = NA_character_, is_reference = NA,
                   type = ty, w_column = make.names(v),
                   na_column = if (anyNA(x)) make.names(paste0(v, "_NA")) else NA_character_),
        num_stats(x, A, ty))
    }
  }
  do.call(rbind, rows)
}

describe_outcomes <- function(dd, outcomes, higher) {
  do.call(rbind, lapply(outcomes, function(y) {
    x  <- suppressWarnings(as.numeric(dd[[y]]))
    ty <- var_type(x)
    cbind(data.frame(variable = y, type = ty,
                     higher_is = unname(higher[y]) %||% NA_character_),
          num_stats(x, dd$D, ty))
  }))
}

# SMDs of the estimation run (rows of one design in *_03_balance.csv)
add_balance <- function(tab, bal) {
  cols <- c("smd_raw", "smd_ipw_cf", "smd_na_raw", "smd_na_ipw_cf")
  if (is.null(bal)) { tab[cols] <- NA_real_; return(tab) }
  m  <- match(tab$w_column, bal$variable)
  mn <- match(tab$na_column, bal$variable)
  tab$smd_raw       <- bal$smd_raw[m]
  tab$smd_ipw_cf    <- bal$smd_ipw_cf[m]
  tab$smd_na_raw    <- bal$smd_raw[mn]
  tab$smd_na_ipw_cf <- bal$smd_ipw_cf[mn]
  unmatched <- setdiff(bal$variable, c(tab$w_column, tab$na_column))
  if (length(unmatched) > 0)
    warning(length(unmatched), " column(s) of the balance table not matched: ",
            paste(utils::head(unmatched, 10), collapse = ", "))
  tab
}

# ---- 3. One dataset -------------------------------------------------------------
# script     path of the dataset's AIPW script
# out_dir    folder with <dataset>_03_balance.csv; NULL or "" = results folder
#            of the script's spec
# write_dir  folder for the <dataset>_08_*.csv tables; NULL or "" = out_dir
# rare_n     must equal rare_n of build_W() (default 100)
export_summary_stats <- function(script, out_dir = NULL, write_dir = NULL, rare_n = 100) {
  blank <- function(x) is.null(x) || is.na(x) || !nzchar(x)
  s <- designs_from_script(script)
  out_dir   <- if (blank(out_dir)) s$out_dir else normalizePath(out_dir, mustWork = FALSE)
  write_dir <- if (blank(write_dir)) out_dir else normalizePath(write_dir, mustWork = FALSE)
  dir.create(write_dir, recursive = TRUE, showWarnings = FALSE)
  ds <- s$dataset
  f_bal <- file.path(out_dir, paste0(ds, "_03_balance.csv"))
  bal_all <- if (file.exists(f_bal)) utils::read.csv(f_bal, stringsAsFactors = FALSE) else {
    warning(f_bal, " not found: the SMD columns stay empty")
    NULL
  }

  cov_rows <- list()
  out_rows <- list()
  for (d in s$designs) {
    a <- s$get_design(d)
    if (is.null(a)) next
    dd <- a$data                                   # all rows are used (indicator method)
    nominal <- intersect(a$nominal, a$covariates)
    bal <- if (is.null(bal_all)) NULL else
      bal_all[bal_all$design == d & bal_all$row_type == "covariate", , drop = FALSE]
    if (!is.null(bal) && nrow(bal) == 0) bal <- NULL
    head_cols <- data.frame(dataset = ds, design = d, n_design = nrow(dd),
                            n_treated = sum(dd$D == 1), n_control = sum(dd$D == 0))
    ct <- add_balance(describe_covariates(dd, a$covariates, nominal, rare_n), bal)
    cov_rows[[d]] <- cbind(head_cols[rep(1, nrow(ct)), ], ct, row.names = NULL)
    ot <- describe_outcomes(dd, a$outcomes, a$higher)
    out_rows[[d]] <- cbind(head_cols[rep(1, nrow(ot)), ], ot, row.names = NULL)
    cat(ds, d, "| rows:", nrow(dd), "| covariates:", length(a$covariates),
        "| outcomes:", length(a$outcomes), "\n")
  }
  if (length(cov_rows) == 0) return(invisible(NULL))
  cov_tab <- do.call(rbind, cov_rows)
  out_tab <- do.call(rbind, out_rows)
  rownames(cov_tab) <- rownames(out_tab) <- NULL
  cov_tab$na_column <- NULL
  f_cov <- file.path(write_dir, paste0(ds, "_08_desc_covariates.csv"))
  f_out <- file.path(write_dir, paste0(ds, "_08_desc_outcomes.csv"))
  utils::write.csv(cov_tab, f_cov, row.names = FALSE)
  utils::write.csv(out_tab, f_out, row.names = FALSE)
  cat("Written:", f_cov, "\nWritten:", f_out, "\n")
  invisible(list(covariates = cov_tab, outcomes = out_tab))
}

# ---- 4. Run (after the main runs of the AIPW scripts) ---------------------------
code_dir <- "."
scripts  <- file.path(code_dir, c("NEPS_AIPW.R", "SOEP_AIPW.R", "NELS_AIPW.R", "ECLS_AIPW.R"))
for (sc in scripts)
  tryCatch(export_summary_stats(sc),
           error = function(e) message("Summary statistics for ", basename(sc), " failed: ",
                                       conditionMessage(e)))
