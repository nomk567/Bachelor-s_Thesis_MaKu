# aipw_helpers.R
# Functions shared by the four AIPW scripts (ECLS_AIPW.R, NELS_AIPW.R,
# NEPS_AIPW.R, SOEP_AIPW.R); sections 1-2 are also used by the cleaning scripts.
#
# Fixed choices: missing covariates -> median + missing-indicator dummy;
# missing outcomes -> complete cases per outcome; nuisance models with the
# Super Learner and 5-fold cross-fitting (AIPW package); sensitivity analysis
# -> robustness values of Chernozhukov et al. (2022).

suppressPackageStartupMessages({
  library(dplyr)
  library(SuperLearner)
  library(AIPW)
})

# ---- 0. Specification of a run -------------------------------------------------
# specs: named list, spec name -> list(sl_libs, g_bound, designs, sens).
# The results folder is named after the settings, e.g. main_4learners_g0.025.
use_spec <- function(specs, spec) {
  if (!spec %in% names(specs))
    stop("spec '", spec, "' unknown; choose one of: ", paste(names(specs), collapse = ", "))
  s <- specs[[spec]]
  s$folder <- paste0(spec, "_", length(s$sl_libs), "learners_g", format(s$g_bound))
  cat("Specification:", spec, "| learners:", paste(s$sl_libs, collapse = ", "),
      "| g_bound:", s$g_bound, "| designs:", paste(s$designs, collapse = ", "), "\n")
  s
}

# ---- 1. Missing codes -> NA (cleaning scripts) --------------------------------
# miss_codes: named list, variable -> numeric vector of codes
recode_missing <- function(df, miss_codes, tol = 1e-8) {
  absent <- setdiff(names(miss_codes), names(df))
  if (length(absent) > 0)
    stop("Variables not found in the data: ", paste(absent, collapse = ", "))
  for (v in names(miss_codes)) {
    x <- suppressWarnings(as.numeric(df[[v]]))
    hit <- rep(FALSE, length(x))
    for (code in miss_codes[[v]]) hit <- hit | (!is.na(x) & abs(x - code) < tol)
    x[hit] <- NA
    df[[v]] <- x
  }
  df
}

# ID column (e.g. school) as text; "", "." and negative values -> NA
clean_id <- function(df, var) {
  if (!var %in% names(df))
    stop("ID variable ", var, " is not in the raw data")
  x <- trimws(as.character(df[[var]]))
  x[x %in% c("", ".") | grepl("^-", x)] <- NA
  df[[var]] <- x
  df
}

# ---- 2. Special code -> dummy (cleaning scripts) ------------------------------
# Creates <var>_<suffix> (1 = special code) and sets the code to the median
flag_code <- function(df, var, code, suffix = "DK") {
  x <- df[[var]]
  is_code <- !is.na(x) & x %in% code
  df[[paste0(var, "_", suffix)]] <- as.integer(is_code)
  x[is_code] <- stats::median(x[!is_code], na.rm = TRUE)
  df[[var]] <- x
  df
}

# ---- 3. Covariate matrix -------------------------------------------------------
# numeric/binary -> median + <var>_NA dummy; nominal -> own level "MISSING",
# then dummies (base = most frequent level; levels with fewer than rare_n
# cases pooled into "RARE"). Constant columns are dropped.
build_W <- function(df, covariates, nominal = character(), rare_n = 100) {
  absent <- setdiff(c(covariates, nominal), names(df))
  if (length(absent) > 0)
    stop("Variables not found in the data: ", paste(absent, collapse = ", "))
  nominal <- intersect(nominal, covariates)
  X <- df[covariates]
  out <- list()

  for (v in setdiff(covariates, nominal)) {
    x <- as.numeric(X[[v]])
    if (anyNA(x)) {
      out[[paste0(v, "_NA")]] <- as.integer(is.na(x))
      x[is.na(x)] <- stats::median(x, na.rm = TRUE)
    }
    out[[v]] <- x
  }

  for (v in nominal) {
    x <- as.character(X[[v]])
    x[is.na(x)] <- "MISSING"
    n_lvl <- table(x)
    rare  <- setdiff(names(n_lvl)[n_lvl < rare_n], "MISSING")
    if (length(rare) > 1) x[x %in% rare] <- "RARE"
    f <- factor(x)
    if (nlevels(f) < 2) next
    f  <- stats::relevel(f, ref = names(which.max(table(f))))
    mm <- stats::model.matrix(~ f)[, -1, drop = FALSE]
    colnames(mm) <- paste0(v, "_", levels(f)[-1])
    for (j in colnames(mm)) out[[j]] <- unname(mm[, j])
  }

  W <- as.data.frame(out, check.names = FALSE)
  names(W) <- make.names(names(W), unique = TRUE)
  drop_constant(W)
}

drop_constant <- function(W) {
  const <- vapply(W, function(z) length(unique(z)) < 2, logical(1))
  if (any(const))
    message("Dropping constant columns: ", paste(names(W)[const], collapse = ", "))
  W[!const]
}

# ---- 4. One AIPW fit -> one result row ---------------------------------------
# Complete cases for this outcome; propensity scores truncated to
# [g_bound, 1 - g_bound]; SE clustered if cluster IDs are given.
# ate, se, lcl, ucl: SD units of the outcome (continuous/ordinal outcomes are
# standardised before fitting; a dummy's risk difference is divided by its
# SD). ate_raw / se_raw: original units (dummies: risk difference).
# The row carries the nuisance estimates as attribute "nuis" (for the
# sensitivity analysis); NULL if the outcome was skipped.
run_aipw <- function(Y, A, W, label = NA_character_, sl_libs = c("SL.mean", "SL.glm"),
                     k_split = 5, g_bound = 0.025, seed = 20261106, cluster = NULL) {
  Y <- as.numeric(Y)
  A <- as.numeric(A)
  stopifnot(length(Y) == length(A), nrow(W) == length(A), all(A %in% c(0, 1)),
            is.null(cluster) || length(cluster) == length(A))
  share_obs <- mean(!is.na(Y))

  ok <- !is.na(Y)
  Y <- Y[ok]; A <- A[ok]; W <- drop_constant(W[ok, , drop = FALSE])
  if (!is.null(cluster)) cluster <- cluster[ok]

  vals   <- sort(unique(Y))
  binary <- length(vals) == 2      # the package's rule: two values -> logistic
  mean_y <- mean(Y)
  sd_y   <- stats::sd(Y)

  out <- data.frame(
    outcome = label, n = length(Y), n_treated = sum(A == 1), binary = binary,
    ate = NA_real_, se = NA_real_, lcl = NA_real_, ucl = NA_real_, p = NA_real_,
    sd_y = sd_y, ate_raw = NA_real_, se_raw = NA_real_,
    share_observed = share_obs, share_ps_truncated = NA_real_,
    n_clusters = if (is.null(cluster)) NA_integer_ else n_clusters(cluster),
    row.names = NULL)
  if (!is.finite(sd_y) || sd_y == 0 || min(sum(A == 1), sum(A == 0)) < 2 * k_split) {
    message("Outcome '", label, "' skipped: no variation or too few observed cases")
    return(out)
  }

  # fitting scale: standardised, or 0/1 for a two-valued outcome
  Yfit <- if (binary) as.numeric(Y == vals[2]) else (Y - mean_y) / sd_y

  set.seed(seed)   # cross-fitting folds are random -> fix them
  fit <- AIPW$new(Y = Yfit, A = A, W = W,
                  Q.SL.library = sl_libs, g.SL.library = sl_libs,
                  k_split = k_split, verbose = FALSE)
  fit$fit()
  fit$summary(g.bound = g_bound)
  rd  <- fit$result[grep("Difference$", rownames(fit$result))[1], ]
  est <- unname(rd["Estimate"])
  se  <- unname(rd["SE"])
  d     <- fit$obs_est$aipw_eif1 - fit$obs_est$aipw_eif0   # influence values
  g_raw <- fit$obs_est$raw_p_score                         # before truncation
  if (!is.null(cluster)) se <- cluster_se(d - mean(d), cluster)

  if (binary) { ate <- est / sd_y; se_sd <- se / sd_y; ate_raw <- est;        se_raw <- se }
  else        { ate <- est;        se_sd <- se;        ate_raw <- est * sd_y; se_raw <- se * sd_y }

  out$ate     <- ate
  out$se      <- se_sd
  out$lcl     <- ate - stats::qnorm(0.975) * se_sd
  out$ucl     <- ate + stats::qnorm(0.975) * se_sd
  out$p       <- 2 * stats::pnorm(-abs(ate / se_sd))
  out$ate_raw <- ate_raw
  out$se_raw  <- se_raw
  out$share_ps_truncated <- mean(g_raw < g_bound | g_raw > 1 - g_bound, na.rm = TRUE)
  attr(out, "nuis") <- list(Yfit = Yfit, A = A, mu0 = fit$obs_est$mu0,
                            mu1 = fit$obs_est$mu1,
                            g = fit$obs_est$p_score,        # truncated
                            d = d, ok = ok, binary = binary, sd_y = sd_y)
  out
}

# Cluster IDs as text; rows without an ID count as their own cluster
missing_id <- function(cluster) {
  cl <- trimws(as.character(cluster))
  is.na(cl) | cl %in% c("", ".")
}
clean_cluster <- function(cluster) {
  cl <- trimws(as.character(cluster))
  na <- missing_id(cluster)
  cl[na] <- paste0(".single_", seq_len(sum(na)))
  cl
}
n_clusters <- function(cluster) length(unique(clean_cluster(cluster)))

# Cluster-robust SE of a mean from centred influence values u, with the
# small-sample factor G / (G - 1) (as Stata's vce(cluster))
cluster_se <- function(u, cluster) {
  s <- rowsum(u, clean_cluster(cluster))[, 1]
  G <- length(s)
  sqrt(G / (G - 1) * sum(s^2)) / length(u)
}

report_clusters <- function(cluster, name = "cluster") {
  na <- missing_id(cluster); n <- table(cluster[!na])
  cat(name, ":", length(n), "clusters,", sum(na), "rows without ID; rows per cluster: median",
      stats::median(n), ", max", max(n), "\n")
  invisible(n)
}

# ---- 5. Propensity score of the design, balance and overlap ------------------
make_folds <- function(n, k, seed) {
  set.seed(seed)
  sample(rep_len(seq_len(k), n))
}

sl_predict <- function(y, X, newX, family, sl_libs, sl_folds = 9) {
  cv <- list(V = sl_folds)
  if (family$family == "binomial") {      # keep both classes in every inner fold
    cv$stratifyCV <- TRUE
    cv$V <- max(2L, min(sl_folds, sum(y == 1), sum(y == 0)))
  }
  fit <- SuperLearner::SuperLearner(Y = y, X = X, newX = newX, family = family,
                                    SL.library = sl_libs, cvControl = cv)
  as.numeric(fit$SL.predict)
}

# Cross-fitted propensity score P(D = 1 | W) on all rows of a design
crossfit_g <- function(A, W, sl_libs, k_split = 5, seed = 20261106) {
  folds <- make_folds(length(A), k_split, seed)
  g <- rep(NA_real_, length(A))
  for (k in seq_len(k_split)) {
    val <- folds == k
    g[val] <- sl_predict(A[!val], W[!val, , drop = FALSE], W[val, , drop = FALSE],
                         stats::binomial(), sl_libs, sl_folds = k_split - 1)
  }
  g
}

# Standardised mean differences before (smd_raw) and after weighting with the
# cross-fitted propensity score truncated at g_bound (smd_ipw_cf)
balance_table <- function(W, A, ps, g_bound = 0.025) {
  g <- pmin(pmax(ps, g_bound), 1 - g_bound)
  w <- ifelse(A == 1, 1 / g, 1 / (1 - g))
  smd <- function(x, wt) {
    s <- sqrt((stats::var(x[A == 1]) + stats::var(x[A == 0])) / 2)
    if (!is.finite(s) || s == 0) return(NA_real_)
    (stats::weighted.mean(x[A == 1], wt[A == 1]) -
        stats::weighted.mean(x[A == 0], wt[A == 0])) / s
  }
  out <- data.frame(variable = names(W),
                    smd_raw = vapply(W, smd, numeric(1), wt = rep(1, length(A))),
                    smd_ipw_cf = vapply(W, smd, numeric(1), wt = w),
                    row.names = NULL)
  out[order(-abs(out$smd_ipw_cf)), ]
}

# Balance table with flags (|SMD| > threshold) and two summary rows
balance_export <- function(bal, threshold = 0.1) {
  smd <- c("smd_raw", "smd_ipw_cf")
  out <- cbind(row_type = "covariate", bal)
  for (v in smd) out[[sub("^smd", "flag", v)]] <- abs(out[[v]]) > threshold
  summ <- data.frame(row_type = "summary",
                     variable = c(sprintf("N(|SMD| > %g)", threshold), "max |SMD|"))
  for (v in smd) summ[[v]] <- c(sum(abs(bal[[v]]) > threshold, na.rm = TRUE),
                                max(abs(bal[[v]]), na.rm = TRUE))
  dplyr::bind_rows(out, summ)
}

# Distribution of the propensity score by group and share truncated
overlap_table <- function(ps, A, g_bound) {
  grp <- list(control = A == 0, treated = A == 1, all = rep(TRUE, length(A)))
  do.call(rbind, lapply(names(grp), function(g) {
    p <- ps[grp[[g]] & !is.na(ps)]
    q <- stats::quantile(p, c(0, 0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99, 1), names = FALSE)
    data.frame(ps_source = "crossfit", group = g, n = length(p),
               min = q[1], p01 = q[2], p05 = q[3], p25 = q[4], median = q[5],
               p75 = q[6], p95 = q[7], p99 = q[8], max = q[9],
               share_trunc_low = mean(p < g_bound), share_trunc_high = mean(p > 1 - g_bound),
               g_bound = g_bound, row.names = NULL)
  }))
}

# ---- 6. All single outcomes of one design --------------------------------------
# an: list(data, covariates, nominal, outcomes); the treatment is called D
run_all <- function(an, sl_libs, k_split = 5, g_bound = 0.025, seed = 20261106,
                    cluster_var = NULL) {
  W <- build_W(an$data, an$covariates, an$nominal)
  d <- an$data
  cat("Rows:", nrow(d), "| treated:", sum(d$D), "| columns in W:", ncol(W), "\n")
  cl <- if (is.null(cluster_var)) NULL else d[[cluster_var]]
  if (!is.null(cluster_var) && is.null(cl))
    stop("Cluster variable '", cluster_var, "' is not in the data")

  ps  <- crossfit_g(d$D, W, sl_libs, k_split, seed)
  bal <- balance_table(W, d$D, ps, g_bound)

  res <- lapply(an$outcomes, function(y) {
    cat(" ", y)
    run_aipw(d[[y]], d$D, W, label = y, sl_libs = sl_libs, k_split = k_split,
             g_bound = g_bound, seed = seed, cluster = cl)
  })
  cat("\n")
  nuis <- stats::setNames(lapply(res, attr, which = "nuis"), an$outcomes)
  res  <- lapply(res, `attr<-`, which = "nuis", value = NULL)
  list(results = do.call(rbind, res), balance = bal, W = W, cluster = cl,
       overlap = overlap_table(ps, d$D, g_bound), nuis = nuis)
}

# ---- 7. Sharpened q-values within outcome families --------------------------
# Two-stage procedure of Benjamini, Krieger & Yekutieli (2006), coded as in
# Anderson (2008): the q-value is the smallest q at which the hypothesis is
# rejected (q = 0.001, 0.002, ..., 1).
sharpened_q <- function(p) {
  out <- rep(NA_real_, length(p))
  ok  <- which(!is.na(p))
  M   <- length(ok)
  if (M == 0) return(out)
  o    <- order(p[ok])
  ps   <- p[ok][o]
  rank <- seq_len(M)
  qv   <- rep(1, M)
  for (q in (1000:1) / 1000) {
    q1 <- q / (1 + q)
    r1 <- max(0, rank[ps <= q1 * rank / M])
    r2 <- if (r1 == M) M else {
      q2 <- q1 * (M / (M - r1))
      max(0, rank[ps <= q2 * rank / M])
    }
    qv[rank <= r2] <- q
  }
  out[ok[o]] <- qv
  out
}

# Adds family and q_sharp (within the family) to the results of one design
adjust_by_family <- function(res, families) {
  fam <- rep(NA_character_, nrow(res))
  for (f in names(families)) fam[res$outcome %in% families[[f]]] <- f
  if (anyNA(fam)) {
    message("Outcomes without a family, pooled as 'unassigned': ",
            paste(res$outcome[is.na(fam)], collapse = ", "))
    fam[is.na(fam)] <- "unassigned"
  }
  res$family  <- fam
  res$q_sharp <- stats::ave(res$p, fam, FUN = sharpened_q)
  res
}

# ---- 8. Summary indices --------------------------------------------------------
# make_index(): one index from the columns `components` of df.
#   - "neither" components are left out, "worse" ones are reversed
#   - z-scores with the mean and SD of the control group (A == 0)
#   - "icw": weights = row sums of the inverse covariance matrix of the
#     z-scores in the control group (Anderson 2008); "klm": equal weights
#     (Kling, Liebman & Katz 2007)
#   - weighted mean of the available components; NA if less than min_share
#     of the components is available
#   - re-standardised to mean 0 and SD 1 in the control group
make_index <- function(df, components, higher, A, type = c("icw", "klm"),
                       min_share = 0.5) {
  type <- match.arg(type)
  dir  <- higher[components]
  if (anyNA(dir))
    stop("no direction in `higher` for: ", paste(components[is.na(dir)], collapse = ", "))
  comp <- components[dir != "neither"]
  if (length(comp) < 2) return(NULL)
  ctrl <- A == 0
  X   <- vapply(comp, function(v) as.numeric(df[[v]]), numeric(nrow(df)))
  mu  <- colMeans(X[ctrl, , drop = FALSE], na.rm = TRUE)
  s   <- apply(X[ctrl, , drop = FALSE], 2, stats::sd, na.rm = TRUE)
  bad <- !is.finite(s) | s == 0
  if (any(bad)) stop(comp[bad][1], " has no variation in the control group")
  sgn <- ifelse(dir[comp] == "worse", -1, 1)
  Z   <- sweep(sweep(sweep(X, 2, mu), 2, s, "/"), 2, sgn, "*")

  if (type == "icw") {
    S <- stats::cov(Z[ctrl, , drop = FALSE], use = "pairwise.complete.obs")
    if (anyNA(S)) stop("some components are never observed together in the control group")
    if (rcond(S) < 1e-8) stop("covariance matrix (nearly) singular")
    w <- rowSums(solve(S))
  } else {
    w <- rep(1, length(comp))
  }
  names(w) <- comp

  avail <- !is.na(Z)
  Zc <- Z
  Zc[!avail] <- 0
  den <- drop(avail %*% w)
  idx <- drop(Zc %*% w) / den
  idx[rowMeans(avail) < min_share | den <= 0] <- NA
  idx <- (idx - mean(idx[ctrl], na.rm = TRUE)) / stats::sd(idx[ctrl], na.rm = TRUE)
  list(index = idx, weights = w / sum(w), components = comp,
       mean_ctrl = mu, sd_ctrl = s, sign = stats::setNames(sgn, comp),
       neither = components[dir == "neither"])
}

# run_indices(): all indices of one design, called IDX_<type>_<family>.
#   families  family -> component names; only names in `outcomes` are used
#   ...       settings for run_aipw() (sl_libs, k_split, g_bound, seed, cluster)
# q_sharp: across the indices of one type in this design. The components
# table lists each component with its direction and weight.
run_indices <- function(data, W, families, outcomes, higher, types = c("icw", "klm"),
                        min_share = 0.5, ...) {
  rows <- list()
  vals <- list()
  nuis <- list()
  comp_rows <- list()
  for (f in names(families)) {
    comp <- intersect(families[[f]], outcomes)
    if (length(comp) == 0) next
    meta <- NULL
    wts  <- list()
    for (ty in types) {
      nm <- paste0("IDX_", ty, "_", f)
      ix <- tryCatch(make_index(data, comp, higher, data$D, ty, min_share),
                     error = function(e) {
                       message("Index ", nm, " skipped: ", conditionMessage(e))
                       NULL
                     })
      if (is.null(ix)) next
      if (is.null(meta)) meta <- ix
      wts[[ty]] <- ix$weights
      cat(" ", nm)
      r <- run_aipw(ix$index, data$D, W, label = nm, ...)
      nuis[nm] <- list(attr(r, "nuis"))
      attr(r, "nuis") <- NULL
      rows[[nm]] <- cbind(type = ty, family = f, n_components = length(ix$components),
                          components = paste(ix$components, collapse = ";"),
                          weights = paste(sprintf("%.3f", ix$weights), collapse = ";"), r)
      vals[[nm]] <- ix$index
    }
    if (is.null(meta)) next
    used <- meta$components
    nei  <- meta$neither
    ct <- data.frame(family = f, outcome = c(used, nei),
                     used = rep(c(TRUE, FALSE), c(length(used), length(nei))),
                     higher_is = unname(higher[c(used, nei)]),
                     sign = c(unname(meta$sign), rep(0, length(nei))),
                     mean_control = c(unname(meta$mean_ctrl), rep(NA_real_, length(nei))),
                     sd_control = c(unname(meta$sd_ctrl), rep(NA_real_, length(nei))),
                     share_nonmissing = vapply(c(used, nei), function(v) mean(!is.na(data[[v]])), numeric(1)),
                     row.names = NULL)
    for (ty in types)
      ct[[paste0("weight_", ty)]] <- if (is.null(wts[[ty]])) NA_real_ else
        c(unname(wts[[ty]][used]), rep(NA_real_, length(nei)))
    comp_rows[[f]] <- ct
  }
  if (length(rows) == 0) return(NULL)
  cat("\n")
  res <- do.call(rbind, rows)
  rownames(res) <- NULL
  res$q_sharp <- stats::ave(res$p, res$type, FUN = sharpened_q)
  list(results = res, values = as.data.frame(vals, check.names = FALSE),
       components = do.call(rbind, unname(comp_rows)), nuis = nuis)
}

# ---- 9. Robustness values (Chernozhukov et al. 2022) --------------------------
# On the fitting scale of run_aipw(), with the cross-fitted nuisance estimates
# and the truncated propensity score g of the AIPW fit:
#   alpha  = D / g - (1 - D) / (1 - g)              Riesz representer
#   sigma2 = mean((Y - mu(D, X))^2)                 residual variance
#   nu2    = mean(2 (1/g + 1/(1-g)) - alpha^2)      debiased E[alpha^2]
#   S      = sqrt(sigma2 * nu2)
# Bias bound with |rho| = 1: S * sqrt(c_Y c_D / (1 - c_D)).
#   rv_q   c_Y = c_D at which the bound towards zero reaches zero
#   rv_qa  the same for the lower confidence bound (95%, cluster-robust SE);
#          0 if the estimate is not significant
ovb_elements <- function(nu) {
  Y <- nu$Yfit; A <- nu$A; g <- nu$g
  mu    <- A * nu$mu1 + (1 - A) * nu$mu0
  alpha <- A / g - (1 - A) / (1 - g)
  e2    <- (Y - mu)^2
  n2    <- 2 * (1 / g + 1 / (1 - g)) - alpha^2
  sigma2 <- mean(e2)
  nu2    <- mean(n2)
  theta  <- mean(nu$d)
  if (!is.finite(nu2) || nu2 <= 0) stop("nu2 = ", signif(nu2, 3), " is not positive")
  S <- sqrt(sigma2 * nu2)
  list(theta = theta, sigma2 = sigma2, nu2 = nu2, S = S, psi_theta = nu$d - theta,
       psi_S = (sigma2 * (n2 - nu2) + nu2 * (e2 - sigma2)) / (2 * S),
       to_sd = if (nu$binary) 1 / nu$sd_y else 1)
}

# SE of the bound theta + s * C * S (s = -1 lower, +1 upper)
ovb_se <- function(el, cl, C, s)
  vapply(C, function(cc) cluster_se(el$psi_theta + s * cc * el$psi_S, cl), numeric(1))

ovb_rv <- function(el, cl, alpha = 0.05) {
  th <- el$theta
  a  <- (th / el$S)^2
  rv_q <- (sqrt(a^2 + 4 * a) - a) / 2
  s  <- if (th >= 0) 1 else -1
  z  <- stats::qnorm(1 - alpha / 2)
  gap <- function(rv) {
    C <- rv / sqrt(1 - rv)
    abs(th) - el$S * C - z * ovb_se(el, cl, C, -s)
  }
  hi <- 1 - 1e-12
  rv_qa <- if (gap(0) <= 0) 0 else if (gap(hi) > 0) NA_real_ else
    stats::uniroot(gap, c(0, hi), tol = 1e-12)$root
  c(rv_q = rv_q, rv_qa = rv_qa)
}

# Robustness values for all fits of a design (nuis: outcome -> nuisance list;
# aipw: data.frame(outcome, ate, se) to check against the main table)
run_sens <- function(nuis, aipw, cluster, n_rows) {
  cl_all <- if (is.null(cluster)) as.character(seq_len(n_rows)) else clean_cluster(cluster)
  rows <- lapply(names(nuis), function(y) {
    nu <- nuis[[y]]
    if (is.null(nu)) return(NULL)
    el <- ovb_elements(nu)
    cl <- cl_all[nu$ok]
    i  <- match(y, aipw$outcome)
    if (abs(el$theta * el$to_sd - aipw$ate[i]) > 1e-8 ||
        abs(ovb_se(el, cl, 0, 1) * el$to_sd - aipw$se[i]) > 1e-8)
      warning(y, ": estimate or SE of the sensitivity analysis differ from the main table")
    rv <- ovb_rv(el, cl)
    data.frame(outcome = y, n = length(nu$A), ate = aipw$ate[i], se = aipw$se[i],
               sigma2 = el$sigma2, nu2 = el$nu2, S = el$S * el$to_sd,
               rv_q = rv[["rv_q"]], rv_qa = rv[["rv_qa"]], row.names = NULL)
  })
  do.call(rbind, rows)
}

# ---- 10. One design end to end, and the exports --------------------------------
# The dataset scripts pass their settings as one list: cfg <- mget(pipeline_settings)
pipeline_settings <- c(
  "dataset", "spec", "in_file", "out_file", "designs", "sl_libs", "k_split",
  "g_bound", "seed", "cluster_var", "outcome_families", "index_families",
  "index_types", "index_min_share", "sens_designs", "run_start")

# Sample size and missing outcomes of one design, one row per outcome and index
sample_flow <- function(vals, A, W, cluster, n_covariates) {
  do.call(rbind, lapply(names(vals), function(y) {
    obs <- !is.na(vals[[y]])
    cl  <- if (is.null(cluster)) NULL else cluster[obs]
    data.frame(outcome = y, n_data = length(obs), n_rows_used = length(obs),
               n_outcome_observed = sum(obs), share_missing = mean(!obs),
               share_missing_treated = mean(!obs[A == 1]),
               share_missing_control = mean(!obs[A == 0]),
               n_estimation = sum(obs), n_treated = sum(A[obs] == 1),
               n_control = sum(A[obs] == 0), share_treated = mean(A[obs] == 1),
               n_covariates = n_covariates, n_cols_W = ncol(W),
               n_clusters = if (is.null(cl)) NA_integer_ else n_clusters(cl),
               n_no_cluster_id = if (is.null(cl)) NA_integer_ else sum(missing_id(cl)),
               row.names = NULL)
  }))
}

# estimate_design(): everything for one design. a = list(data, covariates,
# nominal, outcomes, higher[, index_only]); a$index_only = columns that are
# index components but no single outcome (ECLS-K T6ARSMS, T7ARSMS).
estimate_design <- function(a, d, cfg) {
  if (is.null(a)) {
    message("Design '", d, "' not available -- skipped")
    return(NULL)
  }
  cat("\n======== ", cfg$dataset, " (", cfg$spec, ") design: ", d, " | N = ", nrow(a$data),
      " | treated = ", sum(a$data$D), " | covariates = ", length(a$covariates),
      " | outcomes = ", length(a$outcomes), " ========\n", sep = "")
  fit <- run_all(a, sl_libs = cfg$sl_libs, k_split = cfg$k_split, g_bound = cfg$g_bound,
                 seed = cfg$seed, cluster_var = cfg$cluster_var)
  res <- fit$results
  res$higher_is <- a$higher[res$outcome]            # better / worse / neither
  res <- adjust_by_family(res, cfg$outcome_families)

  # indices: same rows, W, clusters and settings as the single outcomes
  idx <- run_indices(a$data, fit$W, cfg$index_families, c(a$outcomes, a$index_only),
                     a$higher, types = cfg$index_types, min_share = cfg$index_min_share,
                     sl_libs = cfg$sl_libs, k_split = cfg$k_split, g_bound = cfg$g_bound,
                     seed = cfg$seed, cluster = fit$cluster)

  sens <- NULL
  if (d %in% cfg$sens_designs)
    sens <- run_sens(c(fit$nuis, idx$nuis),
                     rbind(res[c("outcome", "ate", "se")], idx$results[c("outcome", "ate", "se")]),
                     fit$cluster, nrow(a$data))

  vals <- if (is.null(idx)) a$data[a$outcomes] else cbind(a$data[a$outcomes], idx$values)
  smp  <- sample_flow(vals, a$data$D, fit$W, fit$cluster, length(a$covariates))

  print(res[c("outcome", "n", "ate", "se", "p", "q_sharp")], digits = 3)
  if (!is.null(idx)) print(idx$results[c("outcome", "n", "ate", "se", "p", "q_sharp")], digits = 3)
  with_design <- function(x)
    if (is.null(x) || nrow(x) == 0) NULL else cbind(design = d, x, stringsAsFactors = FALSE)
  list(res = with_design(res), sample = with_design(smp),
       balance = with_design(balance_export(fit$balance)),
       overlap = with_design(fit$overlap),
       idx = with_design(idx$results), idx_components = with_design(idx$components),
       sens = with_design(sens))
}

# One part of all designs stacked (NULL if empty)
stack_part <- function(out, part) {
  x <- Filter(Negate(is.null), lapply(out, `[[`, part))
  if (length(x) == 0) NULL else as.data.frame(dplyr::bind_rows(x))
}

run_info <- function(cfg) {
  ver <- function(p) if (requireNamespace(p, quietly = TRUE))
    as.character(utils::packageVersion(p)) else "not installed"
  data.frame(spec = cfg$spec, design = paste(cfg$designs, collapse = ";"),
             in_file = cfg$in_file,
             run_start = format(cfg$run_start, "%Y-%m-%d %H:%M:%S"),
             run_end = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
             sl_libs = paste(cfg$sl_libs, collapse = ";"), k_split = cfg$k_split,
             g_bound = cfg$g_bound, seed = cfg$seed,
             cluster_var = if (is.null(cfg$cluster_var)) "none" else cfg$cluster_var,
             index_min_share = cfg$index_min_share,
             sens_designs = paste(cfg$sens_designs, collapse = ";"),
             R = paste(R.version$major, R.version$minor, sep = "."),
             AIPW = ver("AIPW"), SuperLearner = ver("SuperLearner"),
             glmnet = ver("glmnet"), ranger = ver("ranger"), row.names = NULL)
}

# Writes all tables of one dataset next to out_file:
#   00_run_info, 01 (out_file) single outcomes, 02_sample, 03_balance,
#   04_overlap, 05_indices, 05_index_components, 06_sens (robustness values)
write_exports <- function(out, cfg) {
  dir <- dirname(cfg$out_file)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  add_ds <- function(x) if (is.null(x)) NULL else cbind(dataset = cfg$dataset, x,
                                                        stringsAsFactors = FALSE)
  put <- function(x, file) {
    if (is.null(x)) return(invisible())
    utils::write.csv(x, file, row.names = FALSE)
    cat("Written:", file, "\n")
  }
  tag <- function(t) file.path(dir, paste0(cfg$dataset, "_", t, ".csv"))
  put(add_ds(run_info(cfg)),                     tag("00_run_info"))
  put(add_ds(stack_part(out, "res")),            cfg$out_file)
  put(add_ds(stack_part(out, "sample")),         tag("02_sample"))
  put(add_ds(stack_part(out, "balance")),        tag("03_balance"))
  put(add_ds(stack_part(out, "overlap")),        tag("04_overlap"))
  put(add_ds(stack_part(out, "idx")),            tag("05_indices"))
  put(add_ds(stack_part(out, "idx_components")), tag("05_index_components"))
  put(add_ds(stack_part(out, "sens")),           tag("06_sens"))
}
