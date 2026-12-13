# partial_con_tests.R
# Partial conjunction tests across the four surveys (Benjamini & Heller 2008).
#
# H0(u/n): fewer than u of the n surveys have a positive effect. The test
# drops the u - 1 smallest one-sided p-values and combines the remaining
# n - u + 1 with
#   Fisher:     P(chi2 with 2(n-u+1) df >= -2 * sum(log p))
#   Stouffer:   1 - Phi(sum(Phi^-1(1 - p)) / sqrt(n-u+1))
#   Bonferroni: min(1, (n-u+1) * min(p))
# Reported: u = n - 1 (u = 3 of 4, u = 2 of 3 surveys). The p-values are made
# monotone in u (H0(u/n) is contained in H0((u+1)/n)).
# One-sided p-values from ate / se in the beneficial direction: indices are
# oriented (higher = better); single outcomes are flipped if higher is worse.
# Both index types: ICW (main text) and KLM (appendix).
#
# Input:  <dataset>_05_indices.csv and <dataset>_01_main.csv of the main runs
# Output: PCT_00_inputs.csv (estimates entering each test) and
#         PCT_01_results.csv (one row per group and index type)

source("paths.R")
results_root <- results_dir
main_folder  <- "main_4learners_g0.025"          # results folder of spec "main"
out_dir      <- file.path(results_root, "PCT Results")

designs <- c(SOEP = "ext", NEPS = "main", NELS = "main", ECLS = "main")

# What enters each test: index family (source "index") or single outcome
groups <- list(
  tests     = list(label = "Test scores",
                   items = rbind(c("SOEP", "index", "tests"),   c("NEPS", "index", "tests"),
                                 c("NELS", "index", "tests"),   c("ECLS", "index", "tests"))),
  grades    = list(label = "School grades",
                   items = rbind(c("SOEP", "index", "grades"),  c("NEPS", "index", "grades"),
                                 c("ECLS", "index", "grades"),  c("NELS", "outcome", "F2RGPA"))),
  wellbeing = list(label = "Well-being",
                   items = rbind(c("NEPS", "index", "wellbeing"), c("SOEP", "outcome", "y_neuro"),
                                 c("ECLS", "index", "wellbeing"))),
  risk      = list(label = "Risk behaviour",
                   items = rbind(c("NELS", "index", "risk"),    c("NEPS", "index", "risk"),
                                 c("ECLS", "outcome", "P7FIGHTS"))))
index_types <- c("icw", "klm")

# ---- Read the results of the main runs ------------------------------------------
read_res <- function(ds, file) {
  f <- file.path(results_root, paste(ds, "Results"), main_folder, paste0(ds, file))
  if (!file.exists(f)) stop("File not found: ", f)
  r <- utils::read.csv(f, stringsAsFactors = FALSE)
  r[r$design == designs[[ds]], , drop = FALSE]
}
idx_tabs  <- lapply(setNames(names(designs), names(designs)), read_res, file = "_05_indices.csv")
main_tabs <- lapply(setNames(names(designs), names(designs)), read_res, file = "_01_main.csv")

# One-sided p-value of one survey's estimate
get_input <- function(ds, source, name, type) {
  if (source == "index") {
    r <- idx_tabs[[ds]][idx_tabs[[ds]]$type == type & idx_tabs[[ds]]$family == name, ]
    sgn <- 1
  } else {
    r <- main_tabs[[ds]][main_tabs[[ds]]$outcome == name, ]
    sgn <- if (nrow(r) == 1 && r$higher_is == "worse") -1 else 1
  }
  if (nrow(r) != 1) stop(ds, ": no unique estimate for ", name, " (", type, ")")
  z <- sgn * r$ate / r$se
  data.frame(dataset = ds, source = source, outcome = r$outcome, ate = r$ate, se = r$se,
             sign = sgn, p_one = stats::pnorm(z, lower.tail = FALSE))
}

# ---- Combining functions ----------------------------------------------------------
clamp <- function(p) pmin(pmax(p, .Machine$double.xmin), 1 - .Machine$double.eps)
combine <- list(
  fisher     = function(p) stats::pchisq(-2 * sum(log(clamp(p))), df = 2 * length(p),
                                         lower.tail = FALSE),
  stouffer   = function(p) stats::pnorm(sum(stats::qnorm(clamp(p), lower.tail = FALSE)) /
                                          sqrt(length(p)), lower.tail = FALSE),
  bonferroni = function(p) min(1, length(p) * min(p)))

# PC p-value for u, monotone in u
pc_p <- function(p, u, method) {
  ps  <- sort(p)
  n   <- length(ps)
  raw <- vapply(seq_len(u), function(k) combine[[method]](ps[k:n]), numeric(1))
  max(raw)
}

# ---- Run ----------------------------------------------------------------------------
inputs  <- list()
results <- list()
for (g in names(groups)) for (tp in index_types) {
  it <- groups[[g]]$items
  d  <- do.call(rbind, lapply(seq_len(nrow(it)), function(i) get_input(it[i, 1], it[i, 2], it[i, 3], tp)))
  inputs[[paste(g, tp)]] <- cbind(group = g, index_type = tp, d)
  n <- nrow(d)
  u <- n - 1
  p <- setNames(d$p_one, d$dataset)
  o <- order(p)
  results[[paste(g, tp)]] <- data.frame(
    group = g, label = groups[[g]]$label, index_type = tp, n_datasets = n, u = u,
    datasets_combined = paste(names(p)[o][u:n], collapse = ";"),
    p_fisher = pc_p(p, u, "fisher"), p_stouffer = pc_p(p, u, "stouffer"),
    p_bonferroni = pc_p(p, u, "bonferroni"),
    p_inputs = paste(sprintf("%s=%s", names(p), formatC(p, format = "g", digits = 3)), collapse = "; "))
}
inputs  <- do.call(rbind, inputs);  rownames(inputs)  <- NULL
results <- do.call(rbind, results); rownames(results) <- NULL

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
utils::write.csv(inputs,  file.path(out_dir, "PCT_00_inputs.csv"),  row.names = FALSE)
utils::write.csv(results, file.path(out_dir, "PCT_01_results.csv"), row.names = FALSE)
print(results[c("label", "index_type", "n_datasets", "u", "p_fisher", "p_stouffer",
                "p_bonferroni")], digits = 3, row.names = FALSE)
