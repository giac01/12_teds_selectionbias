# Run using docker container: bignardig/tidyverse451:v8
# Created 01-12-2026 (see PGS_ANALYSIS_NOTES.txt)
#
# 18_ analyses (see 18_0_setup.R): Y12 cognitive ability and EA4 PGS, attritioned
# on the Y26 web test. This script computes the UNADJUSTED and IP-WEIGHTED
# estimates, compared with the original sample, over B clustered (family)
# bootstrap resamples. Both are computed on the same resample in each draw.
#
# Weighting follows 7_rq6_1_weighting.R (compare_df_weighting), adapted:
#   - no ACE models;
#   - only the two focal variables, so three participation models per draw:
#       observed lcg, observed EA4 PGS, observed both (for the correlation);
#   - predictors with < 2 distinct values in a model's sample are dropped (e.g.
#     ethnicity in the PGS model, as all genotyped twins are of White ethnicity).
# As in 7_: the baseline variables (rq1x) are singly imputed (mice pmm, 50
# iterations, at family level); in every bootstrap resample, a logistic
# regression (speedglm) of "still observed after attrition" (1) vs "observed
# originally but attritioned" (0) on the baseline variables is fitted, cases with
# no original data are excluded from that model; weights = 1 / predicted
# probability, truncated at the 1st and 99th percentiles.
#
# Statistics (attritioned - original; original = unweighted full RQ3 sample):
#   md, smd (/ original SD), var ((var_attr - var_orig) / var_orig), cor
#
# Run from a terminal (plan(multicore) does not run in parallel inside RStudio):
#
#   docker run --rm -v /home/giaco:/home/rstudio -w /home/rstudio/Dropbox/Work/projects/12_teds_selectionbias \
#     -u 1000:1000 -e OMP_NUM_THREADS=1 -e OPENBLAS_NUM_THREADS=1 -e MKL_NUM_THREADS=1 \
#     bignardig/tidyverse451:v8 Rscript 18_1_unadjusted_weighting.R 2>&1 | tee results/18_1_log.txt
#
# Optional: BOOT_B (default 10000), BOOT_TAG (suffix for the output file, e.g. "_TEST")
#
# Output: results/18_1_unadjusted_weighting<TAG>.Rds

rm(list=ls())

source("18_0_setup.R")

B         = as.integer(Sys.getenv("BOOT_B", unset = "10000"))
boot_tag  = Sys.getenv("BOOT_TAG", unset = "")
n_workers = 16
mice_iter = 50                                                                  # as 7_rq6_1_weighting.R

cat("B =", B, "| workers =", n_workers, "\n")

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Missingness indicators -------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# 1 = observed after attrition, 0 = observed originally but attritioned,
# NA = missing in the original data (not part of that analysis)

make_indicator = function(observed_original, observed_attritioned) {
  out = as.numeric(observed_attritioned)
  out[!observed_original] = NA
  factor(out)
}

df_miss = data.frame(
  miss_lcg  = make_indicator(!is.na(original_long$lcg1),    !is.na(attritioned_long$lcg1)),
  miss_pgs  = make_indicator(!is.na(original_long$pgs_ea1), !is.na(attritioned_long$pgs_ea1)),
  miss_both = make_indicator(complete.cases(original_long[focal_vars]), complete.cases(attritioned_long[focal_vars]))
)

print(lapply(df_miss, table, useNA = "always"))

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Impute baseline variables (copied from 7_rq6_1_weighting.R) -------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

# twin-level variables
df_leftjoin = df %>%
  select(randomfamid, twin, sex1, atwmed1) %>%
  pivot_wider(
    id_cols     = randomfamid,
    names_from  = twin,
    values_from = c(atwmed1, sex1)
  )

# family-level variables
df_rightjoin = df %>%
  filter(twin == 1) %>%
  select(randomfamid, all_of(rq1x), -atwmed1, -sex1)

df_impute = left_join(df_leftjoin, df_rightjoin, by = "randomfamid")

rm(df_leftjoin, df_rightjoin)

set.seed(1)

df_imputed_mice  = mice(df_impute, m = 1, maxit = 0)
predictor_matrix = df_imputed_mice$predictorMatrix
predictor_matrix[, "randomfamid"] = 0

df_imputed_mice = mice(
  df_impute,
  method          = "pmm",
  where           = df_imputed_mice$where,
  predictorMatrix = predictor_matrix,
  m               = 1,
  maxit           = mice_iter,
  seed            = 1,
  printFlag       = FALSE
)

df_imputed = mice::complete(df_imputed_mice, action = 1)

df_imputed_long = df_imputed %>%
  mutate(across(ends_with(c("_1", "_2")), as.character)) %>%
  pivot_longer(
    cols      = ends_with(c("_1", "_2")),
    names_to  = c("variable", "twin"),
    names_sep = "_",
    values_to = "value"
  ) %>%
  pivot_wider(
    id_cols     = !matches("variable|value"),
    names_from  = variable,
    values_from = value
  ) %>%
  mutate(across(matches("twin|atwmed1|sex1"), ~ as.numeric(.))) %>%
  mutate(randomtwinid = as.numeric(paste0(randomfamid, twin)))

# Same row order as df
df_imputed_long = df_imputed_long[match(df$randomtwinid, df_imputed_long$randomtwinid), ]

df_x = df_imputed_long %>% select(all_of(rq1x))

testthat::test_that("Baseline data ready for weighting", {
  testthat::expect_equal(nrow(df_x), nrow(df))
  testthat::expect_equal(df_imputed_long$randomtwinid, as.numeric(df$randomtwinid))
  testthat::expect_true(all(sapply(df_x, function(x) sum(is.na(x))) == 0))
  testthat::expect_equal(as.numeric(df_imputed_long$sex1), as.numeric(df$sex1))  # each twin keeps their own sex
})

rm(df_impute, df_imputed, df_imputed_mice, predictor_matrix)

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# One bootstrap draw: unadjusted and weighted comparisons ------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

fit_ip_weights = function(miss, x) {
  # miss: factor indicator (1 / 0 / NA); x: baseline predictors. Returns 1 / p (NA where miss is NA)
  use  = !is.na(miss)
  x2   = droplevels(x[use, , drop = FALSE])
  keep = sapply(x2, function(v) length(unique(v[!is.na(v)])) > 1)               # drop constant predictors in this model's sample
  d    = cbind.data.frame(miss = miss[use], x2[, keep, drop = FALSE])
  f    = as.formula(paste("miss ~", paste(colnames(x2)[keep], collapse = " + ")))
  m    = speedglm::speedglm(f, data = d, family = binomial(), fitted = TRUE)
  p    = predict(m, newdata = d, type = "response")
  w    = rep(NA_real_, length(miss))
  w[use] = 1 / p
  w = pmax(pmin(w, quantile(w, 0.99, na.rm = TRUE)), quantile(w, 0.01, na.rm = TRUE))   # truncate (as 7_)
  w
}

stats_unweighted = function(d_attr, d_orig) {
  x_a = d_attr$lcg1; y_a = d_attr$pgs_ea1
  x_o = d_orig$lcg1; y_o = d_orig$pgs_ea1
  c(
    md_lcg  = mean(x_a, na.rm = TRUE) - mean(x_o, na.rm = TRUE),
    md_pgs  = mean(y_a, na.rm = TRUE) - mean(y_o, na.rm = TRUE),
    smd_lcg = (mean(x_a, na.rm = TRUE) - mean(x_o, na.rm = TRUE)) / stats::sd(x_o, na.rm = TRUE),
    smd_pgs = (mean(y_a, na.rm = TRUE) - mean(y_o, na.rm = TRUE)) / stats::sd(y_o, na.rm = TRUE),
    var_lcg = (stats::var(x_a, na.rm = TRUE) - stats::var(x_o, na.rm = TRUE)) / stats::var(x_o, na.rm = TRUE),
    var_pgs = (stats::var(y_a, na.rm = TRUE) - stats::var(y_o, na.rm = TRUE)) / stats::var(y_o, na.rm = TRUE),
    cor     = cor(x_a, y_a, use = "pairwise.complete.obs") - cor(x_o, y_o, use = "pairwise.complete.obs")
  )
}

stats_weighted = function(d_attr, d_orig, w_lcg, w_pgs, w_both) {
  x_a = d_attr$lcg1; y_a = d_attr$pgs_ea1
  x_o = d_orig$lcg1; y_o = d_orig$pgs_ea1
  ok_x  = !is.na(x_a) & !is.na(w_lcg)
  ok_y  = !is.na(y_a) & !is.na(w_pgs)
  ok_xy = !is.na(x_a) & !is.na(y_a) & !is.na(w_both)
  wm_x  = stats::weighted.mean(x_a[ok_x], w_lcg[ok_x])
  wm_y  = stats::weighted.mean(y_a[ok_y], w_pgs[ok_y])
  c(
    md_lcg  = wm_x - mean(x_o, na.rm = TRUE),
    md_pgs  = wm_y - mean(y_o, na.rm = TRUE),
    smd_lcg = (wm_x - mean(x_o, na.rm = TRUE)) / stats::sd(x_o, na.rm = TRUE),
    smd_pgs = (wm_y - mean(y_o, na.rm = TRUE)) / stats::sd(y_o, na.rm = TRUE),
    var_lcg = (Hmisc::wtd.var(x_a[ok_x], w_lcg[ok_x]) - stats::var(x_o, na.rm = TRUE)) / stats::var(x_o, na.rm = TRUE),
    var_pgs = (Hmisc::wtd.var(y_a[ok_y], w_pgs[ok_y]) - stats::var(y_o, na.rm = TRUE)) / stats::var(y_o, na.rm = TRUE),
    cor     = as.numeric(weights::wtd.cors(x_a[ok_xy], y_a[ok_xy], w_both[ok_xy])) - cor(x_o, y_o, use = "pairwise.complete.obs")
  )
}

boot_draw = function(resample = TRUE) {
  families      = unique(df$randomfamid)
  family_rows   = split(seq_len(nrow(df)), df$randomfamid)
  boot_families = if (resample) sample(families, length(families), replace = TRUE) else families
  rows          = unlist(family_rows[as.character(boot_families)], use.names = FALSE)

  d_attr = attritioned_long[rows, ]
  d_orig = original_long[rows, ]
  m      = df_miss[rows, ]
  x      = df_x[rows, ]

  w_lcg  = fit_ip_weights(m$miss_lcg,  x)
  w_pgs  = fit_ip_weights(m$miss_pgs,  x)
  w_both = fit_ip_weights(m$miss_both, x)

  list(
    unadjusted = stats_unweighted(d_attr, d_orig),
    weighted   = stats_weighted(d_attr, d_orig, w_lcg, w_pgs, w_both),
    weights_summary = c(
      max_w_lcg = max(w_lcg, na.rm = TRUE), max_w_pgs = max(w_pgs, na.rm = TRUE), max_w_both = max(w_both, na.rm = TRUE)
    )
  )
}

# Full-sample (no resampling) estimates, for reference
full_sample = boot_draw(resample = FALSE)
print(full_sample)

original_estimates = c(
  mean_lcg = mean(original_long$lcg1, na.rm = TRUE),
  mean_pgs = mean(original_long$pgs_ea1, na.rm = TRUE),
  sd_lcg   = stats::sd(original_long$lcg1, na.rm = TRUE),
  sd_pgs   = stats::sd(original_long$pgs_ea1, na.rm = TRUE),
  cor      = cor(original_long$lcg1, original_long$pgs_ea1, use = "pairwise.complete.obs"),
  n_lcg    = sum(!is.na(original_long$lcg1)),
  n_pgs    = sum(!is.na(original_long$pgs_ea1)),
  n_both   = sum(complete.cases(original_long[focal_vars])),
  n_lcg_attr  = sum(!is.na(attritioned_long$lcg1)),
  n_pgs_attr  = sum(!is.na(attritioned_long$pgs_ea1)),
  n_both_attr = sum(complete.cases(attritioned_long[focal_vars]))
)
print(original_estimates)

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Bootstrap --------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

plan(multicore, workers = n_workers)

ta = Sys.time()

boot = future_lapply(
  1:B,
  function(i) boot_draw(),
  future.seed     = 1,
  future.packages = c("speedglm", "Hmisc", "weights")
)

tb = Sys.time()
print(tb - ta)

plan(sequential)

draws = list(
  unadjusted = do.call(rbind, lapply(boot, `[[`, "unadjusted")),
  weighted   = do.call(rbind, lapply(boot, `[[`, "weighted")),
  weights_summary = do.call(rbind, lapply(boot, `[[`, "weights_summary"))
)

summary_tbl = bind_rows(
  lapply(c("unadjusted", "weighted"), function(meth)
    bind_rows(lapply(colnames(draws[[meth]]), function(s)
      .mean_qi_pd(draws[[meth]][, s]) %>% mutate(method = meth, stat = s)
    ))
  )
)

print(summary_tbl %>% select(method, stat, y, ymin, ymax, pval))

saveRDS(
  list(
    draws              = draws,
    summary            = summary_tbl,
    full_sample        = full_sample,
    original_estimates = original_estimates,
    B                  = B,
    run_time_mins      = as.numeric(difftime(tb, ta, units = "mins")),
    created            = Sys.time()
  ),
  file.path("results", paste0("18_1_unadjusted_weighting", boot_tag, ".Rds"))
)

cat("Saved", file.path("results", paste0("18_1_unadjusted_weighting", boot_tag, ".Rds")), "\n")
