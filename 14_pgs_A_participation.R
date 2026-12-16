# Run using docker container: bignardig/tidyverse451:v8

# Analysis A: do polygenic scores (PGS) predict participation at follow-up?
#
# Extends RQ1 (1_rq1_predictors_of_participation.qmd) to the genotyped sample.
# For each participation wave (all RQ1 waves except "genotyped"):
#   1. PGS models:      participation ~ PGS + sex + PC1-10              (one PGS at a time)
#   2. Adjusted models: participation ~ PGS + sex + PC1-10 + baseline   (one PGS at a time)
#      If PGS still predict participation after adjusting for the baseline
#      predictors, missingness is not MAR given the baseline variables.
#   3. Joint models:    do all 12 PGS together improve prediction (AUC,
#                       McFadden's R2) beyond the baseline predictors?
#
# Data are long format (one row per twin), using each twin's own sex, medical
# risk, PGS and participation. Missing baseline predictors are singly imputed
# at the family level, as in RQ1. Standard errors are cluster-robust (CR2,
# clustered by family, as in RQ1's glm_model_comparison_robust), with
# "naive-tp" small-sample tests.
#
# Output: results/14_pgs_A_participation.Rds

# Load data --------------------------------------------------------------------

source("14_pgs_0_prepare.R")

set.seed(1)

# Arguments --------------------------------------------------------------------

waves        = rq1y_twin1[rq1y_twin1 != "hasgeno1"]
waves_labels = rq1y_twin_labels_clean_extrashort[match(waves, rq1y_twin1)]

## Baseline predictors from RQ1. Ethnic origin is dropped (PGS sample is White
## only) and sex is included in all models anyway.
baseline_vars = setdiff(rq1x, c("aethnicc", "sex1"))
family_vars   = setdiff(baseline_vars, "atwmed1")                               # atwmed1 (twin medical risk) is twin-specific

mice_iter = 75                                                                  # as in RQ1

## Quick test: PGS_TEST=1 runs one wave (Y26 web test) with 5 MICE iterations
test_mode = Sys.getenv("PGS_TEST") == "1"
if (test_mode) {
  waves        = "zcdata1"
  waves_labels = rq1y_twin_labels_clean_extrashort[match(waves, rq1y_twin1)]
  mice_iter    = 5
}

# Impute missing baseline predictors (family level) ----------------------------

## One row per family (twin == 1 rows); twin-specific variables enter in both
## twin-1 and twin-2 versions. As in RQ1, participation outcomes are included
## in the imputation model.
df_fam = df_pgs %>%
  filter(twin == 1) %>%
  select(randomfamid, cohort, all_of(baseline_vars), atwmed2, sex1, sex2,
         all_of(waves), all_of(str_replace(waves, "1$", "2"))) %>%
  mutate(across(where(haven::is.labelled), ~ as.numeric(haven::zap_labels(.x))))

testthat::test_that("Twin-specific variables are double-entered", {
  twin2_rows = df_pgs %>% filter(twin == 2) %>% arrange(randomfamid)
  testthat::expect_identical(df_fam$randomfamid, twin2_rows$randomfamid)
  testthat::expect_equal(as.numeric(df_fam$atwmed2), as.numeric(twin2_rows$atwmed1))
  testthat::expect_equal(as.numeric(df_fam$sex2),    as.numeric(twin2_rows$sex1))
})

mice_init = mice(df_fam, m = 1, maxit = 0)
mice_pred = mice_init$predictorMatrix
mice_pred[, "randomfamid"] = 0

df_fam_imputed = mice(
  df_fam,
  method          = "pmm",
  predictorMatrix = mice_pred,
  m               = 1,
  maxit           = mice_iter,
  seed            = 1,
  printFlag       = FALSE
)

mice_logged_events = df_fam_imputed$loggedEvents

df_fam_imputed = complete(df_fam_imputed)

# Long dataset (one row per genotyped twin) ------------------------------------

df_a = df_pgs %>%
  filter(!is.na(pgs_ea1)) %>%
  select(randomfamid, twin, zygos, sexzyg, sex1, all_of(waves),
         all_of(pgs_vars1), all_of(pc_vars)) %>%
  left_join(
    df_fam_imputed %>% select(randomfamid, all_of(setdiff(family_vars, "zygos")), atwmed1, atwmed2),
    by = "randomfamid"
  ) %>%
  mutate(
    atwmed1 = ifelse(twin == 1, atwmed1, atwmed2),                              # each twin's own medical risk
    across(where(haven::is.labelled), ~ as.numeric(haven::zap_labels(.x)))
  ) %>%
  select(-atwmed2)

testthat::test_that("Model data are complete", {
  testthat::expect_false(anyNA(df_a[c(waves, pgs_vars1, pc_vars, baseline_vars, "sex1")]))
})

# Model fitting helpers --------------------------------------------------------

## Fit a logistic regression and return cluster-robust estimates for the focal
## terms (log-odds, odds ratios, average marginal effects in percentage points).
fit_focal = function(data, outcome, focal, covariates, model_name) {

  model  = glm(reformulate(c(focal, covariates), response = outcome), data = data, family = binomial)
  V      = clubSandwich::vcovCR(model, cluster = data$randomfamid, type = "CR2")
  tests  = clubSandwich::coef_test(model, vcov = V, coefs = focal, test = "naive-tp")
  ci     = clubSandwich::conf_int(model, vcov = V, coefs = focal, test = "naive-tp")
  ame    = marginaleffects::avg_slopes(model, variables = focal, vcov = as.matrix(V))
  n_obs  = length(model$y)                                                      # computed here: tibble() below creates a column called "model"

  tibble(
    model      = model_name,
    outcome    = outcome,
    term       = focal,
    n          = n_obs,
    n_families = n_distinct(data$randomfamid),
    logodds    = tests$beta,
    se         = tests$SE,
    p          = tests$p_tp,
    or         = exp(tests$beta),
    or_low     = exp(ci$CI_L),
    or_high    = exp(ci$CI_U),
    ame_pp     = 100 * ame$estimate[match(focal, ame$term)],
    ame_pp_low = 100 * ame$conf.low[match(focal, ame$term)],
    ame_pp_high= 100 * ame$conf.high[match(focal, ame$term)]
  )
}

## Prediction accuracy of nested models, plus a cluster-robust joint Wald test
## of the added terms.
compare_nested = function(data, outcome, base_terms, added_terms, comparison_name) {

  null_model = glm(reformulate("1", response = outcome), data = data, family = binomial)
  base_model = glm(reformulate(base_terms, response = outcome), data = data, family = binomial)
  full_model = glm(reformulate(c(base_terms, added_terms), response = outcome), data = data, family = binomial)

  mcfadden = function(m) as.numeric(1 - logLik(m) / logLik(null_model))

  ## Factor variables have one coefficient per dummy (named variable + level),
  ## matched by prefix as in glm_model_comparison_robust()
  added_coefs = unlist(lapply(added_terms, function(v)
    grep(paste0("^", v), names(coef(full_model)), value = TRUE)))
  added_coefs = added_coefs[!is.na(coef(full_model)[added_coefs])]

  V    = clubSandwich::vcovCR(full_model, cluster = data$randomfamid, type = "CR2")
  wald = clubSandwich::Wald_test(
    full_model,
    constraints = clubSandwich::constrain_zero(added_coefs, coef(full_model)),
    vcov        = V,
    test        = "chi-sq"
  )

  tibble(
    comparison     = comparison_name,
    outcome        = outcome,
    n              = length(full_model$y),
    auc_base       = as.numeric(calc_auc(base_model)),
    auc_full       = as.numeric(calc_auc(full_model)),
    delta_auc      = auc_full - auc_base,
    r2_base        = mcfadden(base_model),
    r2_full        = mcfadden(full_model),
    delta_r2       = r2_full - r2_base,
    wald_chisq     = wald$Fstat * wald$df_num,                                  # with test = "chi-sq", Fstat is chi-square / df
    wald_df        = wald$df_num,
    wald_p         = wald$p_val
  )
}

# Run models -------------------------------------------------------------------

covars_pgs      = c("sex1", pc_vars)
covars_adjusted = c("sex1", pc_vars, baseline_vars)

plan(multisession, workers = min(ncores_use, length(waves)))

ta = Sys.time()

results_by_wave = future_lapply(waves, function(w) {

  ## 1-2. One PGS at a time
  single = bind_rows(lapply(pgs_vars1, function(p) {
    bind_rows(
      fit_focal(df_a, w, p, covars_pgs,      "pgs"),
      fit_focal(df_a, w, p, covars_adjusted, "adjusted")
    )
  }))

  ## 3. All PGS together
  nested = bind_rows(
    compare_nested(df_a, w, covars_pgs,      pgs_vars1, "PGS beyond sex + PCs"),
    compare_nested(df_a, w, covars_adjusted, pgs_vars1, "PGS beyond baseline predictors"),
    compare_nested(df_a, w, covars_pgs,      baseline_vars, "Baseline predictors beyond sex + PCs")
  )

  list(single = single, nested = nested)
},
future.seed     = 1,
future.packages = c("tidyverse", "clubSandwich", "marginaleffects"),
future.globals  = TRUE
)

tb = Sys.time()
print(tb - ta)

plan(sequential)

# Combine and label ------------------------------------------------------------

add_labels = function(df) {
  df %>%
    mutate(
      wave = factor(waves_labels[match(outcome, waves)], levels = waves_labels),
      across(any_of("term"), ~ pgs_lookup$label[match(str_remove(.x, "1$"), pgs_lookup$short)], .names = "pgs_label")
    )
}

single_results = bind_rows(lapply(results_by_wave, `[[`, "single")) %>%
  add_labels() %>%
  group_by(model, outcome) %>%
  mutate(p_holm = p.adjust(p, method = "holm")) %>%                            # Holm correction across the 12 PGS within each wave
  ungroup()

nested_results = bind_rows(lapply(results_by_wave, `[[`, "nested")) %>%
  add_labels()

# Save results -----------------------------------------------------------------

saveRDS(
  list(
    single             = single_results,
    nested             = nested_results,
    waves              = waves,
    waves_labels       = waves_labels,
    baseline_vars      = baseline_vars,
    pgs_lookup         = pgs_lookup,
    n_twins            = nrow(df_a),
    n_families         = n_distinct(df_a$randomfamid),
    mice_logged_events = mice_logged_events,
    run_date           = Sys.Date()
  ),
  file = file.path("results", ifelse(test_mode, "14_pgs_A_participation_TEST.Rds", "14_pgs_A_participation.Rds"))
)
