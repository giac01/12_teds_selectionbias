# Run using docker container: bignardig/tidyverse451:v8
# Created 01-12-2026 (see PGS_ANALYSIS_NOTES.txt, entry 2026-12-01)
#
# SHARED SETUP for the 18_ analyses: can weighting or multiple imputation remove
# the attrition bias in the correlation between Y12 cognitive ability and the
# educational attainment (EA4) PGS?
#
# Background: in 14_pgs_B, attritioning on the Y26 web test lowered this
# correlation by about .07 (the only one of 120 PGS-outcome correlation changes
# significant after FDR correction).
#
# Design (agreed 2026-12-01):
#   - Sample: the RQ3 sample (exclude_fams_rq1x, exclude_fams_onesib,
#     exclude_fams_rq6y), as in 16_method_comparison. Statistics use all
#     available data for each variable (pairwise): cognition statistics use every
#     twin with cognition data, PGS statistics use genotyped twins, and the
#     correlation uses twins with both.
#   - Attrition: Y26 web test (zcdata) only.
#   - Only the two focal variables are attritioned (and imputed): lcg (Y12
#     cognitive ability) and pgs_ea (EA4 PGS). Every other variable keeps its
#     original data.
#   - Statistics: means (MD, SMD), variances (% change) and the correlation.
#     No ACE models (the MZ co-twin PGS are copies, so ACE on PGS is meaningless).
#
# Sourced by:
#   18_1_unadjusted_weighting.R      unadjusted + weighted comparisons (local)
#   18_2_imputation_prepare.R        imputation input for CREATE (local)
#   18_4_imputation_combine.R        (does not source this; uses the saved combine input)
#   18_5_imputation_bootstrap.R      imputed comparisons (local)
#   18_6_results.qmd                 results page
#
# Creates:
#   df                  RQ3 sample, long format (both twins of each family, own values in *1)
#   df_wide             one row per family (random == 1): *1 = this twin, *2 = co-twin
#   focal_prefix        c("lcg", "pgs_ea")
#   focal_vars          own-value names used in the long data, c("lcg1", "pgs_ea1")
#   focal_vars_all      twin and co-twin names in the wide data
#   original_long       / attritioned_long   (randomfamid, twin, random, x3zygos, sexzyg, focal_vars)
#   original_wide_focal / attritioned_wide_focal   (same, wide; focal_vars_all)

source("0_load_data_with_pgs.R")                                                # 0_load_data.R + PC-residualised PGS. NB: clears the environment

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Settings ---------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

focal_prefix   = c("lcg", "pgs_ea")
focal_labels   = c("Cognitive ability (Y12)", "Educational attainment PGS")
focal_vars     = paste0(focal_prefix, "1")                                      # own values (long data)
focal_vars_all = c(paste0(focal_prefix, "1"), paste0(focal_prefix, "2"))        # twin and co-twin (wide data)

attrition_var       = "zcdata"                                                  # Y26 web test
attrition_var_twin1 = paste0(attrition_var, "1")
attrition_var_twin2 = paste0(attrition_var, "2")
attrition_label     = "Y26 web test"

id_vars = c("randomfamid", "twin", "random", "x3zygos", "sexzyg")

# Other PGS are NOT used anywhere in the 18_ analyses (user decision 2026-12-01:
# in real data they would be missing for exactly the same twins as the EA4 PGS)
other_pgs_vars = setdiff(rq6z_pgs_vars, c("pgs_ea1", "pgs_ea2"))

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Participant exclusions (as RQ3) ---------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

a = nrow(df)

df = df %>%
  filter(!(randomfamid %in% exclude_fams_rq1x)) %>%
  filter(!(randomfamid %in% exclude_fams_onesib)) %>%
  filter(!(randomfamid %in% exclude_fams_rq6y))

cat("18_0_setup: excluded", a - nrow(df), "rows;", nrow(df), "twins in", n_distinct(df$randomfamid), "families\n")

rm(a)

df_wide = df %>% filter(random == 1)

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Original and attritioned data ------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

## Long format (one row per twin; used by the unadjusted and weighted analyses) ----

original_long    = df %>% select(all_of(id_vars), all_of(focal_vars))
attritioned_long = original_long

attrition_filter_long = as.numeric(df[[attrition_var_twin1]]) == 0              # 1 = took part, 0 = did not
attritioned_long[which(attrition_filter_long), focal_vars] = NA

## Wide format (one row per family; used by the imputation) ----------------------

original_wide_focal    = df_wide %>% select(all_of(id_vars), all_of(focal_vars_all))
attritioned_wide_focal = original_wide_focal

attritioned_wide_focal[which(as.numeric(df_wide[[attrition_var_twin1]]) == 0), paste0(focal_prefix, "1")] = NA
attritioned_wide_focal[which(as.numeric(df_wide[[attrition_var_twin2]]) == 0), paste0(focal_prefix, "2")] = NA

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Checks -----------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

testthat::test_that("18_0 setup: data structure", {
  testthat::expect_true(all(table(df$randomfamid) == 2))                        # twin pairs only
  testthat::expect_equal(nrow(df_wide), n_distinct(df$randomfamid))
  testthat::expect_true(all(df[[attrition_var_twin1]] %in% c(0, 1)))
  testthat::expect_true(all(c(focal_vars_all) %in% colnames(df)))

  # Wide co-twin columns are the co-twin's own values
  co = df %>% filter(random == 0) %>% select(randomfamid, lcg1, pgs_ea1, zcdata1)
  w  = df_wide %>% select(randomfamid, lcg2, pgs_ea2, zcdata2) %>% left_join(co, by = "randomfamid")
  testthat::expect_equal(as.numeric(w$lcg2),    as.numeric(w$lcg1))
  testthat::expect_equal(as.numeric(w$pgs_ea2), as.numeric(w$pgs_ea1))
  testthat::expect_equal(as.numeric(w$zcdata2), as.numeric(w$zcdata1))

  # Attrition only ever removes data, and only for non-participants
  testthat::expect_true(all(is.na(attritioned_long$lcg1[attrition_filter_long])))
  testthat::expect_equal(attritioned_long$lcg1[!attrition_filter_long], original_long$lcg1[!attrition_filter_long])
  testthat::expect_equal(attritioned_long$pgs_ea1[!attrition_filter_long], original_long$pgs_ea1[!attrition_filter_long])
})

cat("18_0_setup: observed (original -> attritioned):",
    "lcg", sum(!is.na(original_long$lcg1)), "->", sum(!is.na(attritioned_long$lcg1)),
    "| pgs_ea", sum(!is.na(original_long$pgs_ea1)), "->", sum(!is.na(attritioned_long$pgs_ea1)),
    "| both", sum(complete.cases(original_long[focal_vars])), "->", sum(complete.cases(attritioned_long[focal_vars])), "\n")
