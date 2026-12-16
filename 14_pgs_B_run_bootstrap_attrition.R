# Run using docker container: bignardig/tidyverse451:v8

# Analysis B: does attrition change the means, variances and intercorrelations
# of polygenic scores (PGS), and their correlations with the four adolescent
# outcomes from RQ3 (rq6y: Y12 depression, Y12 externalising, Y12 cognitive
# ability, GCSE grades)?
#
# Adapts the RQ3 attritioning approach (6_rq6_1_run_bootstrap_attritioning.R):
# attritioned samples set PGS and outcomes to missing for twins who did not
# participate at a given wave. ACE models are not fitted, as MZ co-twins' PGS
# are copies.
#
# Original sample (see PGS_ANALYSIS_NOTES.txt, D2 revised 2026-11-17): the full
# RQ3 sample (all ethnicities, same exclusions as RQ3), plus genotyped families
# without outcome data (so that the PGS sample is unchanged). PGS are only
# available for genotyped twins of White ethnic origin (df_pgs) and are NA for
# everyone else, so PGS statistics are always computed in the genotyped sample,
# while outcome statistics use the full sample, as in RQ3.
#
# Attrition waves are Y18, Y21, Y26 questionnaire, Y26 web test (i.e. after the
# adolescent outcomes were measured) and Genotyped (as in RQ3). For "Genotyped",
# twins without PGS are attritioned; hasgeno1 is not used because it is NA for
# twins not of White ethnic origin, who would then never be removed. At this
# time point all PGS statistics (and PGS-outcome correlations) are unchanged by
# construction; only the outcome statistics change.
#
# Run in the terminal, e.g.
#   Rscript 14_pgs_B_run_bootstrap_attrition.R
# For a quick test, set the number of bootstrap samples with PGS_B, e.g.
#   PGS_B=20 Rscript 14_pgs_B_run_bootstrap_attrition.R

# Load data --------------------------------------------------------------------

source("14_pgs_0_prepare.R")

# Arguments --------------------------------------------------------------------

B         = as.numeric(Sys.getenv("PGS_B", unset = 10000))
n_workers = ncores_use

## Participation outcomes used for attritioning: Y18, Y21, Y26 q'aire, Y26 web test, Genotyped
range_participation_outcomes = match(c("rcqdata1", "u1cdata1", "zmhdata1", "zcdata1", "hasgeno1"), rq1y_twin1)

if (anyNA(range_participation_outcomes)) stop("participation outcome not found in rq1y_twin1")

cat("Bootstrap samples:", B, "\nParticipation Outcomes:\n",
    paste0(rq1y_twin_labels_clean[range_participation_outcomes], sep = "\n"))

## Variable sets:
##   pgs        main PGS (residualised on PCs) only - SRMR for PGS alone
##   pgs_pheno  main PGS + adolescent outcomes - PGS-outcome correlations
##   pgsc_pheno chip-adjusted PGS + adolescent outcomes (sensitivity analysis)
## PGS means, variances and PGS-PGS correlations are identical in "pgs" and
## "pgs_pheno" (pairwise deletion); only the SRMR differs.
pgs_sets = list(
  pgs        = pgs_vars1,
  pgs_pheno  = c(pgs_vars1, rq6y),
  pgsc_pheno = c(pgsc_vars1, rq6y)
)

# Create attritioned datasets --------------------------------------------------

all_vars = c(pgs_vars1, pgsc_vars1, rq6y)

## Full sample, with the same exclusions as RQ3, but keeping genotyped families
## that have no outcome data (their PGS still count in the PGS statistics)
df_b = df %>%
  filter(!(randomfamid %in% exclude_fams_rq1x)) %>%
  filter(!(randomfamid %in% exclude_fams_onesib)) %>%
  filter(!(randomfamid %in% exclude_fams_rq6y) | randomfamid %in% df_pgs$randomfamid) %>%
  select(-any_of(c(pgs_vars1, pgsc_vars1))) %>%
  left_join(
    df_pgs %>% select(randomtwinid, all_of(c(pgs_vars1, pgsc_vars1))),
    by = "randomtwinid"
  ) %>%
  arrange(randomfamid, twin)

## "Genotyped" participation = twin has PGS (MZ co-twins of a genotyped twin
## have their twin's PGS, matching the hasgeno recoding in 0_load_data.R)
df_b$hasgeno1 = as.integer(!is.na(df_b$pgs_ea1))

testthat::test_that("Original sample contains the RQ3 sample and the full PGS sample", {
  rq3_fams = df %>%
    filter(!(randomfamid %in% exclude_fams_rq1x)) %>%
    filter(!(randomfamid %in% exclude_fams_onesib)) %>%
    filter(!(randomfamid %in% exclude_fams_rq6y)) %>%
    pull(randomfamid)
  testthat::expect_setequal(unique(df_b$randomfamid), union(rq3_fams, df_pgs$randomfamid))
  testthat::expect_true(all(table(df_b$randomfamid) == 2))
  testthat::expect_equal(sum(!is.na(df_b$pgs_ea1)), sum(!is.na(df_pgs$pgs_ea1)))
  pgs_check = df_pgs %>% select(randomtwinid, pgs_ea_check = pgs_ea1) %>% inner_join(df_b, by = "randomtwinid")
  testthat::expect_identical(as.numeric(pgs_check$pgs_ea_check), as.numeric(pgs_check$pgs_ea1))
})

original_dataset = df_b %>%
  select("randomfamid", "twin", "random", "x3zygos", "sexzyg", all_of(all_vars)) %>%
  mutate(across(all_of(rq6y), as.numeric))

attritioned_datasets = list()

for (i in seq_along(rq1y_twin1)){

  filter = as.numeric(df_b[[rq1y_twin1[i]]]) == 0 # 1 = present (Y), 0 = not-present (N)

  attritioned_datasets[[i]] = original_dataset

  attritioned_datasets[[i]][which(filter), all_vars] = NA

}

names(attritioned_datasets) = rq1y_twin1

testthat::test_that("Genotyped attritioning leaves PGS unchanged and removes outcomes of twins without PGS", {
  geno = attritioned_datasets[["hasgeno1"]]
  testthat::expect_identical(geno[c(pgs_vars1, pgsc_vars1)], original_dataset[c(pgs_vars1, pgsc_vars1)])
  testthat::expect_true(all(is.na(geno[is.na(geno$pgs_ea1), rq6y])))
})

# Sample sizes -----------------------------------------------------------------

n_with_outcome = function(data) sum(rowSums(!is.na(data[rq6y])) > 0)

sample_sizes = lapply(range_participation_outcomes, function(i) {
  tibble(
    participation_var               = rq1y_twin1[i],
    participation_label             = rq1y_twin_labels_clean_extrashort[i],
    n_twins_original                = sum(!is.na(original_dataset$pgs_ea1)),
    n_twins_attritioned             = sum(!is.na(attritioned_datasets[[i]]$pgs_ea1)),
    n_families_attritioned          = n_distinct(attritioned_datasets[[i]]$randomfamid[!is.na(attritioned_datasets[[i]]$pgs_ea1)]),
    n_twins_outcome_original        = n_with_outcome(original_dataset),
    n_twins_outcome_attritioned     = n_with_outcome(attritioned_datasets[[i]])
  )
}) %>%
  bind_rows() %>%
  mutate(
    percent_retained         = 100 * n_twins_attritioned / n_twins_original,
    percent_retained_outcome = 100 * n_twins_outcome_attritioned / n_twins_outcome_original
  )

print(sample_sizes)

# Run bootstrapped attritioning analyses ---------------------------------------

joblist = expand.grid(
  i       = range_participation_outcomes,
  pgs_set = names(pgs_sets),
  stringsAsFactors = FALSE
)

plan(multisession, workers = n_workers)

ta = Sys.time()

pgs_comparisons = future_lapply(seq_len(nrow(joblist)), function(j) {
  i    = joblist$i[j]
  vars = pgs_sets[[joblist$pgs_set[j]]]
  compare_df(
    df1          = attritioned_datasets[[i]][c("randomfamid", "sexzyg", vars)],
    df2          = original_dataset[c("randomfamid", "sexzyg", vars)],
    vars         = vars,
    B            = B,
    ace_analysis = FALSE
  )
},
future.seed     = 1,
future.packages = c("tidyverse"),
future.globals  = TRUE
)

tb = Sys.time()
print(tb - ta)

plan(sequential)

names(pgs_comparisons) = paste(joblist$pgs_set, rq1y_twin1[joblist$i], sep = "_")

# Save results -----------------------------------------------------------------

saveRDS(
  list(
    comparisons  = pgs_comparisons,
    joblist      = joblist,
    pgs_sets     = pgs_sets,
    pgs_lookup   = pgs_lookup,
    original_dataset = original_dataset,                                        # for the original-sample correlation plot in 14_pgs_B_results.qmd
    B            = B,
    run_date     = Sys.Date()
  ),
  file = file.path("results", "14_pgs_B_comparisons.Rds")
)

saveRDS(sample_sizes, file = file.path("results", "14_pgs_B_sample_sizes.Rds"))
