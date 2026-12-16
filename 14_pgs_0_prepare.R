# Run using docker container: bignardig/tidyverse451:v8

# Prepares the polygenic score (PGS) dataset used by all 14_pgs_ scripts.
# See PGS_ANALYSIS_NOTES.txt for the decisions behind each step.
#
# 0_load_data.R is sourced unchanged (it reads the July 2025 data file). The PGS,
# principal components (PCs) and chip type are then taken from the newer data
# file, after checking that all other variables shared by the two files match.
#
# Creates:
#   df_pgs           one row per twin; families with >= 1 genotyped twin
#   pgs_lookup       raw PGS names, short names and labels
#   pgs_vars1/2      main PGS (residualised on PCs), twin and co-twin versions
#   pgsc_vars1/2     sensitivity PGS (residualised on PCs and chip type)

# Load data --------------------------------------------------------------------

source("0_load_data.R")

pgs_data_file = file.path("data", "732 GB FINAL 29102026.sav")

df_new = haven::read_sav(pgs_data_file)

## Check the new file matches the old one, apart from the genetic variables ----

genetic_vars = c("chiptype", paste0("PC", 1:10))

df_old_raw = df0 %>% arrange(randomtwinid)
df_new_raw = df_new %>% arrange(randomtwinid)

shared_vars = setdiff(intersect(original_colnames, colnames(df_new_raw)), genetic_vars)

mismatched_vars = shared_vars[!sapply(shared_vars, function(v)
  isTRUE(all.equal(as.vector(df_old_raw[[v]]), as.vector(df_new_raw[[v]]), check.attributes = FALSE))
)]

testthat::test_that("New data file matches old file on all non-genetic variables", {
  testthat::expect_equal(nrow(df_old_raw), nrow(df_new_raw))
  testthat::expect_identical(df_old_raw$randomtwinid, df_new_raw$randomtwinid)
  testthat::expect_length(mismatched_vars, 0)
})

rm(df_old_raw, df_new_raw, shared_vars, mismatched_vars)

# PGS variable names and labels ------------------------------------------------

pgs_lookup = tibble::tribble(
  ~raw,                                  ~short,       ~label,
  "EA4_no23andme_Okbay2022",             "pgs_ea",     "Educational attainment",
  "Cognitive_Demange2021",               "pgs_cog",    "Cognitive performance",
  "ExecutiveFunction_Hatoum2022",        "pgs_ef",     "Executive function",
  "MDD_no23andme_Adams2024",             "pgs_mdd",    "Major depression",
  "Anxiety_Purves2019",                  "pgs_anx",    "Anxiety",
  "Neuroticism_no23andme_Nagel2018",     "pgs_neu",    "Neuroticism",
  "ADHD_Demontis2023",                   "pgs_adhd",   "ADHD",
  "Externalizing_Linner2021",            "pgs_ext",    "Externalising",
  "ASD_Grove2019",                       "pgs_asd",    "Autism",
  "Schizophrenia_Trubetskoy2022",        "pgs_scz",    "Schizophrenia",
  "Risk_RiskTolerance_Linner2019_FRCT1", "pgs_risk",   "Risk tolerance",
  "SocDepriv_Hill2016_FRCT1",            "pgs_socdep", "Social deprivation"
)

pgs_lookup$short_chip = str_replace(pgs_lookup$short, "^pgs_", "pgsc_")

pgs_vars1  = paste0(pgs_lookup$short, "1")
pgs_vars2  = paste0(pgs_lookup$short, "2")
pgsc_vars1 = paste0(pgs_lookup$short_chip, "1")
pgsc_vars2 = paste0(pgs_lookup$short_chip, "2")

pc_vars = paste0("PC", 1:10)

# Join genetic variables from the new file -------------------------------------

df_genetic = df_new %>%
  select(randomtwinid, all_of(pgs_lookup$raw), all_of(pc_vars), chiptype) %>%
  mutate(
    across(everything(), haven::zap_labels),
    chiptype = factor(chiptype, levels = 1:2, labels = c("Affymetrix", "OEE"))
  )

testthat::test_that("chiptype coded as expected", {
  testthat::expect_identical(
    unname(attr(df_new$chiptype, "labels")[c("Affymetrix", "OEE")]),
    c(1, 2)
  )
})

df_pgs = df %>%
  select(-any_of(c(genetic_vars, pgs_lookup$raw))) %>%
  left_join(df_genetic, by = "randomtwinid")

rm(df_genetic, df_new)

# Analysis sample --------------------------------------------------------------

df_pgs = df_pgs %>%
  filter(!(randomfamid %in% exclude_fams_rq1x)) %>%
  filter(!(randomfamid %in% exclude_fams_onesib)) %>%
  filter(!is.na(hasgeno1)) %>%                                                  # White ethnic origin only (as for the genotyped outcome in RQ1)
  group_by(randomfamid) %>%
  filter(any(!is.na(EA4_no23andme_Okbay2022))) %>%
  ungroup() %>%
  arrange(randomfamid, twin)

testthat::test_that("Every family has exactly two rows", {
  testthat::expect_true(all(table(df_pgs$randomfamid) == 2))
})

testthat::test_that("All PGS are missing for the same twins", {
  missing_pattern = is.na(df_pgs[pgs_lookup$raw])
  testthat::expect_true(all(missing_pattern == missing_pattern[, 1]))
})

## Reverse the Anxiety PGS -----------------------------------------------------

# As supplied, the Anxiety PGS (Purves 2019) correlates negatively with the MDD
# (r = -.32) and Neuroticism (r = -.29) PGS, and predicts lower depression and
# higher GCSE grades, so it appears to be scored in the opposite direction to
# the other PGS (anxiety and depression are strongly positively genetically
# correlated). It is reversed here so that higher scores mean higher genetic
# propensity for anxiety. TO CONFIRM with the TEDS data team (see
# PGS_ANALYSIS_NOTES.txt).
df_pgs$Anxiety_Purves2019 = -df_pgs$Anxiety_Purves2019

testthat::test_that("Anxiety PGS correlates positively with the MDD and Neuroticism PGS", {
  testthat::expect_gt(cor(df_pgs$Anxiety_Purves2019, df_pgs$MDD_no23andme_Adams2024, use = "complete.obs"), 0)
  testthat::expect_gt(cor(df_pgs$Anxiety_Purves2019, df_pgs$Neuroticism_no23andme_Nagel2018, use = "complete.obs"), 0)
})

# Residualise and standardise PGS ----------------------------------------------

# MZ co-twins share one genotype (their PGS and PCs are copies), so each MZ
# twin is given weight 0.5 so that every genotype counts once.
df_pgs$genotype_weight = ifelse(df_pgs$zygos == "1", 0.5, 1)

residualise_pgs = function(pgs, covariates, weights) {
  model_data = data.frame(pgs = pgs, covariates)
  fit        = lm(pgs ~ ., data = model_data, weights = weights, na.action = na.exclude)
  resid      = as.numeric(residuals(fit))
  resid_mean = weighted.mean(resid, weights, na.rm = TRUE)
  resid_sd   = sqrt(Hmisc::wtd.var(resid, weights, normwt = TRUE, na.rm = TRUE))
  return((resid - resid_mean) / resid_sd)
}

for (i in seq_len(nrow(pgs_lookup))) {
  # Main analyses: residualised on PCs only
  df_pgs[[pgs_vars1[i]]] = residualise_pgs(
    pgs        = df_pgs[[pgs_lookup$raw[i]]],
    covariates = df_pgs[pc_vars],
    weights    = df_pgs$genotype_weight
  )
  # Sensitivity analyses: residualised on PCs and chip type
  df_pgs[[pgsc_vars1[i]]] = residualise_pgs(
    pgs        = df_pgs[[pgs_lookup$raw[i]]],
    covariates = df_pgs[c(pc_vars, "chiptype")],
    weights    = df_pgs$genotype_weight
  )
  attr(df_pgs[[pgs_vars1[i]]],  "label") = paste0("PGS: ", pgs_lookup$label[i])
  attr(df_pgs[[pgsc_vars1[i]]], "label") = paste0("PGS: ", pgs_lookup$label[i], " (chip-adjusted)")
}

## Co-twin versions (suffix 2), matching the double-entered TEDS format --------

df_pgs = df_pgs %>%
  group_by(randomfamid) %>%
  mutate(across(all_of(c(pgs_vars1, pgsc_vars1)), rev, .names = "{str_replace(.col, '1$', '2')}")) %>%
  ungroup()

testthat::test_that("PGS residualised, standardised and co-twin versions created", {
  w = df_pgs$genotype_weight
  testthat::expect_equal(weighted.mean(df_pgs$pgs_ea1, w, na.rm = TRUE), 0, tolerance = 1e-8)
  testthat::expect_equal(sqrt(Hmisc::wtd.var(df_pgs$pgs_ea1, w, normwt = TRUE)), 1, tolerance = 1e-8)
  mz = df_pgs %>% filter(zygos == "1", !is.na(pgs_ea1))
  testthat::expect_equal(as.numeric(mz$pgs_ea1), as.numeric(mz$pgs_ea2))
  testthat::expect_true(all(pgs_vars2 %in% colnames(df_pgs)))
  testthat::expect_true(all(pgsc_vars2 %in% colnames(df_pgs)))
})

# Order PGS for presentation ---------------------------------------------------

# Hierarchical clustering (average linkage, distance = 1 - r) of the PGS
# correlations, using one twin per MZ pair so each genotype counts once. Plots
# and tables use pgs_order so that more strongly correlated PGS appear together.
# Distance 1 - r keeps negatively correlated PGS (e.g. educational attainment
# and ADHD) apart.
pgs_unique_genotypes = df_pgs %>%
  filter(!is.na(pgs_ea1), zygos == "2" | twin == 1)

pgs_cor           = cor(pgs_unique_genotypes[pgs_vars1])
dimnames(pgs_cor) = list(pgs_lookup$label, pgs_lookup$label)

pgs_hclust = hclust(as.dist(1 - pgs_cor), method = "average")
pgs_order  = pgs_hclust$labels[pgs_hclust$order]

# The direction of a dendrogram is arbitrary: start with educational attainment
if (match("Educational attainment", pgs_order) > length(pgs_order) / 2) pgs_order = rev(pgs_order)

rm(pgs_unique_genotypes)

cat("PGS order (clustered):", paste(pgs_order, collapse = " | "), "\n")

cat(
  "PGS analysis sample:", n_distinct(df_pgs$randomfamid), "families,",
  sum(!is.na(df_pgs$pgs_ea1)), "twins with PGS (",
  sum(!is.na(df_pgs$pgs_ea1) & df_pgs$zygos == "1") / 2 +
    sum(!is.na(df_pgs$pgs_ea1) & df_pgs$zygos != "1"), "unique genotypes)\n"
)
