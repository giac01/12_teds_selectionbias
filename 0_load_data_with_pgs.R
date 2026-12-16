# Run using docker container: bignardig/tidyverse451:v8

# Loads the data (0_load_data.R) and adds the 12 polygenic scores (PGS) to df,
# for scripts that use the PGS as auxiliary variables (RQ6 multiple imputation).
#
# The PGS are the same as in the 14_pgs_ analyses: taken from the newer data
# file, residualised on genetic PCs 1-10 and standardised in the genotyped
# sample (see 14_pgs_0_prepare.R and PGS_ANALYSIS_NOTES.txt). Twins without
# genotype data (including all twins not of White ethnic origin) have NA.
#
# Adds to df:  pgs_*1 (twin's own PGS) and pgs_*2 (co-twin's PGS)
# Also creates: rq6z_pgs_vars (names of these 24 variables)

source("14_pgs_0_prepare.R")                                                    # also sources 0_load_data.R

rq6z_pgs_vars = c(pgs_vars1, pgs_vars2)

df = df %>%
  select(-any_of(rq6z_pgs_vars)) %>%
  left_join(
    df_pgs %>% select(randomtwinid, all_of(rq6z_pgs_vars)),
    by = "randomtwinid"
  )

## Variable labels (twin-2 versions lose their label when created in 14_pgs_0_prepare.R)
for (i in seq_len(nrow(pgs_lookup))) {
  attr(df[[pgs_vars1[i]]], "label") = paste0("PGS: ", pgs_lookup$label[i])
  attr(df[[pgs_vars2[i]]], "label") = paste0("PGS: ", pgs_lookup$label[i], " (co-twin)")
}

testthat::test_that("PGS added to df", {
  testthat::expect_true(all(rq6z_pgs_vars %in% colnames(df)))
  testthat::expect_equal(sum(!is.na(df$pgs_ea1)), sum(!is.na(df_pgs$pgs_ea1)))
  mz = df %>% filter(zygos == "1", !is.na(pgs_ea1), !is.na(pgs_ea2))
  testthat::expect_equal(as.numeric(mz$pgs_ea1), as.numeric(mz$pgs_ea2))       # MZ co-twins share one genotype
  testthat::expect_true(all(is.na(df$pgs_ea1[is.na(df$hasgeno1)])))             # no PGS outside the White genotyped sample
})
