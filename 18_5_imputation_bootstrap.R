# Run using docker container: bignardig/tidyverse451:v8
# Created 01-12-2026 (see PGS_ANALYSIS_NOTES.txt). Adapted from 15_quickpred_4_run_bootstrapping.R.
#
# 18_ analyses: compares each imputed dataset (Y12 cognitive ability and EA4 PGS,
# attritioned on the Y26 web test and imputed) with the original data, using
# .boot_compare_df (0_functions.R; no ACE), 40 clustered bootstrap resamples per
# imputed dataset (250 x 40 = 10,000 draws), as in 8_rq6_2 / 15_quickpred_4.
#
# Run from a terminal (plan(multicore) does not run in parallel inside RStudio):
#
#   docker run --rm -v /home/giaco:/home/rstudio -w /home/rstudio/Dropbox/Work/projects/12_teds_selectionbias \
#     -u 1000:1000 -e OMP_NUM_THREADS=1 -e OPENBLAS_NUM_THREADS=1 -e MKL_NUM_THREADS=1 \
#     bignardig/tidyverse451:v8 Rscript 18_5_imputation_bootstrap.R 2>&1 | tee results/18_5_log.txt
#
# Optional: IMPUTATION_TAG (default ""), BOOT_PER_IMPUTATION (default 10000 / number of imputations)
#
# Output: results/18_5_imputation_bootstrap.Rds
#   draws: matrix of bootstrap draws (rows) x statistics, columns as in 18_1
#   (md_lcg, md_pgs, smd_lcg, smd_pgs, var_lcg, var_pgs, cor), plus an imputation column

rm(list=ls())

source("18_0_setup.R")

output_tag = Sys.getenv("IMPUTATION_TAG", unset = "")
imputed    = readRDS(file.path("results", paste0("18_4_imputed", output_tag, ".Rds")))

n_workers               = 16
boot_per_imputation     = as.integer(Sys.getenv("BOOT_PER_IMPUTATION", unset = as.character(10000 / length(imputed))))

cat("Imputations:", length(imputed), "| bootstraps per imputation:", boot_per_imputation, "\n")

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Long format ------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

to_long = function(x) {
  x %>%
    select(randomfamid, random, sexzyg, all_of(focal_vars_all)) %>%
    pivot_longer(
      cols            = all_of(focal_vars_all),
      names_to        = c(".value", "twin_num"),
      names_pattern   = "(.+)(\\d)$",
      names_transform = list(twin_num = as.integer)
    )
}

original_long2 = to_long(original_wide_focal)
imputed_long   = lapply(imputed, to_long)

testthat::test_that("Imputed and original data aligned", {
  x = original_long2
  y = imputed_long[[1]]
  testthat::expect_equal(nrow(x), nrow(y))
  testthat::expect_equal(as.numeric(x$randomfamid), as.numeric(y$randomfamid))
  testthat::expect_equal(x$twin_num, y$twin_num)
  testthat::expect_identical(is.na(x$lcg), is.na(y$lcg))
  testthat::expect_identical(is.na(x$pgs_ea), is.na(y$pgs_ea))
  # Same twins and values as the long setup data (one row per twin)
  testthat::expect_equal(sort(as.numeric(x$lcg)), sort(as.numeric(original_long$lcg1)))
  testthat::expect_equal(sort(as.numeric(x$pgs_ea)), sort(as.numeric(original_long$pgs_ea1)))
})

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Bootstrap --------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

rm(imputed)
gc()

plan(multicore, workers = n_workers)

ta = Sys.time()

boot = future_lapply(imputed_long, function(df1_input) {
  .boot_compare_df(
    df1          = df1_input,                                                   # imputed
    df2          = original_long2,                                              # original
    B            = boot_per_imputation,
    vars         = focal_prefix,
    ace_analysis = FALSE
  )
},
future.seed = 1
)

tb = Sys.time()
print(tb - ta)

plan(sequential)

# Same statistic names as 18_1. compare_correlation() returns the lower triangle
# (one value for two variables); compare_md/smd/var return one value per variable
# in the order of focal_prefix (lcg, pgs_ea).
draws = bind_rows(lapply(seq_along(boot), function(k) {
  b = boot[[k]]
  tibble(
    imputation = k,
    md_lcg  = sapply(b$md,  `[`, 1), md_pgs  = sapply(b$md,  `[`, 2),
    smd_lcg = sapply(b$smd, `[`, 1), smd_pgs = sapply(b$smd, `[`, 2),
    var_lcg = sapply(b$var, `[`, 1), var_pgs = sapply(b$var, `[`, 2),
    cor     = sapply(b$cor_resid, `[`, 1)
  )
}))

stat_cols   = c("md_lcg", "md_pgs", "smd_lcg", "smd_pgs", "var_lcg", "var_pgs", "cor")
summary_tbl = bind_rows(lapply(stat_cols, function(s) .mean_qi_pd(draws[[s]]) %>% mutate(method = "imputed", stat = s)))

print(summary_tbl %>% select(method, stat, y, ymin, ymax, pval))

# Point estimates averaged over imputations (no resampling), for reference
point = sapply(imputed_long, function(d) {
  c(
    smd_lcg = (mean(d$lcg, na.rm = TRUE) - mean(original_long2$lcg, na.rm = TRUE)) / stats::sd(original_long2$lcg, na.rm = TRUE),
    smd_pgs = (mean(d$pgs_ea, na.rm = TRUE) - mean(original_long2$pgs_ea, na.rm = TRUE)) / stats::sd(original_long2$pgs_ea, na.rm = TRUE),
    cor     = cor(d$lcg, d$pgs_ea, use = "pairwise.complete.obs") - cor(original_long2$lcg, original_long2$pgs_ea, use = "pairwise.complete.obs")
  )
})
print(rowMeans(point))

saveRDS(
  list(
    draws               = as.matrix(draws[stat_cols]),
    imputation          = draws$imputation,
    summary             = summary_tbl,
    point_by_imputation = point,
    boot_per_imputation = boot_per_imputation,
    number_imputations  = length(imputed_long),
    run_time_mins       = as.numeric(difftime(tb, ta, units = "mins")),
    created             = Sys.time()
  ),
  file.path("results", paste0("18_5_imputation_bootstrap", output_tag, ".Rds"))
)

cat("Saved", file.path("results", paste0("18_5_imputation_bootstrap", output_tag, ".Rds")), "\n")
