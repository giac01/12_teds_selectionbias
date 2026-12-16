# Run using docker container: bignardig/tidyverse451:v8
# Created 01-12-2026 (see PGS_ANALYSIS_NOTES.txt). Adapted from 15_quickpred_3_imputation_combine.R.
#
# Combines the CREATE outputs of the 18_ imputation (one file per imputation, each
# holding the mids objects of the 5 sex-zygosity groups) into completed datasets.
#
#   1. 18_2_imputation_prepare.R      prepare the input (local)
#   2. 18_3_imputation_cluster_slurm  run the imputations on CREATE
#   3. 18_4_imputation_combine.R      (this script) combine the outputs (local)
#   4. 18_5_imputation_bootstrap.R    bootstrap comparisons (local)
#
# Before running: copy the cluster outputs back to results/18_3_cluster/.
#
#   docker run --rm -v /home/giaco:/home/rstudio -w /home/rstudio/Dropbox/Work/projects/12_teds_selectionbias \
#     -u 1000:1000 bignardig/tidyverse451:v8 Rscript 18_4_imputation_combine.R
#
# Optional: IMPUTATION_TAG (default ""; must match step 1)
#
# After imputation, for each completed dataset:
#   - rows are put back in the order of the original data;
#   - MZ co-twin EA4 PGS (not imputed) are set equal to the twin's (imputed) PGS;
#   - focal values that were missing in the ORIGINAL data (e.g. twins never
#     genotyped, or without Y12 cognition data) are set back to NA, so only the
#     attritioned values are replaced by imputations;
#   - only the identifiers and the focal variables are kept.
#
# Output:
#   results/18_4_imputed.Rds       list of completed (wide) datasets, one per imputation
#   results/18_4_diagnostics.Rds   chain means/variances of the focal variables (convergence),
#                                  loggedEvents summary, run times

rm(list=ls())

library(tidyverse)
library(mice)

output_tag         = Sys.getenv("IMPUTATION_TAG", unset = "")
results_file       = function(name) file.path("results", paste0(name, output_tag, ".Rds"))
cluster_output_dir = file.path("results", paste0("18_3_cluster", output_tag))

combine_input = readRDS(results_file("18_2_combine_input"))

original_wide_focal    = combine_input$original_wide_focal
attritioned_wide_focal = combine_input$attritioned_wide_focal
focal_prefix           = combine_input$focal_prefix
focal_vars_all         = combine_input$focal_vars_all
tasks                  = combine_input$tasks
number_imputations     = combine_input$number_imputations
number_iterations      = combine_input$number_iterations

cat("Imputations:", number_imputations, "| iterations:", number_iterations, "| tag:", output_tag, "\n")

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Read the cluster outputs -----------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

cluster_files = file.path(cluster_output_dir, sprintf("imputation_%03d.Rds", 1:number_imputations))
missing_files = cluster_files[!file.exists(cluster_files)]
if (length(missing_files) > 0) {
  stop(length(missing_files), " cluster output files are missing, e.g. ", paste(head(basename(missing_files), 5), collapse = ", "))
}

imputed     = vector("list", number_imputations)
chain_stats = list()
logged      = list()
run_times   = numeric(number_imputations)

is_mz = str_detect(as.character(original_wide_focal$sexzyg), "^MZ")

for (k in 1:number_imputations) {
  out = readRDS(cluster_files[k])
  if (!identical(out$tasks_run$group, tasks$group[tasks$imputation == k])) stop("Task mismatch in ", cluster_files[k])
  if (out$number_iterations != number_iterations) stop("Number of iterations differs in ", cluster_files[k])
  run_times[k] = out$run_time_mins

  # Completed data: rbind the groups, restore the original row order
  d = do.call(rbind.data.frame, lapply(out$imputations, function(m) mice::complete(m, action = 1)))
  d = d[match(original_wide_focal$randomfamid, d$randomfamid), ]
  if (!isTRUE(all.equal(d$randomfamid, original_wide_focal$randomfamid, check.attributes = FALSE))) stop("randomfamid order mismatch")
  if (!isTRUE(all.equal(as.character(d$sexzyg), as.character(original_wide_focal$sexzyg)))) stop("sexzyg mismatch")

  # MZ co-twin PGS: one shared genotype
  d$pgs_ea2[is_mz] = d$pgs_ea1[is_mz]

  # Values missing in the original data stay missing
  for (v in focal_vars_all) d[[v]][is.na(original_wide_focal[[v]])] = NA

  imputed[[k]] = d %>% select(all_of(colnames(original_wide_focal)))

  # Convergence diagnostics: chain mean and variance of the imputed values per iteration
  for (j in seq_along(out$imputations)) {
    m  = out$imputations[[j]]
    g  = out$tasks_run$group[j]                                                 # (not inside mutate: loggedEvents has a column called "out")
    vs = intersect(focal_vars_all, names(m$method)[m$method != ""])
    chain_stats[[length(chain_stats) + 1]] = bind_rows(
      as_tibble(t(m$chainMean[vs, , 1]), .name_repair = "minimal") %>% mutate(stat = "mean", iteration = row_number()),
      as_tibble(t(m$chainVar[vs, , 1]),  .name_repair = "minimal") %>% mutate(stat = "var",  iteration = row_number())
    ) %>%
      pivot_longer(all_of(vs), names_to = "variable") %>%
      mutate(imputation = k, group = g)
    if (!is.null(m$loggedEvents)) logged[[length(logged) + 1]] = as_tibble(m$loggedEvents) %>% mutate(imputation = k, group = g)
  }
}

chain_stats = bind_rows(chain_stats)
logged      = bind_rows(logged)

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Checks -----------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

testthat::test_that("Imputed datasets are correct", {
  testthat::expect_length(imputed, number_imputations)
  for (k in c(1, number_imputations)) {
    d = imputed[[k]]
    for (v in focal_vars_all) {
      orig_obs = !is.na(original_wide_focal[[v]])
      attr_obs = !is.na(attritioned_wide_focal[[v]])
      testthat::expect_identical(is.na(d[[v]]), !orig_obs)                       # complete wherever the original data were observed
      testthat::expect_equal(d[[v]][attr_obs], original_wide_focal[[v]][attr_obs])  # values kept after attrition unchanged
    }
    testthat::expect_equal(d$pgs_ea1[is_mz], d$pgs_ea2[is_mz])                  # MZ co-twins share one PGS
    # MZ twins whose co-twin took part get their true PGS back
    mz_fill = is_mz & is.na(attritioned_wide_focal$pgs_ea1) & !is.na(attritioned_wide_focal$pgs_ea2)
    testthat::expect_equal(d$pgs_ea1[mz_fill], original_wide_focal$pgs_ea1[mz_fill])
  }
  if (number_imputations > 1) {                                                 # imputed values vary between imputations
    att = is.na(attritioned_wide_focal$lcg1) & !is.na(original_wide_focal$lcg1)
    testthat::expect_false(isTRUE(all.equal(imputed[[1]]$lcg1[att], imputed[[2]]$lcg1[att])))
  }
})

saveRDS(imputed, results_file("18_4_imputed"))
saveRDS(
  list(
    chain_stats       = chain_stats,
    logged_events     = logged %>% count(group, dep, meth, out, name = "n_imputations_x_iterations"),
    run_times         = run_times,
    number_iterations = number_iterations
  ),
  results_file("18_4_diagnostics")
)

cat("Saved", results_file("18_4_imputed"), "and", results_file("18_4_diagnostics"), "\n")
cat("Median run time per imputation:", round(median(run_times), 2), "min\n")
