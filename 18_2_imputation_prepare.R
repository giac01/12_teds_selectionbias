# Run using docker container: bignardig/tidyverse451:v8 (on the KCL CREATE HPC:
# the same image as a Singularity file, tidyverse451_v8.sif)
# Created 01-12-2026 (see PGS_ANALYSIS_NOTES.txt)
#
# 18_ analyses (see 18_0_setup.R): prepares the multiple imputation of Y12
# cognitive ability (lcg) and the EA4 PGS (pgs_ea) after attrition on the Y26
# web test. Adapted from 15_quickpred_1_imputation_prepare.R:
#   - one attrition time point (Y26 web test) instead of four;
#   - only lcg and pgs_ea (twin and co-twin) are attritioned and are the
#     "outcomes" of the imputation; they always predict each other (twin and
#     co-twin), whatever quickpred selects;
#   - candidate auxiliary variables: the RQ3 auxiliary variables (rq6z_vars) and
#     GCSE (twin and co-twin), which keep their original data. NO Year 12
#     variables are used (incl. the Y12 MFQ and SDQ externalising RQ3 outcomes), to
#     simulate losing all data from the Y12 time point. The other 11 PGS are NOT used;
#   - auxiliary variables chosen with mice::quickpred, as in 15_: on the
#     attritioned data pooled over the sex-zygosity groups, mincor .2, minpuc .25,
#     a variable is kept if selected for at least one of the four focal columns,
#     twin and co-twin versions kept together;
#   - imputation by sex-zygosity group (wide data, one row per family), pmm,
#     250 imputations x 75 iterations (one mice run with m = 1 per task).
#
# MZ twins share one genotype. In the MZ groups, a twin's missing EA4 PGS is
# filled with their co-twin's observed PGS before imputation (the co-twin's
# genotype IS their genotype), the co-twin PGS column is switched off (not imputed,
# not a predictor), and after imputation it is set equal to the twin's PGS (step 4).
# So imputation recovers the PGS of an MZ non-participant whose co-twin took part,
# exactly; this is part of what imputation (but not weighting) can do.
#
# Steps:
#   1. 18_2_imputation_prepare.R (this script, local), saves
#        results/18_2_cluster_input.Rds   (copied to CREATE)
#        results/18_2_combine_input.Rds   (stays local)
#        results/18_2_aux_selection.Rds   (selected variables, predictor matrix)
#   2. 18_3_imputation_cluster_slurm on CREATE (runs 18_3_imputation_cluster_task.R)
#   3. 18_4_imputation_combine.R (local) -> results/18_4_imputed.Rds
#   4. 18_5_imputation_bootstrap.R (local) -> results/18_5_imputation_bootstrap.Rds
#   5. 18_6_results.qmd
#
#   docker run --rm -v /home/giaco:/home/rstudio -w /home/rstudio/Dropbox/Work/projects/12_teds_selectionbias \
#     -u 1000:1000 bignardig/tidyverse451:v8 Rscript 18_2_imputation_prepare.R
#
# Optional settings:
#   IMPUTATION_N          number of imputations              (default 250)
#   IMPUTATION_ITER       number of MICE iterations           (default 75)
#   IMPUTATION_AUX_MINCOR quickpred minimum correlation       (default 0.2)
#   IMPUTATION_AUX_MINPUC quickpred minimum usable cases      (default 0.25)
#   IMPUTATION_TAG        suffix added to all output files     (default ""; e.g. "_TEST"; give the same tag to steps 2-4)

rm(list=ls())

source("18_0_setup.R")                                                          # clears the environment, so settings come after it

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Settings ---------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

number_imputations = as.integer(Sys.getenv("IMPUTATION_N",    unset = "250"))
number_iterations  = as.integer(Sys.getenv("IMPUTATION_ITER", unset = "75"))
aux_mincor         = as.numeric(Sys.getenv("IMPUTATION_AUX_MINCOR", unset = "0.2"))
aux_minpuc         = as.numeric(Sys.getenv("IMPUTATION_AUX_MINPUC", unset = "0.25"))
output_tag         = Sys.getenv("IMPUTATION_TAG", unset = "")

results_file = function(name) file.path("results", paste0(name, output_tag, ".Rds"))

cat("Imputations:", number_imputations, "| iterations:", number_iterations, "| tag:", output_tag, "\n")

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Imputation data --------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

# Other RQ3 outcomes: auxiliary candidates (not attritioned), EXCEPT the Y12 ones.
# User decision 2026-12-01: NO Year 12 variables are used as auxiliaries, to simulate
# losing all data from the Y12 time point (Y12 MFQ and SDQ externalising excluded;
# rq6z_vars has no Y12 variables). TEDS Y12 variables start with "l".
other_outcomes_all = setdiff(rq6y_all, c("lcg1", "lcg2"))
other_outcomes_all = other_outcomes_all[!str_starts(other_outcomes_all, "l")]  # leaves GCSE (twin + co-twin)

aux_candidates = c(other_outcomes_all, rq6z_vars)

testthat::test_that("No PGS other than EA4 and no Y12 variables in the imputation data", {
  testthat::expect_length(intersect(aux_candidates, rq6z_pgs_vars), 0)
  testthat::expect_true(all(aux_candidates %in% colnames(df_wide)))
  testthat::expect_false(any(str_starts(aux_candidates, "l")))                  # no Year 12 auxiliaries
  testthat::expect_equal(other_outcomes_all, c("pcexgcsecoregrdm1", "pcexgcsecoregrdm2"))
})

attritioned_wide = df_wide %>%
  select(all_of(id_vars), all_of(aux_candidates)) %>%
  bind_cols(attritioned_wide_focal %>% select(all_of(focal_vars_all))) %>%
  select(all_of(id_vars), all_of(focal_vars_all), all_of(aux_candidates))

testthat::test_that("Imputation data aligned with the setup data", {
  testthat::expect_equal(attritioned_wide$randomfamid, attritioned_wide_focal$randomfamid)
  testthat::expect_equal(attritioned_wide$lcg1, attritioned_wide_focal$lcg1)
})

## MZ groups: fill a twin's missing EA4 PGS from the co-twin (one shared genotype) ----

is_mz = str_detect(as.character(attritioned_wide$sexzyg), "^MZ")

testthat::test_that("MZ co-twin PGS are copies in the original data", {
  o  = original_wide_focal[is_mz, ]
  ok = !is.na(o$pgs_ea1) & !is.na(o$pgs_ea2)
  testthat::expect_equal(as.numeric(o$pgs_ea1[ok]), as.numeric(o$pgs_ea2[ok]))
  testthat::expect_identical(is.na(o$pgs_ea1), is.na(o$pgs_ea2))
})

n_mz_filled = sum(is_mz & is.na(attritioned_wide$pgs_ea1) & !is.na(attritioned_wide$pgs_ea2))
attritioned_wide$pgs_ea1[is_mz] = coalesce(attritioned_wide$pgs_ea1[is_mz], attritioned_wide$pgs_ea2[is_mz])
cat("MZ families where the twin's attritioned PGS was filled from the co-twin:", n_mz_filled, "\n")

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Methods and predictor matrices -----------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

exclude_vars = c("sexzyg", "twin", "random", "randomfamid", "x3zygos")

miceinit = mice(attritioned_wide, method = "pmm", m = 1, maxit = 0)              # pooled data as template (avoids group-specific collinearity flags)
meth     = miceinit$method
pred     = miceinit$predictorMatrix

pred[exclude_vars, ] = 0
pred[, exclude_vars] = 0

model_vars = setdiff(colnames(pred), exclude_vars)

## Auxiliary variable selection (quickpred, as 15_) -------------------------------

qp = quickpred(
  attritioned_wide,
  mincor  = aux_mincor,
  minpuc  = aux_minpuc,
  include = focal_vars_all,                                                     # lcg and pgs_ea (twin + co-twin) always predict every variable, incl. each other
  exclude = exclude_vars
)
qp = qp[colnames(pred), colnames(pred)]

selected = setdiff(colnames(qp)[colSums(qp[focal_vars_all, , drop = FALSE]) > 0], focal_vars_all)
cotwin   = c(sub("1$", "2", selected[str_detect(selected, "1$")]), sub("2$", "1", selected[str_detect(selected, "2$")]))
selected = union(selected, intersect(cotwin, model_vars))                       # keep twin and co-twin versions together
dropped  = setdiff(model_vars, c(focal_vars_all, selected))

qp[c(exclude_vars, dropped), ] = 0
qp[, c(exclude_vars, dropped)] = 0
diag(qp) = 0

meth[dropped] = ""

cat("\n", length(selected), " of ", length(setdiff(model_vars, focal_vars_all)), " auxiliary variables selected; predictors per focal variable: ",
    paste(focal_vars_all, rowSums(qp[focal_vars_all, , drop = FALSE]), sep = " = ", collapse = ", "), "\n", sep = "")
print(selected)

## Per sex-zygosity group --------------------------------------------------------

df_impute_list = split(attritioned_wide, attritioned_wide$sexzyg, drop = TRUE)
groups         = names(df_impute_list)
mz_groups      = groups[str_detect(groups, "^MZ")]

meth_list = setNames(rep(list(meth), length(groups)), groups)
pred_list = setNames(rep(list(qp),   length(groups)), groups)

for (g in mz_groups) {
  meth_list[[g]]["pgs_ea2"]   = ""
  pred_list[[g]]["pgs_ea2", ] = 0
  pred_list[[g]][, "pgs_ea2"] = 0
}

testthat::test_that("Imputation models set up correctly", {
  testthat::expect_length(groups, 5)
  testthat::expect_length(mz_groups, 2)
  for (g in groups) {
    p = pred_list[[g]]
    testthat::expect_true(all(p[dropped, ] == 0))
    testthat::expect_true(all(p[, dropped] == 0))
    testthat::expect_true(all(meth_list[[g]][dropped] == ""))
    testthat::expect_true(all(p[, exclude_vars] == 0))
    testthat::expect_true(all(diag(p) == 0))
    testthat::expect_true(all(meth_list[[g]][c("lcg1", "lcg2", "pgs_ea1")] == "pmm"))
    focal_g = if (g %in% mz_groups) c("lcg1", "lcg2", "pgs_ea1") else focal_vars_all
    for (y in focal_g) testthat::expect_true(all(p[y, setdiff(focal_g, y)] == 1))   # focal variables predict each other
    if (g %in% mz_groups) {
      testthat::expect_true(all(p[, "pgs_ea2"] == 0))
      testthat::expect_equal(meth_list[[g]][["pgs_ea2"]], "")
    } else {
      testthat::expect_equal(meth_list[[g]][["pgs_ea2"]], "pmm")
    }
    testthat::expect_length(intersect(colnames(df_impute_list[[g]]), rq6z_pgs_vars[!rq6z_pgs_vars %in% c("pgs_ea1", "pgs_ea2")]), 0)
  }
})

aux_selection = list(
  selected         = selected,
  dropped          = dropped,
  candidates       = setdiff(model_vars, focal_vars_all),
  predictor_matrix = qp,
  n_predictors     = rowSums(qp[focal_vars_all, , drop = FALSE]),
  n_mz_filled      = n_mz_filled,
  mincor           = aux_mincor,
  minpuc           = aux_minpuc
)
saveRDS(aux_selection, results_file("18_2_aux_selection"))

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Task list --------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# One task = one imputation of one sex-zygosity group. The cluster runs one
# imputation (all 5 groups) per array task.

tasks = expand.grid(
  group            = groups,
  imputation       = 1:number_imputations,
  stringsAsFactors = FALSE
) %>%
  mutate(seed = 1000 * imputation + match(group, groups))                       # one seed per task

saveRDS(
  list(
    df_impute_list     = df_impute_list,
    meth_list          = meth_list,
    pred_list          = pred_list,
    tasks              = tasks,
    number_imputations = number_imputations,
    number_iterations  = number_iterations,
    created            = Sys.time()
  ),
  results_file("18_2_cluster_input")
)

# Input for 18_4_imputation_combine.R (stays local)
saveRDS(
  list(
    original_wide_focal    = original_wide_focal,
    attritioned_wide_focal = attritioned_wide_focal,                            # before the MZ PGS fill
    attritioned_wide       = attritioned_wide,                                  # imputation input (after the MZ PGS fill)
    focal_prefix           = focal_prefix,
    focal_vars_all         = focal_vars_all,
    meth_list              = meth_list,
    aux_selection          = aux_selection,
    tasks                  = tasks,
    number_imputations     = number_imputations,
    number_iterations      = number_iterations
  ),
  results_file("18_2_combine_input")
)

cat("\nSaved", results_file("18_2_cluster_input"), "and", results_file("18_2_combine_input"),
    "\nNow copy", results_file("18_2_cluster_input"), "to CREATE and run 18_3_imputation_cluster_slurm (see its header).\n")
