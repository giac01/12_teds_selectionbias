# Run using docker container: bignardig/tidyverse451:v8 (on the KCL CREATE HPC:
# the same image as a Singularity file, tidyverse451_v8.sif)
# Created 11-11-2026 (see PGS_ANALYSIS_NOTES.txt)

# VARIANT of 8_rq6_1a_imputation_prepare.R with FEWER AUXILIARY VARIABLES, chosen
# by data-driven selection (mice::quickpred). Everything else (attritioning,
# sex-zygosity groups, MZ co-twin PGS, seeds) is identical to 8_rq6_1a. Outputs are
# tagged "_aux_quickpred", so the main imputation files are never overwritten.
#
# Selection, separately at each attrition time point, on the attritioned data
# pooled over the sex-zygosity groups (never the original data, which is the
# benchmark): a variable predicts a given variable if |r| > IMPUTATION_AUX_MINCOR
# with that variable or with its missingness indicator, and it is observed for
# >= IMPUTATION_AUX_MINPUC of the cases where that variable is missing. All
# outcomes (twin and co-twin) predict each other regardless. Auxiliary variables
# (including PGS) not selected for any outcome are dropped (not imputed, not used);
# twin and co-twin versions of a variable are kept together.
#
# Steps (as for the main imputation, with IMPUTATION_TAG=_aux_quickpred):
#   1. 15_quickpred_1_imputation_prepare.R (this script, local), saves
#        results/8_1_cluster_input_aux_quickpred.Rds  (copied to the cluster)
#        results/8_1_combine_input_aux_quickpred.Rds  (stays local)
#        results/8_1_aux_selection_aux_quickpred.Rds  (selected variables, predictor matrices)
#        results/8_1_tasks_aux_quickpred.Rds, results/8_1_imputation_variables_aux_quickpred.Rds
#   2. 15_quickpred_2_imputation_cluster_slurm on CREATE (runs 8_rq6_1b_imputation_cluster_task.R)
#   3. 15_quickpred_3_imputation_combine.R (local) -> results/8_1_imputed_mice_aux_quickpred.Rds
#   4. 15_quickpred_4_run_bootstrapping.R (local) -> results/8_rq6_boot_compare_results_aux_quickpred.Rds
#   5. 16_method_comparison.qmd compares the imputation variants with the unadjusted and weighted estimates
#
#   docker run --rm -v /home/giaco:/home/rstudio -w /home/rstudio/Dropbox/Work/projects/12_teds_selectionbias \
#     -u 1000:1000 bignardig/tidyverse451:v8 Rscript 15_quickpred_1_imputation_prepare.R
#
# Optional settings:
#   IMPUTATION_N          number of imputations              (default 250)
#   IMPUTATION_ITER       number of MICE iterations           (default 75)
#   IMPUTATION_AUX_MINCOR quickpred minimum correlation       (default 0.2)
#   IMPUTATION_AUX_MINPUC quickpred minimum usable cases      (default 0.25)
#   IMPUTATION_TAG        suffix added to all output files     (default "_aux_quickpred"; use e.g.
#                         "_aux_quickpred_TEST" for tests; give the same tag to steps 2-4)

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Load data --------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

rm(list=ls())

source("0_load_data_with_pgs.R")                                                # 0_load_data.R + PGS (rq6z_pgs_vars). NB: clears the environment, so settings come after it

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Settings ---------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

number_imputations = as.integer(Sys.getenv("IMPUTATION_N",    unset = "250"))   # original run: 250 imputations x 75 iterations took 1.384 days (16 cores, without PGS)
number_iterations  = as.integer(Sys.getenv("IMPUTATION_ITER", unset = "75"))
imputation_aux     = "quickpred"
aux_mincor         = as.numeric(Sys.getenv("IMPUTATION_AUX_MINCOR", unset = "0.2"))
aux_minpuc         = as.numeric(Sys.getenv("IMPUTATION_AUX_MINPUC", unset = "0.25"))
output_tag         = Sys.getenv("IMPUTATION_TAG",  unset = "_aux_quickpred")

results_file = function(name) file.path("results", paste0(name, output_tag, ".Rds"))

cat("Imputations:", number_imputations, "| iterations:", number_iterations, "| auxiliary set:", imputation_aux, "| tag:", output_tag, "\n")

range_participation_outcomes = 6:9

rq1y_twin                         = rq1y_twin[range_participation_outcomes]
rq1y_twin1                        = rq1y_twin1[range_participation_outcomes]
rq1y_twin2                        = rq1y_twin2[range_participation_outcomes]
rq1y_twin_labels                  = rq1y_twin_labels[range_participation_outcomes]
rq1y_twin_labels_clean            = rq1y_twin_labels_clean[range_participation_outcomes]
rq1y_twin_labels_clean_extrashort = rq1y_twin_labels_clean_extrashort[range_participation_outcomes]

cbind.data.frame(rq1y_twin1, rq1y_twin_labels)

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Participant Exclusions -------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

a = nrow(df)

df = df %>%
  filter(!(randomfamid %in% exclude_fams_rq1x)) %>%
  filter(!(randomfamid %in% exclude_fams_onesib)) %>%
  filter(!(randomfamid %in% exclude_fams_rq6y)) %>% # note that participants with missing data on all focal variables are NOT informative to the analyses. The aim of the analyses is to attrition -> correct for attritioning -> test if corrected estimates resample pre-attritioned estimates. Those without data pre-attritioning are not part of the focal analyses! %>%
  filter(random == 1)

cat("Excluded", a-nrow(df), "participants ")

rm(a)

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Attrition Data ---------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

# In section, unlike the others, we attrition in the wide data format.

original_datasets    = list()
attritioned_datasets = list()

for (i in seq_along(rq1y_twin1)){

  filter_twin1 = as.numeric(df[[rq1y_twin1[i]]]) == 0   # (1/F = present, 0/T = NOT present)
  filter_twin2 = as.numeric(df[[rq1y_twin2[i]]]) == 0   # (1/F = present, 0/T = NOT present)

  original_datasets[[i]] = attritioned_datasets[[i]] = df %>%                   # this is kind of redundant as each element of the list is identical to each other and to original_dataset
    select("randomfamid", "twin", "random", "x3zygos","sexzyg", starts_with(rq6y_prefix), all_of(rq6z_vars), all_of(rq6z_pgs_vars))

  attritioned_datasets[[i]][which(filter_twin1),paste0(rq6y_prefix,"1")] = NA # massive bug here earlier, only attritioned twin 1 - not good!
  attritioned_datasets[[i]][which(filter_twin2),paste0(rq6y_prefix,"2")] = NA # massive bug here earlier, only attritioned twin 1 - not good!

}

names(original_datasets)    = rq1y_twin
names(attritioned_datasets) = rq1y_twin

original_dataset = df %>%
    select("randomfamid", "twin", "random","x3zygos", "sexzyg", starts_with(rq6y_prefix), all_of(rq6z_vars), all_of(rq6z_pgs_vars))


# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Impute ---------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||


## list of variables used ------------------------------------------------------

rq6_imputation_vars = c(
  rq6y,         # Primary outcomes
  rq6z_vars,    # Auxiliary variables
  rq6z_pgs_vars # Polygenic scores
)

cbind(
  rq6_imputation_vars,
  var_to_label(rq6_imputation_vars),
  sapply(rq6_imputation_vars, function(x) length(which(!is.na(df[x]))))
) %>%
  knitr::kable()

df_impute_list = attritioned_datasets
df_impute_list = lapply(df_impute_list, function(x) split(x, x$sexzyg))

### Note on df_impute_list  ----------------------------------------------------

# The structure of df_impute_list is a nested list, with the first level having time ponts:

# names(df_impute_list)
# [1] "u1cdata" "zmhdata" "zcdata"  "hasgeno"

# And the second level of the list is sex-zygosity

# names(df_impute_list[[1]])
# [1] "MZ male"           "DZ male"           "MZ female"         "DZ female"         "DZ opposite sexes"

# To make parallised imputation easier - we will flatten this list into a single level, so we can easily run imputations across all groups.

## Flatten df_impute_list ------------------------------------------------------

df_impute_list_flat = unlist(df_impute_list, recursive = FALSE)

# length(df_impute_list_flat)
# [1] 20
# names(df_impute_list_flat)
# [1] "u1cdata.MZ male"           "u1cdata.DZ male"           "u1cdata.MZ female"         "u1cdata.DZ female"        
# [5] "u1cdata.DZ opposite sexes" "zmhdata.MZ male"           "zmhdata.DZ male"           "zmhdata.MZ female"        
# [9] "zmhdata.DZ female"         "zmhdata.DZ opposite sexes" "zcdata.MZ male"            "zcdata.DZ male"           
# [13] "zcdata.MZ female"          "zcdata.DZ female"          "zcdata.DZ opposite sexes"  "hasgeno.MZ male"          
# [17] "hasgeno.DZ male"           "hasgeno.MZ female"         "hasgeno.DZ female"         "hasgeno.DZ opposite sexes"

## Set up predictor matrix -----------------------------------------------------
df_impute = df_impute_list_flat[[1]]

if (TRUE){
  miceinit = mice(df_impute, method = "pmm", m = 1, maxit = 0)

  meth = miceinit$method
  pred = miceinit$predictorMatrix

  exclude_vars = c(
    "sexzyg",
    "twin",
    "random",
    "randomfamid",
    # "randomtwinid",
    # "rq5_exclude_pps",
    "x3zygos"
  )

  # Set all excluded variables to 0 in predictor matrix
  pred[exclude_vars, ] = 0
  pred[, exclude_vars] = 0

}

## PGS: impute and use as predictors in every group (MZ exception below) ----------

# The template above comes from the first group, which is an MZ group. There,
# mice flags every co-twin PGS (pgs_*2) as collinear with the twin's PGS and
# switches it off, which would carry over to the DZ groups too. So the PGS
# entries are reset here, and the co-twin PGS are then removed for the MZ
# groups only (next section).
model_vars = setdiff(colnames(pred), exclude_vars)

meth[rq6z_pgs_vars]             = "pmm"
pred[rq6z_pgs_vars, model_vars] = 1
pred[model_vars, rq6z_pgs_vars] = 1
diag(pred)                      = 0

## MZ twins: co-twin PGS are copies of the twin's PGS ---------------------------

# MZ co-twins share one genotype, so in the MZ groups pgs_*2 is identical
# to pgs_*1 (and missing for the same families). The co-twin PGS are therefore
# removed explicitly from the MZ imputation models: they are not imputed and
# not used as predictors. (mice would usually drop them anyway as collinear,
# but this makes it certain, and stops MZ co-twins from receiving different
# imputed PGS.) Both twins' PGS are used in the DZ groups.

mz_groups = names(df_impute_list_flat)[str_detect(names(df_impute_list_flat), "\\.MZ ")]
pgs_cotwin_vars = pgs_vars2

meth_list = setNames(rep(list(meth), length(df_impute_list_flat)), names(df_impute_list_flat))
pred_list = setNames(rep(list(pred), length(df_impute_list_flat)), names(df_impute_list_flat))

for (g in mz_groups) {
  meth_list[[g]][pgs_cotwin_vars]   = ""
  pred_list[[g]][pgs_cotwin_vars, ] = 0
  pred_list[[g]][, pgs_cotwin_vars] = 0
}

testthat::test_that("PGS set up correctly in the imputation models", {
  testthat::expect_length(mz_groups, 2 * length(rq1y_twin))                      # MZ male and MZ female at each time point
  for (g in mz_groups) {
    d = df_impute_list_flat[[g]]
    both = !is.na(d$pgs_ea1) & !is.na(d$pgs_ea2)
    testthat::expect_equal(as.numeric(d$pgs_ea1[both]), as.numeric(d$pgs_ea2[both]))   # MZ co-twin PGS are copies
    testthat::expect_identical(is.na(d$pgs_ea1), is.na(d$pgs_ea2))                       # ... and missing for the same families
    testthat::expect_true(all(meth_list[[g]][pgs_cotwin_vars] == ""))
    testthat::expect_true(all(pred_list[[g]][, pgs_cotwin_vars] == 0))
    testthat::expect_true(all(meth_list[[g]][pgs_vars1] == "pmm"))
  }
  for (g in setdiff(names(df_impute_list_flat), mz_groups)) {
    testthat::expect_true(all(meth_list[[g]][rq6z_pgs_vars] == "pmm"))
    testthat::expect_true(all(pred_list[[g]][rq6y_all[1], rq6z_pgs_vars] == 1))
  }
})

## Auxiliary variable selection (quickpred) --------------------------------------

# Starts from the full setup above and switches off auxiliary variables that
# quickpred does not select. Selection is done once per attrition time point,
# on the attritioned data pooled over the sex-zygosity groups (more stable than
# selecting within each group), so all groups at a time point use the same
# predictors. Only the attritioned data are used: the original values of the
# attritioned cases (the benchmark) never inform the selection.

aux_selection = list()

if (TRUE) {


  for (tp in rq1y_twin) {                                                       # Loop across attritioning timepoints 

    qp = quickpred(
      attritioned_datasets[[tp]],
      mincor  = aux_mincor,
      minpuc  = aux_minpuc,
      include = rq6y_all,                                                     # the outcomes always predict each other (incl. the co-twin's outcome)
      exclude = exclude_vars
    )
    qp = qp[colnames(pred), colnames(pred)]

    # Auxiliary variables selected as predictors of at least one outcome. Keep
    # twin and co-twin versions together, so both twins have the same model.
    selected = setdiff(colnames(qp)[colSums(qp[rq6y_all, , drop = FALSE]) > 0], rq6y_all) # Auxiliary variables selected by quickpred for at least one outcome (co-twin versions added below)
    cotwin   = c(sub("1$", "2", selected[str_detect(selected, "1$")]), sub("2$", "1", selected[str_detect(selected, "2$")] )) # Cotwin versions of all selected variables (e.g., if pgs_cog2 is selected, this lists pgs_cog1; non-existent names, e.g. amosoc1, are removed on the next line)
    selected = union(selected, intersect(cotwin, model_vars))
    dropped  = setdiff(model_vars, c(rq6y_all, selected))

    qp[c(exclude_vars, dropped), ] = 0
    qp[, c(exclude_vars, dropped)] = 0
    diag(qp) = 0

    for (g in names(df_impute_list_flat)[str_starts(names(df_impute_list_flat), paste0(tp, "\\."))]) {
      pred_g = qp
      if (g %in% mz_groups) {                                                     # MZ co-twin PGS stay switched off (see above)
        pred_g[pgs_cotwin_vars, ] = 0
        pred_g[, pgs_cotwin_vars] = 0
      }
      meth_list[[g]][dropped] = ""
      pred_list[[g]]          = pred_g
    }

    aux_selection[[tp]] = list(
      selected         = selected,
      dropped          = dropped,
      predictor_matrix = qp,
      n_predictors     = rowSums(qp[rq6y_all, , drop = FALSE])                    # predictors per outcome
    )

    cat("\n", tp, ": ", length(selected), " of ", length(setdiff(model_vars, rq6y_all)), " auxiliary variables selected; predictors per outcome: ",
        paste(rowSums(qp[rq6y_all, , drop = FALSE]), collapse = ", "), "\n", sep = "")
  }

  testthat::test_that("quickpred selection set up correctly", {
    for (g in names(df_impute_list_flat)) {
      tp = sub("\\..*$", "", g)
      p  = pred_list[[g]]
      testthat::expect_true(all(p[aux_selection[[tp]]$dropped, ] == 0))                      # dropped variables are not imputed from anything ...
      testthat::expect_true(all(p[, aux_selection[[tp]]$dropped] == 0))                      # ... and predict nothing
      testthat::expect_true(all(meth_list[[g]][aux_selection[[tp]]$dropped] == ""))
      testthat::expect_true(all(p[, exclude_vars] == 0))
      testthat::expect_true(all(diag(p) == 0))
      for (y in rq6y_all) testthat::expect_true(all(p[y, setdiff(rq6y_all, y)] == 1))        # outcomes predict each other
      if (g %in% mz_groups) testthat::expect_true(all(p[, pgs_cotwin_vars] == 0))
    }
  })

  saveRDS(aux_selection, results_file("8_1_aux_selection"))
}

df_impute %>%
  select(-any_of(exclude_vars)) %>%
  colnames() %>%
  saveRDS(results_file("8_1_imputation_variables"))

miceinit$loggedEvents

## Task list -------------------------------------------------------------------
# One task = one imputation of one sex-zygosity group at one time point. The
# order (groups vary fastest within each imputation) is relied on by 8_rq6_3.

tasks = expand.grid(
  group = names(df_impute_list_flat),
  imputation = 1:number_imputations,
  stringsAsFactors = FALSE
) %>%
  separate_wider_delim(group,
                       delim = ".",
                       names = c("timepoint", "sexzyg"),
                       cols_remove = FALSE) %>%
  mutate(seed = 1000 * imputation + match(group, names(df_impute_list_flat)))   # one seed per task (used by 8_rq6_1b_imputation_cluster_task.R), so each imputation is reproducible

saveRDS(tasks, results_file("8_1_tasks"))

# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||
# Save -------------------------------------------------------------------------
# ||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||||

## Input for the cluster jobs (copied to CREATE) --------------------------------

saveRDS(
  list(
    df_impute_list_flat = df_impute_list_flat,
    meth_list           = meth_list,
    pred_list           = pred_list,
    tasks               = tasks,
    number_imputations  = number_imputations,
    number_iterations   = number_iterations,
    created             = Sys.time()
  ),
  results_file("8_1_cluster_input")
)

## Input for 15_quickpred_3_imputation_combine.R (stays local) -------------
# The original (pre-attrition) data are needed to restore the row order and the
# outcome missingness after imputation.

saveRDS(
  list(
    original_dataset     = original_dataset,
    attritioned_datasets = attritioned_datasets,
    timepoints           = rq1y_twin,
    rq6y_all             = rq6y_all,
    pgs_vars1            = pgs_vars1,
    pgs_vars2            = pgs_vars2,
    rq6z_pgs_vars        = rq6z_pgs_vars,
    meth_list            = meth_list,                                           # which variables were imputed in each group (for the checks in step 3)
    imputation_aux       = imputation_aux,
    tasks                = tasks,
    number_imputations   = number_imputations,
    number_iterations    = number_iterations
  ),
  results_file("8_1_combine_input")
)

cat("\nSaved", results_file("8_1_cluster_input"), "and", results_file("8_1_combine_input"),
    "\nNow copy", results_file("8_1_cluster_input"), "to the cluster and run 15_quickpred_2_imputation_cluster_slurm (see its header).\n")
