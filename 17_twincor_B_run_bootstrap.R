# Twin correlations: original vs attritioned samples - clustered bootstrap
#
# Response to Reviewer 1 (R1-S2). Not pre-registered.
#
# For each variable, zygosity group and attrition time point, estimates the bias in the
# twin correlation (attritioned r - original r) with a clustered (family) bootstrap.
# Follows .boot_compare_df() in 0_functions.R: each resample draws ONE set of families
# (with replacement, not stratified) and computes BOTH the original and the attritioned
# correlation on it, so the overlap between the two samples is kept. Bootstrap draws are
# summarised with .mean_qi_pd() (bootstrap mean, 95% percentile interval, p from the
# probability of direction), as for all other bootstrap results.
#
# Samples / variables / time points match 17_twincor_A_descriptives.qmd:
#   - Y2 (toddlerhood): 9 twin-level RQ2 variables (maternal education excluded),
#     RQ2 sample, attritioned on all 9 participation time points.
#   - Adolescent: 4 RQ3 variables, RQ3 sample, attritioned on Y18, Y21, Y26 q'aire,
#     Y26 web tests and genotyped.
# Attritioning is at the twin level: a pair contributes to an attritioned correlation only
# if both twins took part. Opposite-sex DZ pairs are excluded. Groupings: combined sex
# (MZ, DZ same sex) and by sex (MZ male, DZ male, MZ female, DZ female).
#
# Run in the terminal (plan(multicore) does not work in RStudio), e.g.:
#   docker run --rm -v /home/giaco:/home/rstudio \
#     -w /home/rstudio/Dropbox/Work/projects/12_teds_selectionbias \
#     bignardig/tidyverse451:v8 Rscript 17_twincor_B_run_bootstrap.R
#
# Docker container: bignardig/tidyverse451:v8

# Load data --------------------------------------------------------------------

source("0_load_data.R")

library(future.apply)

# Arguments --------------------------------------------------------------------

B         = 10000   # number of bootstrap resamples (matches the other analyses)
n_workers = 15
n_chunks  = n_workers * 4

out_file_summary = file.path("results", "17_twincor_B_bootstrap_summary.Rds")
out_file_draws   = file.path("results", "17_twincor_B_bootstrap_draws.Rds")

## Quick test mode: TWINCOR_TEST_B=60 Rscript 17_twincor_B_run_bootstrap.R (writes *_TEST files)
if (nzchar(Sys.getenv("TWINCOR_TEST_B"))) {
  B                = as.integer(Sys.getenv("TWINCOR_TEST_B"))
  out_file_summary = sub("\\.Rds$", "_TEST.Rds", out_file_summary)
  out_file_draws   = sub("\\.Rds$", "_TEST.Rds", out_file_draws)
}

# Samples ----------------------------------------------------------------------

add_groups = function(data) {
  data %>%
    dplyr::filter(x3zygos %in% c("MZ", "DZ same sex")) %>%
    dplyr::mutate(
      zyg_group = factor(as.character(x3zygos), levels = c("MZ", "DZ same sex")),
      sexzyg    = factor(as.character(sexzyg),  levels = c("MZ male", "DZ male", "MZ female", "DZ female"))
    )
}

## Toddlerhood (Y2): same exclusions as RQ2
df_y2 = df %>%
  dplyr::filter(!(randomfamid %in% exclude_fams_onesib)) %>%
  add_groups()

## Adolescent: same exclusions as RQ3
df_ad = df %>%
  dplyr::filter(!(randomfamid %in% exclude_fams_rq1x)) %>%
  dplyr::filter(!(randomfamid %in% exclude_fams_onesib)) %>%
  dplyr::filter(!(randomfamid %in% exclude_fams_rq6y)) %>%
  add_groups()

analyses = list(
  "Y2" = list(
    data       = df_y2,
    vars       = setdiff(rq2y, "amohqualn1"),
    timepoints = rq1y_twin1
  ),
  "Adolescent" = list(
    data       = df_ad,
    vars       = rq6y,
    timepoints = c("rcqdata1", "u1cdata1", "zmhdata1", "zcdata1", "hasgeno1")
  )
)

groupings = c("Combined sex" = "zyg_group", "By sex" = "sexzyg")

# Functions --------------------------------------------------------------------

#' Reshape long (one row per twin) data to one row per family.
#'
#' Scores come from each twin's OWN variable ("1" suffix), so twin-level attritioning of
#' either twin is respected. Participation is TRUE if the twin took part at that time point
#' (participation variables are coded 0 = not present, after replace_na in 0_load_data.R).
make_pairs = function(data, vars, timepoints) {

  stopifnot(all(table(data$randomfamid) == 2), setequal(unique(data$twin), c(1, 2)))

  data %>%
    dplyr::select(randomfamid, twin, zyg_group, sexzyg, all_of(vars), all_of(timepoints)) %>%
    dplyr::mutate(
      # Only twins coded 1 are kept in the attritioned sample. NA participation (only
      # hasgeno1/2: non-White or missing ethnicity, 0_load_data.R) counts as NOT kept, so
      # these twins are removed from the "Genotyped" attritioned sample but remain in the
      # original sample.
      across(all_of(timepoints), ~ as.numeric(.x) %in% 1),
      across(all_of(vars), as.numeric),
      twin = paste0("t", twin)
    ) %>%
    tidyr::pivot_wider(
      id_cols     = c(randomfamid, zyg_group, sexzyg),
      names_from  = twin,
      values_from = c(all_of(vars), all_of(timepoints)),
      names_sep   = "__"
    )
}

#' Table of every estimated quantity (one row per grouping x group x variable x time point)
make_key = function(vars, timepoints) {
  lapply(names(groupings), function(g) {
    expand.grid(
      sample   = timepoints,
      variable = vars,
      group    = levels(analyses[[1]]$data[[groupings[[g]]]]),
      stringsAsFactors = FALSE
    ) %>%
      dplyr::mutate(grouping = g)
  }) %>%
    bind_rows() %>%
    dplyr::select(grouping, group, variable, sample)
}

fast_cor = function(x1, x2, keep) {
  if (sum(keep) < 4) return(NA_real_)
  suppressWarnings(stats::cor(x1[keep], x2[keep]))
}

#' Original and attritioned twin correlations for every row of `key`
#'
#' @param w wide (one row per family) data, possibly a bootstrap resample
#' @return list with numeric vectors r_orig, r_attr, n_orig, n_attr (aligned with key)
twin_cor_stats = function(w, key, vars, timepoints) {

  r_orig = r_attr = n_orig = n_attr = rep(NA_real_, nrow(key))

  for (g in names(groupings)) {
    gv = w[[groupings[[g]]]]
    for (lev in unique(key$group[key$grouping == g])) {
      idx = which(gv == lev)
      for (v in vars) {
        x1 = w[[paste0(v, "__t1")]][idx]
        x2 = w[[paste0(v, "__t2")]][idx]
        cc = !is.na(x1) & !is.na(x2)
        r0 = fast_cor(x1, x2, cc)
        for (tp in timepoints) {
          keep = cc & w[[paste0(tp, "__t1")]][idx] & w[[paste0(tp, "__t2")]][idx]
          row  = which(key$grouping == g & key$group == lev & key$variable == v & key$sample == tp)
          r_orig[row] = r0
          n_orig[row] = sum(cc)
          r_attr[row] = fast_cor(x1, x2, keep)
          n_attr[row] = sum(keep)
        }
      }
    }
  }

  list(r_orig = r_orig, r_attr = r_attr, n_orig = n_orig, n_attr = n_attr)
}

#' Run B clustered bootstrap resamples (families drawn with replacement)
#' @return matrices (B x nrow(key)) of r_orig and r_attr
boot_twin_cor = function(w, key, vars, timepoints, B) {

  r_orig = r_attr = matrix(NA_real_, nrow = B, ncol = nrow(key))

  for (b in seq_len(B)) {
    boot_rows = sample.int(nrow(w), nrow(w), replace = TRUE)   # one row = one family
    s = twin_cor_stats(w[boot_rows, ], key, vars, timepoints)
    r_orig[b, ] = s$r_orig
    r_attr[b, ] = s$r_attr
  }

  list(r_orig = r_orig, r_attr = r_attr)
}

# Run --------------------------------------------------------------------------

plan(multicore, workers = n_workers)

summary_list = list()
draws_list   = list()

for (a in names(analyses)) {

  cat("\n=== ", a, " ===\n")

  vars       = analyses[[a]]$vars
  timepoints = analyses[[a]]$timepoints

  w   = make_pairs(analyses[[a]]$data, vars, timepoints)
  key = make_key(vars, timepoints)

  cat("Families:", nrow(w), "| quantities per resample:", nrow(key), "\n")

  ## Observed (full-sample) estimates and pair counts
  obs = twin_cor_stats(w, key, vars, timepoints)

  ## Bootstrap, in chunks across workers
  chunk_sizes = table(cut(seq_len(B), n_chunks, labels = FALSE))

  ta = Sys.time()

  boot_chunks = future_lapply(
    as.integer(chunk_sizes),
    function(B_chunk) boot_twin_cor(w, key, vars, timepoints, B_chunk),
    future.seed = 1
  )

  print(Sys.time() - ta)

  r_orig_draws = do.call(rbind, lapply(boot_chunks, `[[`, "r_orig"))
  r_attr_draws = do.call(rbind, lapply(boot_chunks, `[[`, "r_attr"))
  diff_draws   = r_attr_draws - r_orig_draws

  stopifnot(nrow(diff_draws) == B)

  ## Summarise each column with .mean_qi_pd (bootstrap mean, 95% percentile interval, pd-based p)
  summarise_draws = function(m, prefix) {
    lapply(seq_len(ncol(m)), function(j) .mean_qi_pd(m[, j])) %>%
      bind_rows() %>%
      dplyr::select(y, ymin, ymax, pval, n) %>%
      rename_with(~ paste0(prefix, "_", c("est", "ci_low", "ci_high", "pval", "n_boot")))
  }

  summary_list[[a]] = bind_cols(
    key,
    tibble::tibble(
      r_orig_obs = obs$r_orig,
      r_attr_obs = obs$r_attr,
      diff_obs   = obs$r_attr - obs$r_orig,
      n_orig     = obs$n_orig,
      n_attr     = obs$n_attr
    ),
    summarise_draws(diff_draws,   "diff"),
    summarise_draws(r_orig_draws, "r_orig"),
    summarise_draws(r_attr_draws, "r_attr")
  ) %>%
    dplyr::mutate(variable_set = a, .before = 1)

  draws_list[[a]] = list(key = key, diff = diff_draws)
}

plan(sequential)

bootstrap_summary = bind_rows(summary_list)

saveRDS(bootstrap_summary, out_file_summary)
saveRDS(draws_list,        out_file_draws)

cat("\nSaved:", out_file_summary, "and", out_file_draws, "\n")
