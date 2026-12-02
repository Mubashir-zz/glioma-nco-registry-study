# =============================================================================
# 03_primary_analysis.R — prevalence, paired NCO vs HRQoL, primary Firth model.
# Runs for the PRIMARY specification in 00_config.R (all four searches; phase II, II/III, III, IV and not applicable)
# and, with the same code, for
#   - "search12": the primary specification restricted to searches 1 and 2;
#   - "oct21": the primary specification restricted to search 1 (21 October 2026; phase II-III only);
#   - "phase23": the primary specification restricted to phase II, II/III and III trials from all searches;
#   - "origterms": the primary specification restricted to the two-term search;
#   - "broad": every record of all searches (any intent, any age, EU/ISRCTN records), any cognitive outcome,
#     any quality-of-life outcome, alternative model;
#   - "submitted": the same broad specification on the two-term search (287 records), kept to reconcile the
#     dataset in data/raw/analysis_v1 with this pipeline.
# =============================================================================
source(here::here("R", "utils.R"))
set.seed(CONFIG$seed)
d_all <- load_trials()

run_spec <- function(cohort, ncodef, tag, scope, model, hqdef, search = CONFIG$primary_search) {
  d <- select_cohort(d_all, cohort, scope, hqdef, search)
  y <- d[[nco_var(ncodef)]]
  n <- nrow(d)
  rec(paste0(tag, "_N"), n)
  rec(paste0(tag, "_year_min"), min(d$Year)); rec(paste0(tag, "_year_max"), max(d$Year)); rec(paste0(tag, "_year_median"), median(d$Year))
  # Prevalence
  w <- wilson(sum(y), n)
  rec(paste0(tag, "_nco_n"), sum(y)); rec(paste0(tag, "_nco_pct"), 100 * w[["est"]], 1)
  rec(paste0(tag, "_nco_lo"), 100 * w[["lo"]], 1); rec(paste0(tag, "_nco_hi"), 100 * w[["hi"]], 1)
  des <- d$NCO_Designation[y == 1]
  for (lv in c("Primary", "Secondary", "Exploratory")) rec(paste0(tag, "_nco_", tolower(lv)), sum(des == lv))
  hq <- d[!is.na(d$HRQoL), ]
  wh <- wilson(sum(hq$HRQoL), nrow(hq))
  rec(paste0(tag, "_hrqol_N"), nrow(hq)); rec(paste0(tag, "_hrqol_n"), sum(hq$HRQoL))
  rec(paste0(tag, "_hrqol_pct"), 100 * wh[["est"]], 1); rec(paste0(tag, "_hrqol_lo"), 100 * wh[["lo"]], 1); rec(paste0(tag, "_hrqol_hi"), 100 * wh[["hi"]], 1)
  # Paired comparison (HRQoL-classifiable trials)
  yn <- hq[[nco_var(ncodef)]]
  pr <- newcombe_paired(x = yn, y = hq$HRQoL)
  rec(paste0(tag, "_pair_neither"), pr[["neither"]]); rec(paste0(tag, "_pair_hrqol_only"), pr[["y_only"]])
  rec(paste0(tag, "_pair_nco_only"), pr[["x_only"]]);  rec(paste0(tag, "_pair_both"), pr[["both"]])
  rec(paste0(tag, "_pair_diff"), 100 * pr[["diff"]], 1); rec(paste0(tag, "_pair_lo"), 100 * pr[["lo"]], 1); rec(paste0(tag, "_pair_hi"), 100 * pr[["hi"]], 1)
  mc <- mcnemar.test(table(factor(yn, 0:1), factor(hq$HRQoL, 0:1)), correct = FALSE)
  rec(paste0(tag, "_mcnemar_p"), mc$p.value, note = "uncorrected McNemar")
  rec(paste0(tag, "_exact_mcnemar_p"), binom.test(pr[["x_only"]], pr[["x_only"]] + pr[["y_only"]], 0.5)$p.value)
  # Primary Firth model
  dd <- d; dd$y <- y
  m <- logistf(update(model_formula(model, dd), y ~ .), data = dd)
  ft <- firth_table(m)
  for (i in seq_len(nrow(ft))) {
    k <- paste0(tag, "_or_", gsub("[^A-Za-z0-9]+", "_", ft$term[i]))
    rec(paste0(k, "_OR"), ft$OR[i], 2); rec(paste0(k, "_lo"), ft$lo[i], 2); rec(paste0(k, "_hi"), ft$hi[i], 2); rec(paste0(k, "_p"), ft$p[i], 3)
  }
  lr <- firth_lr_test(m)
  rec(paste0(tag, "_model_lr_chisq"), lr[["chisq"]], 2); rec(paste0(tag, "_model_lr_df"), lr[["df"]]); rec(paste0(tag, "_model_lr_p"), lr[["p"]], 3)
  rec(paste0(tag, "_model_events"), sum(y))
  write.csv(ft, p_out(paste0("firth_primary_", tag, ".csv")), row.names = FALSE)
  # Crude sponsor-specific counts
  for (s in levels(d$Sponsor_Class)) {
    k <- paste0(tag, "_sponsor_", gsub("[^A-Za-z]+", "_", s))
    rec(paste0(k, "_n"), sum(y[d$Sponsor_Class == s])); rec(paste0(k, "_N"), sum(d$Sponsor_Class == s))
  }
  invisible(m)
}

run_spec(CONFIG$primary_cohort, CONFIG$primary_nco, "primary", CONFIG$registry_scope, CONFIG$primary_model, CONFIG$primary_hrqol)
run_spec(CONFIG$primary_cohort, CONFIG$primary_nco, "search12", CONFIG$registry_scope, CONFIG$primary_model, CONFIG$primary_hrqol, search = "search12")
run_spec(CONFIG$primary_cohort, CONFIG$primary_nco, "oct21", CONFIG$registry_scope, CONFIG$primary_model, CONFIG$primary_hrqol, search = "oct21")
run_spec(CONFIG$primary_cohort, CONFIG$primary_nco, "phase23", CONFIG$registry_scope, CONFIG$primary_model, CONFIG$primary_hrqol, search = "phase23")
run_spec(CONFIG$primary_cohort, CONFIG$primary_nco, "origterms", CONFIG$registry_scope, CONFIG$primary_model, CONFIG$primary_hrqol, search = "original")
run_spec("all", "any", "broad", "all", "full", "coded", search = "full")
run_spec("all", "any", "submitted", "all", "full", "coded", search = "original")
pc <- select_cohort(d_all)
rec("expanded_eligible_n", sum(d_all$Search_terms == "expanded only"))                       # eligible records retrieved only by the additional terms
rec("expanded_nco_n", sum(pc[[nco_var()]][pc$Search_terms == "expanded only"]))
rec("supplementary_eligible_n", sum(pc$Search_terms == "supplementary"))                   # eligible records from the 15 November search
rec("supplementary_nco_n", sum(pc[[nco_var()]][pc$Search_terms == "supplementary"]))
rec("supplementary_phaseNA_n", sum(pc$Search_terms == "supplementary" & pc$Phase == "NOT_APPLICABLE"))
s34 <- pc$Search_terms %in% c("allocation missing", "phase 4")                             # eligible records from searches 3 and 4
rec("search34_eligible_n", sum(s34)); rec("search34_nco_n", sum(pc[[nco_var()]][s34]))
rec("search3_eligible_n", sum(pc$Search_terms == "allocation missing")); rec("search4_eligible_n", sum(pc$Search_terms == "phase 4"))
rec("primary_phase4_n", sum(pc$Phase == "PHASE4")); rec("primary_phase4_nco_n", sum(pc[[nco_var()]][pc$Phase == "PHASE4"]))
rec("primary_phaseNA_n", sum(pc$Phase == "NOT_APPLICABLE"))
rec("primary_phaseNA_nco_n", sum(pc[[nco_var()]][pc$Phase == "NOT_APPLICABLE"]))
rec("primary_hrqol_coded_n", sum(select_cohort(d_all, hrqol = "coded")$HRQoL, na.rm = TRUE))   # any quality-of-life outcome, named or not, primary cohort
save_numbers(p_out("numbers_03_primary.csv"))
cat("03_primary_analysis.R: OK —", COHORT_LABEL[CONFIG$primary_cohort], "/", NCO_LABEL[CONFIG$primary_nco], "/", CONFIG$registry_scope, "/", CONFIG$primary_model, "model\n")
