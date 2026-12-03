# =============================================================================
# tests/test_results.R — locked expected values.
# Expected values were computed independently in Python from the raw and adjudication
# files, not from this pipeline (tests/verify_independent.py, with Firth's method in
# tests/firth.py: python3 tests/verify_independent.py .). If a test fails, the pipeline or the data changed: find out why
# before any number goes into the manuscript. Never edit an expected value to make a
# test pass without writing the reason in CHANGELOG.md.
# =============================================================================
library(testthat)
num <- do.call(rbind, lapply(list.files(here::here("output"), pattern = "^numbers_.*\\.csv$", full.names = TRUE),
                             read.csv, stringsAsFactors = FALSE))
v <- function(key) { x <- num$value[num$key == key]; if (length(x) != 1) stop("Missing or duplicated key: ", key); as.numeric(x) }
s <- function(key) { x <- num$value[num$key == key]; if (length(x) != 1) stop("Missing or duplicated key: ", key); x }
cfg_primary <- num$value[num$key == "primary_N"]
PRIMARY_N <- 345   # searches 1 to 4, CT.gov, adult/mixed-age, antitumor intent
# Every expected value below was recomputed independently in Python (tests/verify_independent.py, run with --compare:
# 494 keys, 0 mismatches on 2026-11-17) from the raw registry records, the record-history files, the adjudication files
# and the completed second-rater form, except the search-1 and search-2 record counts (locked since 2026-11-15), the
# specification-grid summary (recomputed from output/sensitivity_grid.csv) and the form-1 agreement statistics (locked
# since 2026-10-23).

test_that("documented searches reproduce the cohort", {
  expect_equal(c(v("search_identified"), v("search_phaseI_II_excluded"), v("search_screened_ctgov"), v("search_included_ctgov_recovered")), c(354, 52, 302, 277))
  expect_equal(c(v("search_full_identified"), v("search_full_phaseI_II_excluded"), v("search_full_screened"), v("search_full_additional_phaseI_II")), c(364, 52, 312, 0))
  expect_equal(c(v("supp_identified"), v("supp_already_retrieved"), v("supp_not_matched_again"), v("supp_new"), v("supp_phaseI_II"), v("supp_screened")), c(566, 363, 1, 203, 6, 197))
  expect_equal(c(v("s3_identified"), v("s3_already_retrieved"), v("s3_phaseI_II"), v("s3_screened")), c(102, 0, 23, 79))
  expect_equal(c(v("s4_identified"), v("s4_already_retrieved"), v("s4_phaseI_II"), v("s4_screened")), c(7, 0, 0, 7))
  expect_equal(c(v("total_identified"), v("total_phaseI_II"), v("total_screened")), c(676, 81, 595))   # 567 + 102 + 7; 58 + 23; 509 + 79 + 7
})

test_that("flow diagram reconciles with the cohort", {
  skip_if(is.na(cfg_primary) || cfg_primary != PRIMARY_N, "primary specification changed")
  expect_equal(c(v("flow_excluded_total"), v("flow_excluded_nonantitumor"), v("flow_excluded_population"), v("flow_excluded_pediatric"), v("flow_excluded_not_randomized")),
               c(250, 98, 37, 41, 74))   # 595 - 250 = 345
  expect_equal(c(v("flow_supp_excluded_nonantitumor"), v("flow_supp_excluded_population"), v("flow_supp_excluded_pediatric")),
               c(68, 30, 33))   # population 29 -> 30: NCT06831461 excluded
  expect_equal(c(v("flow_s34_excluded_nonantitumor"), v("flow_s34_excluded_population"), v("flow_s34_excluded_pediatric")),
               c(3, 0, 2))
  expect_equal(c(v("supplementary_eligible_n"), v("supplementary_nco_n"), v("primary_phaseNA_n"), v("primary_phaseNA_nco_n")),
               c(66, 10, 50, 8))
  expect_equal(c(v("search34_eligible_n"), v("search34_nco_n"), v("primary_phase4_n"), v("primary_phase4_nco_n")),
               c(7, 1, 4, 1))
})

test_that("broad specification on the two-term search reproduces the coded dataset (287 records, any NCO)", {
  expect_equal(c(v("submitted_N"), v("submitted_nco_n")), c(287, 39))
  expect_equal(round(c(v("submitted_nco_pct"), v("submitted_nco_lo"), v("submitted_nco_hi")), 1), c(13.6, 10.1, 18.0))
  expect_equal(c(v("submitted_pair_neither"), v("submitted_pair_hrqol_only"), v("submitted_pair_nco_only"), v("submitted_pair_both")), c(176, 68, 4, 35))
  expect_equal(c(v("broad_N"), v("broad_nco_n")), c(369, 54))
})

test_that("primary specification (searches 1 to 4, CT.gov, adult/mixed-age antitumor trials, named instrument, reduced model)", {
  skip_if(is.na(cfg_primary) || cfg_primary != PRIMARY_N, "primary specification changed; update expectations deliberately")
  expect_equal(v("primary_nco_n"), 44)
  expect_equal(round(c(v("primary_nco_pct"), v("primary_nco_lo"), v("primary_nco_hi")), 1), c(12.8, 9.6, 16.7))
  expect_equal(c(v("primary_nco_primary"), v("primary_nco_secondary"), v("primary_nco_exploratory")), c(5, 36, 3))
  expect_equal(c(v("primary_hrqol_n"), v("primary_hrqol_N")), c(106, 345))
  expect_equal(round(c(v("primary_hrqol_pct"), v("primary_hrqol_lo"), v("primary_hrqol_hi")), 1), c(30.7, 26.1, 35.8))
  expect_equal(c(v("primary_pair_neither"), v("primary_pair_hrqol_only"), v("primary_pair_nco_only"), v("primary_pair_both")), c(232, 69, 7, 37))
  expect_equal(round(c(v("primary_pair_diff"), v("primary_pair_lo"), v("primary_pair_hi")), 1), c(18.0, 13.4, 22.6))   # Newcombe method 10
  expect_equal(v("primary_exact_mcnemar_p"), 6.418e-14, tolerance = 1e-3)
  expect_equal(c(v("primary_sponsor_Academic_Investigator_Initiated_n"), v("primary_sponsor_Academic_Investigator_Initiated_N")), c(32, 187))
  expect_equal(c(v("primary_sponsor_Government_Cooperative_Group_n"), v("primary_sponsor_Government_Cooperative_Group_N")), c(6, 54))
  expect_equal(c(v("primary_sponsor_Industry_n"), v("primary_sponsor_Industry_N")), c(6, 104))
  expect_equal(c(v("primary_year_min"), v("primary_year_max"), v("primary_year_median")), c(1990, 2027, 2017))   # 2027 = estimated start (NCT07546669)
  k <- "primary_or_Sponsor_ClassAcademic_Investigator_Initiated"
  expect_equal(c(v(paste0(k, "_OR")), v(paste0(k, "_lo")), v(paste0(k, "_hi"))), c(2.959, 1.259, 8.007), tolerance = 2e-3)
  k <- "primary_or_Sponsor_ClassGovernment_Cooperative_Group"
  expect_equal(c(v(paste0(k, "_OR")), v(paste0(k, "_lo")), v(paste0(k, "_hi"))), c(2.695, 0.815, 8.986), tolerance = 2e-3)
  expect_equal(c(v("primary_or_Phase3_OR"), v("primary_or_Newly_OR"), v("primary_or_year_c_OR")), c(1.970, 1.376, 1.080), tolerance = 2e-3)
  expect_equal(v("primary_model_lr_chisq"), 22.12, tolerance = 1e-3)
})

test_that("search sensitivity cohorts", {
  expect_equal(c(v("search12_N"), v("search12_nco_n"), v("search12_hrqol_n")), c(338, 43, 105))   # 339 less NCT06831461
  expect_equal(c(v("search12_or_Sponsor_ClassAcademic_Investigator_Initiated_OR"), v("search12_or_Sponsor_ClassGovernment_Cooperative_Group_OR")), c(3.550, 3.207), tolerance = 2e-3)
  expect_equal(c(v("oct21_N"), v("oct21_nco_n"), v("oct21_hrqol_n")), c(272, 33, 79))   # reproduces the first submission exactly
  expect_equal(c(v("oct21_or_Sponsor_ClassAcademic_Investigator_Initiated_OR"), v("oct21_or_Sponsor_ClassGovernment_Cooperative_Group_OR")), c(3.349, 3.556), tolerance = 2e-3)
  expect_equal(c(v("phase23_N"), v("phase23_nco_n"), v("phase23_hrqol_n")), c(291, 35, 83))   # now selects phase II, II/III, III (excludes phase IV)
  expect_equal(c(v("phase23_or_Sponsor_ClassAcademic_Investigator_Initiated_OR"), v("phase23_or_Sponsor_ClassGovernment_Cooperative_Group_OR")), c(3.190, 3.714), tolerance = 2e-3)
  expect_equal(c(v("origterms_N"), v("origterms_nco_n")), c(263, 31))
  expect_equal(round(c(v("origterms_nco_pct"), v("origterms_nco_lo"), v("origterms_nco_hi")), 1), c(11.8, 8.4, 16.2))
})

test_that("setting, subsets and cognition-critical comparisons (primary specification)", {
  skip_if(is.na(cfg_primary) || cfg_primary != PRIMARY_N, "primary specification changed")
  expect_equal(c(v("setting_newly_N"), v("setting_newly_nco"), v("setting_recurrent_N"), v("setting_recurrent_nco")), c(196, 31, 132, 11))
  expect_equal(c(v("setting_mixed_unclear_N"), v("setting_mixed_unclear_nco")), c(17, 2))
  expect_equal(c(v("radiation_total"), v("radiation_newly")), c(151, 124))
  expect_equal(c(v("newly_phase3_N"), v("newly_phase3_nco")), c(73, 13))
  expect_equal(c(v("reg2005_N"), v("reg2005_nco"), v("post2010_N"), v("post2010_events")), c(316, 44, 260, 41))
  expect_equal(c(v("grp_surgical_technique_N"), v("grp_surgical_technique_nco")), c(40, 6))
  expect_equal(c(v("grp_neurosurgical_any_N"), v("grp_neurosurgical_any_nco")), c(60, 8))
  expect_equal(c(v("grp_rt_comparison_N"), v("grp_rt_comparison_nco")), c(51, 16))
  expect_equal(c(v("grp_critical_union_N"), v("grp_critical_union_nco"), v("grp_other_N"), v("grp_other_nco")), c(149, 32, 196, 12))
  expect_equal(c(v("primary_formal"), v("primary_schedule_yes"), v("primary_any_nco")), c(26, 25, 50))   # any NCO (incl. domain only)
})

test_that("records without registered outcomes, withdrawn trials and the age rule", {
  skip_if(is.na(cfg_primary) || cfg_primary != PRIMARY_N, "primary specification changed")
  expect_equal(c(v("no_outcome_N"), v("withoutcomes_N"), v("withoutcomes_nco")), c(11, 334, 44))
  expect_equal(round(c(v("withoutcomes_pct"), v("withoutcomes_lo"), v("withoutcomes_hi")), 1), c(13.2, 10.0, 17.2))
  expect_equal(c(v("withoutcomes_neurosurgical_any_N"), v("withoutcomes_neurosurgical_any_nco")), c(56, 8))
  expect_equal(c(v("withoutcomes_surgical_technique_N"), v("withoutcomes_surgical_technique_nco")), c(39, 6))
  expect_equal(c(v("withoutcomes_rt_comparison_N"), v("withoutcomes_rt_comparison_nco")), c(49, 16))
  expect_equal(c(v("withdrawn_N"), v("zero_enrol_N"), v("withdrawn_or_zero_N"), v("withdrawn_or_zero_nco")), c(18, 7, 18, 1))
  expect_equal(c(v("nowd_N"), v("nowd_nco"), v("nowd_neurosurgical_any_N"), v("nowd_neurosurgical_any_nco"), v("nowd_rt_comparison_N"), v("nowd_rt_comparison_nco")),
               c(327, 43, 53, 7, 49, 15))
  expect_equal(round(c(v("nowd_pct"), v("nowd_lo"), v("nowd_hi")), 1), c(13.1, 9.9, 17.2))
  expect_equal(v("pediatric_N"), 6)
})

test_that("measurement quality (every trial with any NCO, and primary cohort)", {
  expect_equal(c(v("all_any_nco"), v("all_formal"), v("all_screening"), v("all_domain_only"), v("all_schedule_yes")), c(54, 28, 20, 6, 28))
  skip_if(is.na(cfg_primary) || cfg_primary != PRIMARY_N, "primary specification changed")
  expect_equal(c(v("primary_nco_formal"), v("primary_nco_screening"), v("primary_nco_schedule_yes"), v("primary_nco_formal_and_schedule")), c(26, 18, 24, 15))
  # strict schedule rule (no time window counts): sensitivity analysis
  expect_equal(c(v("strict_nco_schedule_yes"), v("strict_nco_formal_and_schedule"), v("strict_prereg_formal_schedule_n")), c(23, 14, 5))
})

test_that("registration history: every version up to the analysed record, all ClinicalTrials.gov trials", {
  skip_if(is.na(cfg_primary) || cfg_primary != PRIMARY_N, "primary specification changed")
  expect_equal(c(v("history_named_after_freeze_only"), v("history_false_matches")), c(1, 1))   # NCT04396860 (after the analysed record); NCT02684058 (TMT = trametinib)
  expect_equal(c(v("history_ever_named"), v("history_removed_named"), v("history_removed_named_prospective")), c(49, 5, 4))
  expect_equal(s("history_removed_ids"), "NCT00626990;NCT02209948;NCT04485949;NCT05474573;NCT05475522")
  # prospective = first version naming the instrument dated on or before the start date (any version, including later-removed instruments)
  expect_equal(c(v("prereg_any_n"), v("prereg_any_removed"), v("prereg_any_formal"), v("prereg_any_schedule")), c(31, 4, 16, 11))
  expect_equal(round(c(v("prereg_any_pct"), v("prereg_any_lo"), v("prereg_any_hi")), 1), c(9.0, 6.4, 12.5))
  expect_equal(v("prereg_formal_schedule_n"), 7)   # formal test AND assessment times, both in the first naming version, before study start
  expect_equal(round(c(v("prereg_formal_schedule_pct"), v("prereg_formal_schedule_lo"), v("prereg_formal_schedule_hi")), 1), c(2.0, 1.0, 4.1))
  expect_equal(c(v("history_checked"), v("history_first_version"), v("history_added_before_completion"), v("history_added_after_completion")), c(44, 35, 3, 6))
  expect_equal(c(v("history_prospective_n"), v("history_later_version_prospective"), v("history_retrospective_n"), v("history_uncertain_n")), c(27, 0, 16, 1))
  expect_equal(c(v("history_first_version_prospective"), v("history_first_version_retrospective")), c(27, 8))
  expect_equal(c(v("prereg_any_neurosurg"), v("prereg_formal_schedule_neurosurg"), v("prereg_formal_schedule_neurosurg_removed"), v("history_removed_neurosurg"), v("history_ever_named_neurosurg")),
               c(6, 1, 1, 2, 10))
  expect_equal(s("prereg_formal_schedule_neurosurg_ids"), "NCT05475522")   # ultrasound- vs fluorescence-guided resection; resolved with W.M. 17 Nov 2026
  expect_equal(c(v("prereg_any_rt"), v("prereg_formal_schedule_rt"), v("history_removed_rt"), v("history_ever_named_rt")), c(12, 2, 0, 16))
  expect_equal(c(v("history_first_version_due"), v("history_first_version_due_posted"), v("history_late_due"), v("history_late_due_posted"), v("history_after_completion_due_posted")), c(4, 4, 6, 5, 5))
  expect_equal(c(v("primary_nco_primary_rt"), v("primary_nco_primary_neurosurg")), c(4, 1))
})

test_that("reporting: due only when completion is confirmed (COMPLETED or TERMINATED, ACTUAL date)", {
  expect_equal(c(v("reporting_nco_trials"), v("reporting_due"), v("reporting_completion_unconfirmed")), c(54, 18, 4))
  expect_equal(c(v("reporting_registry_results_posted"), v("reporting_reported_by_arm_in_publication"), v("reporting_reported_by_arm_in_conference_abstract_only"),
                 v("reporting_reported_not_by_randomized_arm"), v("reporting_publication_found_full_text_not_accessible"), v("reporting_no_results_found")),
               c(12, 1, 1, 1, 2, 1))
  skip_if(is.na(cfg_primary) || cfg_primary != PRIMARY_N, "primary specification changed")
  expect_equal(c(v("primary_reporting_nco_trials"), v("primary_reporting_due"), v("primary_reporting_completion_unconfirmed")), c(44, 10, 4))
  expect_equal(c(v("primary_reporting_registry_results_posted"), v("primary_reporting_reported_not_by_randomized_arm"), v("primary_reporting_no_results_found")), c(9, 1, 0))
})

test_that("specification grid summary (32 specifications)", {
  # recomputed in Python from output/sensitivity_grid.csv
  expect_equal(v("grid_Academic_n_specs"), 32)
  expect_equal(c(v("grid_Academic_OR_min"), v("grid_Academic_OR_max"), v("grid_Government_OR_min"), v("grid_Government_OR_max")), c(2.45, 3.34, 2.18, 3.02), tolerance = 6e-3)
  expect_equal(c(v("grid_nco_pct_min"), v("grid_nco_pct_max")), c(12.4, 15.0), tolerance = 1e-3)
})

test_that("comparison-adjusted model and sponsor-rule sensitivity", {
  skip_if(is.na(cfg_primary) || cfg_primary != PRIMARY_N, "primary specification changed")
  expect_equal(c(v("model_plus_rtcmp_or_Sponsor_ClassAcademic_Investigator_Initiated_OR"), v("model_plus_rtcmp_or_Sponsor_ClassGovernment_Cooperative_Group_OR"),
                 v("model_plus_rtcmp_or_RT_cmp_OR")), c(2.204, 2.281, 3.122), tolerance = 2e-3)
  expect_equal(c(v("model_plus_rtcmp_or_RT_cmp_lo"), v("model_plus_rtcmp_or_RT_cmp_hi")), c(1.469, 6.541), tolerance = 3e-3)
  expect_equal(c(v("rtcmp_industry_n"), v("rtcmp_academic_n"), v("rtcmp_government_n")), c(2, 41, 8))
  expect_equal(c(v("coopother_N"), v("coopother_nco"), v("primary_mixed_age_N"), v("primary_mixed_age_nco"), v("primary_nco_primary_rt")), c(14, 4, 13, 0, 4))
  k <- "model_coopreclass_or_Sponsor_Class"
  expect_equal(c(v(paste0(k, "Academic_Investigator_Initiated_OR")), v(paste0(k, "Government_Cooperative_Group_OR"))), c(2.740, 3.384), tolerance = 2e-3)
  expect_equal(c(v(paste0(k, "Government_Cooperative_Group_lo")), v(paste0(k, "Government_Cooperative_Group_hi"))), c(1.185, 10.390), tolerance = 3e-3)
})

test_that("Table 1", {
  skip_if(is.na(cfg_primary) || cfg_primary != PRIMARY_N, "primary specification changed")
  expect_equal(c(v("t1_delivery_N"), v("t1_delivery_nco"), v("t1_none_N"), v("t1_none_nco"), v("t1_rt_and_neurosurgical_overlap")), c(20, 2, 239, 21, 4))
  expect_equal(c(v("t1_enrol_n"), v("t1_enrol_median"), v("t1_enrol_q1"), v("t1_enrol_q3")), c(323, 120.0, 60.5, 240.0))
  expect_equal(v("primary_hrqol_coded_n"), 128)
})

test_that("inter-rater agreement, form 1 (second rater W.M., 94 blinded records from search 1)", {
  skip_if(!any(num$key == "kappa_nco"), "second-rater form not yet in data/second_rater/returned/")
  expect_equal(c(v("rater_sample_N"), v("kappa_nco_n"), v("kappa_hrqol_n")), c(94, 94, 88))
  expect_equal(round(c(v("kappa_nco"), v("agree_nco_pct")), 3), c(1, 100))
  expect_equal(round(c(v("kappa_hrqol"), v("agree_hrqol_pct")), 3), c(1, 100))
  expect_equal(round(c(v("kappa_setting"), v("agree_setting_pct")), 3), c(0.906, 94.7), tolerance = 1e-3)
  expect_equal(round(c(v("kappa_antitumor"), v("agree_antitumor_pct")), 3), c(1, 100))
  expect_equal(c(v("rater_disagreements"), v("rater_hrqol_r1_na"), v("rater_hrqol_either_na")), c(5, 2, 6))
  expect_equal(c(v("rater_sample_original"), v("rater_sample_expanded"), v("rater_expanded_not_in_sample")), c(86, 8, 1))
})

test_that("inter-rater agreement, form 2 (searches 2 to 4; first rater's initial codes)", {
  expect_equal(c(v("r2_rating_N"), v("r2_rating_in_cohort"), v("r2_first_N")), c(99, 73, 49))
  PYN <- list(nco = c(73, 73), hrqol = c(69, 68), setting = c(73, 67), cmp = c(73, 72), antitumor = c(99, 99), first_class = c(49, 48), first_schedule = c(49, 47))
  PYK <- list(nco = 1.000000, hrqol = 0.969777, setting = 0.831733, cmp = 0.980329, antitumor = 1.000000, first_class = 0.958927, first_schedule = 0.918469)
  for (it in c("nco", "hrqol", "setting", "cmp", "antitumor", "first_class", "first_schedule")) {
    expect_equal(c(v(paste0("kappa_r2_", it, "_n")), v(paste0("agree_r2_", it, "_n"))), PYN[[it]], label = it)
    expect_equal(v(paste0("kappa_r2_", it)), PYK[[it]], tolerance = 1e-6, label = it)
  }
  expect_equal(c(v("r2_disagreements_in_cohort"), v("r2_disagreements_excluded_trial")), c(11, 1))   # all recorded in rater_disagreements_resolved.csv
})

test_that("influence of single trials on the academic-sponsor estimate (added 2026-11-17)", {
  # expected values computed independently in Python (tests/verify_independent.py, leave-one-out with tests/firth.py)
  expect_equal(v("loo_ind_nco_n"), 6)
  expect_equal(c(v("loo_ind_nco_or_min"), v("loo_ind_nco_or_max")), c(3.39, 3.62), tolerance = 0.006)
  expect_equal(v("loo_ind_nco_are_top"), 1)
  expect_equal(c(v("loo_ind_nco_withdrawn"), v("loo_ind_nco_withdrawn_enrol_zero")), c(1, 1))
  expect_equal(s("industry_nco_withdrawn_ids"), "NCT05900908")
  expect_equal(c(v("model_nowd_or_Sponsor_ClassAcademic_Investigator_Initiated_OR"), v("model_nowd_or_Sponsor_ClassAcademic_Investigator_Initiated_lo"),
                 v("model_nowd_or_Sponsor_ClassAcademic_Investigator_Initiated_hi")), c(3.70, 1.50, 10.87), tolerance = 0.003)
})
