# =============================================================================
# 04_secondary_sensitivity.R — secondary and sensitivity analyses.
# =============================================================================
source(here::here("R", "utils.R"))
d_all <- load_trials()
YV <- nco_var(CONFIG$primary_nco)
fit <- function(d, f = model_formula(CONFIG$primary_model, d), yv = YV) { d$y <- d[[yv]]; logistf(update(f, y ~ .), data = d) }
rec_model <- function(m, tag) {
  ft <- firth_table(m); write.csv(ft, p_out(paste0("firth_", tag, ".csv")), row.names = FALSE)
  for (i in seq_len(nrow(ft))) {
    k <- paste0(tag, "_or_", gsub("[^A-Za-z0-9]+", "_", ft$term[i]))
    rec(paste0(k, "_OR"), ft$OR[i], 2); rec(paste0(k, "_lo"), ft$lo[i], 2); rec(paste0(k, "_hi"), ft$hi[i], 2); rec(paste0(k, "_p"), ft$p[i], 3)
  }
  rec(paste0(tag, "_N"), m$n); rec(paste0(tag, "_events"), sum(m$y))
}
d <- select_cohort(d_all)

# ---- 1. Sponsor x outcome-domain interaction (joint, trial-clustered Wald test) ------
long <- rbind(data.frame(NCT = d$NCT, Sponsor_Class = d$Sponsor_Class, domain = "HRQoL", y = d$HRQoL),
              data.frame(NCT = d$NCT, Sponsor_Class = d$Sponsor_Class, domain = "NCO",   y = d[[YV]]))
long <- long[!is.na(long$y), ]; long$domain <- factor(long$domain, levels = c("HRQoL", "NCO"))
gm <- glm(y ~ Sponsor_Class * domain, data = long, family = binomial)
V  <- vcovCL(gm, cluster = ~NCT)
ix <- grep(":domainNCO", names(coef(gm)))
W  <- as.numeric(t(coef(gm)[ix]) %*% solve(V[ix, ix]) %*% coef(gm)[ix])
rec("interaction_chisq", W, 2); rec("interaction_df", length(ix)); rec("interaction_p", pchisq(W, length(ix), lower.tail = FALSE), 3)

# ---- 2. Post-2010 ClinicalTrials.gov time slope ------------------------------------
d10 <- d[d$Registry_Source == "ClinicalTrials.gov" & d$Year >= 2010, ]; d10$y <- d10[[YV]]
m10 <- logistf(y ~ I(Year - 2010), data = d10)
rec("post2010_N", nrow(d10)); rec("post2010_events", sum(d10$y))
rec("post2010_OR", exp(coef(m10)[[2]]), 2); rec("post2010_lo", exp(m10$ci.lower[[2]]), 2); rec("post2010_hi", exp(m10$ci.upper[[2]]), 2); rec("post2010_p", m10$prob[[2]], 3)

# ---- 3. Treatment setting ----------------------------------------------------------
for (s in levels(d$Setting3)) {
  g <- d[d$Setting3 == s, ]; w <- wilson(sum(g[[YV]]), nrow(g)); k <- paste0("setting_", gsub("[^a-z]+", "_", s))
  rec(paste0(k, "_N"), nrow(g)); rec(paste0(k, "_nco"), sum(g[[YV]]))
  rec(paste0(k, "_pct"), 100 * w[["est"]], 1); rec(paste0(k, "_lo"), 100 * w[["lo"]], 1); rec(paste0(k, "_hi"), 100 * w[["hi"]], 1)
  rec(paste0(k, "_radiation"), sum(g$Radiation))
}
rec("radiation_total", sum(d$Radiation)); rec("radiation_newly", sum(d$Radiation[d$Setting3 == "newly"]))
rec_model(fit(d, update(model_formula("full", d), ~ . + Setting3)), "model_full_plus_setting")
rec_model(fit(d, model_formula("full", d)), "model_full")
# Model adding whether radiotherapy is the randomized comparison (sponsor and randomized-comparison type are
# correlated: industry rarely randomizes radiotherapy)
rec_model(fit(d, update(model_formula("reduced", d), ~ . + RT_cmp)), "model_plus_rtcmp")
rec("rtcmp_industry_n", sum(d$RT_cmp == 1 & d$Sponsor_Class == "Industry"))
rec("rtcmp_academic_n", sum(d$RT_cmp == 1 & d$Sponsor_Class == "Academic/Investigator-Initiated"))
rec("rtcmp_government_n", sum(d$RT_cmp == 1 & d$Sponsor_Class == "Government/Cooperative Group"))
nd3 <- d[d$Setting == "newly" & d$Phase == "PHASE3", ]; w <- wilson(sum(nd3[[YV]]), nrow(nd3))
rec("newly_phase3_N", nrow(nd3)); rec("newly_phase3_nco", sum(nd3[[YV]]))
rec("newly_phase3_pct", 100 * w[["est"]], 1); rec("newly_phase3_lo", 100 * w[["lo"]], 1); rec("newly_phase3_hi", 100 * w[["hi"]], 1)

# ---- 3b. Cognition-critical comparisons (prespecified) -----------------------------
grp <- list(
  surgical_technique   = d$Surgical_comparison == "technique",
  neurosurgical_any    = d$Surgical_comparison %in% c("technique", "neurosurgical delivery"),
  rt_comparison        = d$RT_comparison == "Yes",
  newly_phase3         = d$Setting == "newly" & d$Phase == "PHASE3")
grp$critical_union <- grp$neurosurgical_any | grp$rt_comparison | grp$newly_phase3
grp$other          <- !grp$critical_union
for (g in names(grp)) {
  x <- d[grp[[g]], ]; k <- sum(x[[YV]]); w <- wilson(k, max(nrow(x), 1))
  rec(paste0("grp_", g, "_N"), nrow(x)); rec(paste0("grp_", g, "_nco"), k)
  rec(paste0("grp_", g, "_pct"), 100 * w[["est"]], 1); rec(paste0("grp_", g, "_lo"), 100 * w[["lo"]], 1); rec(paste0("grp_", g, "_hi"), 100 * w[["hi"]], 1)
  rec(paste0("grp_", g, "_hrqol"), sum(x$HRQoL, na.rm = TRUE))
}
rec("grp_rt_vs_rest_fisher_p", fisher.test(table(grp$rt_comparison, d[[YV]]))$p.value, 3)
# identifiers of the NCO trials named one by one in the text (the manuscript builder fails if these change)
rec("grp_surgical_technique_nco_ids", paste(sort(d$NCT[grp$surgical_technique & d[[YV]] == 1]), collapse = ";"))
rec("grp_delivery_nco_ids", paste(sort(d$NCT[d$Surgical_comparison == "neurosurgical delivery" & d[[YV]] == 1]), collapse = ";"))
rec("primary_nco_primary_ids", paste(sort(d$NCT[d[[YV]] == 1 & d$NCO_Designation == "Primary"]), collapse = ";"))
rec("primary_phase4_ids", paste(sort(d$NCT[d$Phase == "PHASE4"]), collapse = ";"))
rec("grp_critical_vs_other_fisher_p", fisher.test(table(grp$critical_union, d[[YV]]))$p.value, 3)
write.csv(d[grp$neurosurgical_any | grp$rt_comparison, c("NCT", "Brief_Title", "Surgical_comparison", "RT_comparison", "NCO", "NCO_strict", "HRQoL")],
          p_out("critical_comparison_trials.csv"), row.names = FALSE)

# ---- 4. Robustness sets -------------------------------------------------------------
e05 <- d[d$Year >= 2005, ]
rec("reg2005_N", nrow(e05)); rec("reg2005_nco", sum(e05[[YV]])); rec("reg2005_pct", 100 * mean(e05[[YV]]), 1)
w05 <- wilson(sum(e05[[YV]]), nrow(e05)); rec("reg2005_lo", 100 * w05[["lo"]], 1); rec("reg2005_hi", 100 * w05[["hi"]], 1)
e05$year_c <- e05$Year - mean(e05$Year); rec_model(fit(e05), "model_reg2005")
sg <- d[d$Strict_GBM_Only == "Yes", ]; sg$year_c <- sg$Year - mean(sg$Year); rec_model(fit(sg), "model_strict_gbm")

# ---- 5. Specification grid (cohort x NCO definition) -------------------------------
grid <- expand.grid(cohort = c("all", "core", "no_pediatric", "no_symptom"), def = c("any", "instrument"),
                    scope = c("all", "ctgov"), model = c("full", "reduced"), stringsAsFactors = FALSE)
grid_out <- list()
d_srch <- select_cohort(d_all, "all", "all", "coded")[, names(d_all)]   # every record of the primary search
for (i in seq_len(nrow(grid))) {
  sc <- if (grid$scope[i] == "ctgov") d_srch[d_srch$Registry_Source == "ClinicalTrials.gov", ] else d_srch
  g <- switch(grid$cohort[i], all = sc, core = sc[sc$Age_group != "pediatric" & sc$Antitumor_intent == "Yes", ],
              no_pediatric = sc[sc$Age_group != "pediatric", ], no_symptom = sc[sc$Antitumor_intent == "Yes", ])
  g$year_c <- g$Year - mean(g$Year)
  g$HRQoL <- if (grid$def[i] == "instrument") g$HRQoL_named else g$HRQoL   # HRQoL rule matched to the NCO rule
  yv <- nco_var(grid$def[i]); m <- fit(g, f = model_formula(grid$model[i], g), yv = yv); ft <- firth_table(m)
  hq <- g[!is.na(g$HRQoL), ]
  grid_out[[i]] <- data.frame(cohort = grid$cohort[i], nco_definition = grid$def[i], scope = grid$scope[i], model = grid$model[i], N = nrow(g), NCO = sum(g[[yv]]),
                              NCO_pct = round(100 * mean(g[[yv]]), 1), HRQoL = sum(hq$HRQoL), HRQoL_N = nrow(hq),
                              term = ft$term, OR = round(ft$OR, 2), lo = round(ft$lo, 2), hi = round(ft$hi, 2), p = round(ft$p, 3))
}
write.csv(do.call(rbind, grid_out), p_out("sensitivity_grid.csv"), row.names = FALSE)
gr <- do.call(rbind, grid_out)
for (t in c("Academic", "Government")) {
  s <- gr[grepl(t, gr$term), ]
  rec(paste0("grid_", t, "_n_specs"), nrow(s)); rec(paste0("grid_", t, "_OR_min"), min(s$OR), 2); rec(paste0("grid_", t, "_OR_max"), max(s$OR), 2)
  rec(paste0("grid_", t, "_lo_min"), min(s$lo), 2)   # the grid is descriptive: no count of "significant" specifications
}
rec("grid_nco_pct_min", min(gr$NCO_pct), 1); rec("grid_nco_pct_max", max(gr$NCO_pct), 1)

# ---- 6. Records that register no outcome measures --------------------------------------
# Older records (mostly before 2007) can lack outcome fields altogether, so absence of a cognitive outcome cannot be
# read from them. Sensitivity analysis: exclude them from every denominator.
no_out <- d[!d$Has_outcome_text, ]
rec("no_outcome_N", nrow(no_out))
rec("no_outcome_neurosurgical", sum(no_out$Surgical_comparison %in% c("technique", "neurosurgical delivery")))
rec("no_outcome_technique", sum(no_out$Surgical_comparison == "technique"))
rec("no_outcome_delivery", sum(no_out$Surgical_comparison == "neurosurgical delivery"))
rec("no_outcome_rt", sum(no_out$RT_comparison == "Yes"))
rec("no_outcome_year_max", max(no_out$Year))
rec("no_outcome_posted_year_min", min(as.integer(substr(no_out$First_posted, 1, 4)))); rec("no_outcome_posted_year_max", max(as.integer(substr(no_out$First_posted, 1, 4))))
write.csv(no_out[, c("NCT", "Brief_Title", "Year", "First_posted", "Surgical_comparison", "RT_comparison")], p_out("records_without_outcomes.csv"), row.names = FALSE)
dw <- d[d$Has_outcome_text, ]
w <- wilson(sum(dw[[YV]]), nrow(dw))
rec("withoutcomes_N", nrow(dw)); rec("withoutcomes_nco", sum(dw[[YV]]))
rec("withoutcomes_pct", 100 * w[["est"]], 1); rec("withoutcomes_lo", 100 * w[["lo"]], 1); rec("withoutcomes_hi", 100 * w[["hi"]], 1)
for (g in c("neurosurgical_any", "surgical_technique", "rt_comparison")) {
  x <- d[grp[[g]] & d$Has_outcome_text, ]; k <- sum(x[[YV]]); w <- wilson(k, nrow(x))
  rec(paste0("withoutcomes_", g, "_N"), nrow(x)); rec(paste0("withoutcomes_", g, "_nco"), k)
  rec(paste0("withoutcomes_", g, "_pct"), 100 * w[["est"]], 1); rec(paste0("withoutcomes_", g, "_lo"), 100 * w[["lo"]], 1); rec(paste0("withoutcomes_", g, "_hi"), 100 * w[["hi"]], 1)
}
dw$year_c <- dw$Year - mean(dw$Year); rec_model(fit(dw), "model_withoutcomes")

# ---- 6b. Cooperative groups registered with lead-sponsor class OTHER ---------------------
# The sponsor rule follows the registry class, so NCTN groups registered as OTHER are academic. Sensitivity: reclassify them.
cg <- read.csv(p_adj("sponsor_cooperative_groups_registered_other.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
stopifnot(all(cg$NCT %in% d_all$NCT), all(d_all$Lead_sponsor_class_registry[match(cg$NCT, d_all$NCT)] == "OTHER"))
rec("coopother_N", sum(d$NCT %in% cg$NCT)); rec("coopother_nco", sum(d[[YV]][d$NCT %in% cg$NCT]))
rec("coopother_rt", sum(d$RT_cmp[d$NCT %in% cg$NCT]))
dc <- d; dc$Sponsor_Class[dc$NCT %in% cg$NCT] <- "Government/Cooperative Group"
for (s in c("Academic/Investigator-Initiated", "Government/Cooperative Group")) {
  k <- paste0("coopreclass_", gsub("[^A-Za-z]+", "_", s)); rec(paste0(k, "_n"), sum(dc[[YV]][dc$Sponsor_Class == s])); rec(paste0(k, "_N"), sum(dc$Sponsor_Class == s)) }
rec_model(fit(dc), "model_coopreclass")
rec("primary_mixed_age_N", sum(d$Age_group == "adult+pediatric")); rec("primary_mixed_age_nco", sum(d[[YV]][d$Age_group == "adult+pediatric"]))
rec("primary_nco_primary_rt", sum(d[[YV]] == 1 & d$NCO_Designation == "Primary" & d$RT_cmp == 1))
rec("grp_neurosurgical_any_formal", sum(d[[YV]] == 1 & d$NCO_instrument_class %in% "formal test or battery" & d$Surgical_comparison %in% c("technique", "neurosurgical delivery")))
rec("primary_phaseNA_neurosurg", sum(d$Phase == "NOT_APPLICABLE" & d$Surgical_comparison %in% c("technique", "neurosurgical delivery")))
rec("primary_phaseNA_rt_only", sum(d$Phase == "NOT_APPLICABLE" & d$RT_comparison == "Yes" & !d$Surgical_comparison %in% c("technique", "neurosurgical delivery")))
rec("primary_nco_primary_neurosurg", sum(d[[YV]] == 1 & d$NCO_Designation == "Primary" & d$Surgical_comparison %in% c("technique", "neurosurgical delivery")))
rec("primary_nco_primary_coopother", sum(d[[YV]] == 1 & d$NCO_Designation == "Primary" & d$NCT %in% cg$NCT))

# ---- 6c. Withdrawn trials and trials with a registered enrolment of zero ---------------------------
# Withdrawn trials are retained in the primary analysis because the registered outcomes are the trial's stated plan.
# Sensitivity analysis: exclude every withdrawn trial and every trial with a registered enrolment of zero.
wd <- d$Overall_status %in% "WITHDRAWN" | d$Enrollment %in% 0
rec("withdrawn_N", sum(d$Overall_status %in% "WITHDRAWN")); rec("zero_enrol_N", sum(d$Enrollment %in% 0))
rec("withdrawn_or_zero_N", sum(wd)); rec("withdrawn_or_zero_nco", sum(d[[YV]][wd]))
rec("withdrawn_or_zero_neurosurgical", sum(wd & grp$neurosurgical_any)); rec("withdrawn_or_zero_neurosurgical_nco", sum(d[[YV]][wd & grp$neurosurgical_any]))
dn <- d[!wd, ]; w <- wilson(sum(dn[[YV]]), nrow(dn))
rec("nowd_N", nrow(dn)); rec("nowd_nco", sum(dn[[YV]]))
rec("nowd_pct", 100 * w[["est"]], 1); rec("nowd_lo", 100 * w[["lo"]], 1); rec("nowd_hi", 100 * w[["hi"]], 1)
for (g in c("neurosurgical_any", "surgical_technique", "rt_comparison")) {
  x <- d[grp[[g]] & !wd, ]; k <- sum(x[[YV]]); w <- wilson(k, nrow(x))
  rec(paste0("nowd_", g, "_N"), nrow(x)); rec(paste0("nowd_", g, "_nco"), k)
  rec(paste0("nowd_", g, "_pct"), 100 * w[["est"]], 1); rec(paste0("nowd_", g, "_lo"), 100 * w[["lo"]], 1); rec(paste0("nowd_", g, "_hi"), 100 * w[["hi"]], 1)
}
dn$year_c <- dn$Year - mean(dn$Year); rec_model(fit(dn), "model_nowd")

# ---- 6d. Influence of single trials on the academic-sponsor estimate (leave one trial out) ---------
# Refit the primary model without each trial in turn (point estimates only; start year re-centred in each refit).
# Industry trials with an NCO are few, so each of them is examined: their number, the range of the academic-vs-industry
# OR when any one of them is left out, whether they are exactly the trials whose removal moves the OR most, and how many
# of them were withdrawn.
KA <- "Sponsor_ClassAcademic/Investigator-Initiated"
recentre <- function(x) { x$year_c <- x$Year - mean(x$Year); x }
acad_or <- function(x) { x <- recentre(x); x$y <- x[[YV]]
  exp(coef(logistf(update(model_formula(CONFIG$primary_model, x), y ~ .), data = x, pl = FALSE))[[KA]]) }
loo_or <- vapply(seq_len(nrow(d)), function(i) acad_or(d[-i, ]), 0)
full_or <- acad_or(d)
ind <- d$Sponsor_Class == "Industry" & d[[YV]] == 1
shift <- abs(log(loo_or) - log(full_or))
rec("loo_ind_nco_n", sum(ind))
rec("loo_ind_nco_or_min", min(loo_or[ind]), 2); rec("loo_ind_nco_or_max", max(loo_or[ind]), 2)
rec("loo_ind_nco_are_top", as.integer(setequal(order(-shift)[seq_len(sum(ind))], which(ind))))
rec("loo_other_or_max_shift", max(shift[!ind]), 3)
rec("loo_ind_nco_withdrawn", sum(ind & d$Overall_status %in% "WITHDRAWN"))
rec("loo_ind_nco_withdrawn_enrol_zero", sum(ind & d$Overall_status %in% "WITHDRAWN" & d$Enrollment %in% 0))
rec("industry_nco_withdrawn_ids", paste(sort(d$NCT[ind & d$Overall_status %in% "WITHDRAWN"]), collapse = ";"))

# ---- 7. Age rule: every pediatric-only exclusion is a children's trial ----------------------
ped <- d_all[d_all$Age_group == "pediatric" & d_all$Antitumor_intent == "Yes" & d_all$Registry_Source == "ClinicalTrials.gov", ]
rec("pediatric_N", nrow(ped)); rec("pediatric_max_age_max", max(ped$Max_age))
rec("pediatric_min_age_stated", sum(!is.na(ped$Min_age))); rec("pediatric_min_age_max", max(ped$Min_age, na.rm = TRUE))
stopifnot(all(is.na(ped$Min_age) | ped$Min_age <= 3))
# trials retained whose maximum age is below 40 (adolescent and young adult upper limits): reported, not excluded
rec("young_upper_age_retained", sum(!is.na(d$Max_age) & d$Max_age < 40))

save_numbers(p_out("numbers_04_secondary.csv"))
cat("04_secondary_sensitivity.R: OK\n")
