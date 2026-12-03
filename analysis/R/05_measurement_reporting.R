# =============================================================================
# 05_measurement_reporting.R — quality of registered cognitive measurement, when the
# cognitive outcome entered the registry record, and whether it has been reported.
# Main analysis: trials with an instrument-confirmed NCO in the PRIMARY cohort.
# Supplementary: every trial with any registered NCO in the full dataset.
# Denominators are stated in every key.
# =============================================================================
source(here::here("R", "utils.R"))
d_all <- load_trials()
d <- select_cohort(d_all)                         # primary cohort
YV <- nco_var(CONFIG$primary_nco)

# ---- 1. Instrument class and schedule ----------------------------------------------
for (nm in c("all", "primary")) {
  x <- if (nm == "all") d_all else d
  cls <- x$NCO_instrument_class[x$NCO == 1]
  rec(paste0(nm, "_trials_N"), nrow(x)); rec(paste0(nm, "_any_nco"), length(cls))
  rec(paste0(nm, "_formal"), sum(cls == "formal test or battery"))
  rec(paste0(nm, "_screening"), sum(cls == "screening instrument only"))
  rec(paste0(nm, "_domain_only"), sum(cls == "domain named, no instrument"))
  rec(paste0(nm, "_formal_pct_of_trials"), 100 * mean(x$NCO_instrument_class %in% "formal test or battery"), 1)
  rec(paste0(nm, "_schedule_yes"), sum(x$NCO_schedule[x$NCO == 1] == "Yes"))
}
# Within the primary cohort's instrument-confirmed NCO trials
pn <- d[d[[YV]] == 1, ]
rec("primary_nco_formal", sum(pn$NCO_instrument_class == "formal test or battery"))
rec("primary_nco_screening", sum(pn$NCO_instrument_class == "screening instrument only"))
rec("primary_nco_schedule_yes", sum(pn$NCO_schedule == "Yes"))
rec("primary_nco_formal_and_schedule", sum(pn$NCO_instrument_class == "formal test or battery" & pn$NCO_schedule == "Yes"))
w <- wilson(sum(pn$NCO_instrument_class == "formal test or battery" & pn$NCO_schedule == "Yes"), nrow(d))
rec("primary_formal_schedule_pct_of_trials", 100 * w[["est"]], 1)
rec("primary_formal_schedule_lo", 100 * w[["lo"]], 1); rec("primary_formal_schedule_hi", 100 * w[["hi"]], 1)
w <- wilson(sum(pn$NCO_instrument_class == "formal test or battery"), nrow(d))
rec("primary_formal_lo", 100 * w[["lo"]], 1); rec("primary_formal_hi", 100 * w[["hi"]], 1)
tab <- with(d_all[d_all$NCO == 1, ], table(NCO_instrument_class, Sponsor_Class))
write.csv(as.data.frame.matrix(tab), p_out("instrument_class_by_sponsor.csv"))
tab <- with(pn, table(NCO_instrument_class, Sponsor_Class))
write.csv(as.data.frame.matrix(tab), p_out("instrument_class_by_sponsor_primary.csv"))
for (s in levels(pn$Sponsor_Class)) rec(paste0("primary_formal_", gsub("[^A-Za-z]+", "_", s)),
                                        sum(pn$NCO_instrument_class == "formal test or battery" & pn$Sponsor_Class == s))

# ---- 2. Registration history of EVERY ClinicalTrials.gov trial ------------------------------------
# Frozen evidence: data/raw/registry_history_2026-11-15/registration_history_all_trials.csv (record-history service,
# retrieved 2026-11-15; method in fetch_method.txt) and, for the trials of searches 3 and 4, the same service read on
# 2026-11-16. Every version that changed the outcome measures was screened with the instrument-name pattern below, for
# every trial, so a cognitive instrument that was registered and later removed is detected. Versions dated after the frozen
# record's last-update-posted date are ignored, so the history describes the same record that was coded. Every text match
# was read (data/adjudication/registration_first_named_version.csv): false matches are discarded, and the instrument class
# and assessment schedule are coded from the first version that names the instrument.
NAMED_RE <- paste0("(mini[- ]?mental|\\bMMSE|\\bMoCA\\b|montreal cognitive|\\bHVLT|hopkins'? verbal|trail[- ]making|\\bTMT\\b|",
                   "\\bCOWA|controlled oral word|\\bCVLT|california verbal|digit span|digit symbol|symbol digit|stroop|finger tapping|",
                   "wechsler|weschler|\\bWISC|\\bWAIS|clinical trial battery|\\bBLTT|brain lesion tracking|verbal memory test|",
                   "CNS vital signs|brief visuospatial|verbal fluency|western aphasia|aphasia battery|aphasia examination|\\bCANTAB|",
                   "neurocog ?fx|\\bd2[- ]test|\\bd2 test|full[- ]scale IQ|\\bFSIQ)")   # identical to the record-history script
# The 7 eligible trials of searches 3 and 4 were read in the same service on 16 Nov 2026
# (data/adjudication/registration_history_searches3_4.csv; method in registration_history_searches3_4_method.txt).
hist <- read.csv(p_raw("registry_history_2026-11-15", "registration_history_all_trials.csv"), stringsAsFactors = FALSE,
                 na.strings = c("", "NA"))
h34  <- read.csv(p_adj("registration_history_searches3_4.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
stopifnot(identical(names(h34), names(hist)), !any(h34$NCT %in% hist$NCT))
hist <- rbind(hist, h34)
ctn <- d_all$NCT[grepl("^NCT", d_all$NCT)]
# records whose history was read but that are not in the dataset must be records excluded at screening
dropped <- setdiff(hist$NCT, ctn)
scr_all <- do.call(rbind, lapply(c("supplementary_search_screening.csv", "allocation_missing_search_screening.csv", "phase4_search_screening.csv"),
                                 function(f) read.csv(p_adj(f), stringsAsFactors = FALSE)[, c("NCT", "Eligible")]))
stopifnot(all(dropped %in% scr_all$NCT[scr_all$Eligible == "No"]))
rec("history_read_excluded_later", length(dropped))
hist <- hist[hist$NCT %in% ctn, ]
stopifnot(!anyDuplicated(hist$NCT), setequal(hist$NCT, ctn))
ext <- rbind(readRDS(p_derived("ctgov_extract_277.rds")), readRDS(p_derived("ctgov_extract_expanded10.rds")),
             readRDS(p_derived("ctgov_extract_supplementary203.rds")), readRDS(p_derived("ctgov_extract_searches3_4.rds")))
ext <- ext[match(ctn, ext$NCT), ]; stopifnot(!anyNA(ext$NCT), !anyNA(ext$Last_update_posted))
hist <- hist[match(ctn, hist$NCT), ]
cutoff <- as.Date(ifelse(nchar(ext$Last_update_posted) == 7, paste0(ext$Last_update_posted, "-28"), ext$Last_update_posted))
first_named <- t(vapply(seq_along(ctn), function(i) {
  x <- hist$Named_instrument_versions[i]
  if (is.na(x)) return(c(NA_character_, NA_character_))
  vv <- do.call(rbind, strsplit(strsplit(x, ";")[[1]], ":"))
  vv <- vv[as.Date(vv[, 2]) <= cutoff[i], , drop = FALSE]
  if (!nrow(vv)) return(c(NA_character_, NA_character_))
  vv[which.min(as.integer(vv[, 1])), ]
}, character(2)))
fv <- read.csv(p_adj("registration_first_named_version.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
stopifnot(setequal(fv$NCT, hist$NCT[!is.na(hist$Named_instrument_versions)]))
valid <- fv$Valid_match[match(ctn, fv$NCT)] %in% "Yes"
rec("history_named_after_freeze_only", sum(!is.na(hist$Named_instrument_versions) & is.na(first_named[, 1])))
rec("history_false_matches", sum(fv$Valid_match == "No"))
H <- data.frame(NCT = ctn, Ever_named = valid & !is.na(first_named[, 1]),
                First_named_version = as.integer(first_named[, 1]), First_named_date = as.Date(first_named[, 2]),
                Named_in_frozen_record = grepl(NAMED_RE, ext$Outcome_text, ignore.case = TRUE, perl = TRUE),
                Start_date = ext$Start_date, stringsAsFactors = FALSE)
H$Named_in_frozen_record[!valid] <- FALSE
H$Removed <- H$Ever_named & !H$Named_in_frozen_record
stopifnot(!any(H$Named_in_frozen_record & !H$Ever_named))       # every instrument in a frozen record is found in its history
H$Class_first <- fv$Instrument_class_first_named[match(H$NCT, fv$NCT)]
H$Schedule_first <- fv$Schedule_first_named[match(H$NCT, fv$NCT)]
# Prospective registration: the first registry version that names the instrument (whatever its version number) is dated
# on or before the study start date. Day precision where the registry gives a day; when the start date is given only as a
# month, a version dated in an earlier month is prospective, a later month retrospective, and the same month uncertain.
reg_timing <- function(named, start) {
  prec <- ifelse(nchar(start) == 7, "month", ifelse(nchar(start) == 10, "day", NA)); stopifnot(!anyNA(prec))
  sd <- as.Date(ifelse(prec == "day", start, paste0(start, "-01")))
  ifelse(prec == "day", ifelse(named <= sd, "prospective", "retrospective"),
         ifelse(format(named, "%Y-%m") < substr(start, 1, 7), "prospective",
                ifelse(format(named, "%Y-%m") > substr(start, 1, 7), "retrospective", "uncertain")))
}
H$Registration <- NA_character_
H$Registration[H$Ever_named] <- reg_timing(H$First_named_date[H$Ever_named], H$Start_date[H$Ever_named])
Hp <- H[H$NCT %in% d$NCT, ]                                       # primary cohort
rec("history_all_trials_checked", nrow(Hp))
rec("history_ever_named", sum(Hp$Ever_named))
rec("history_removed_named", sum(Hp$Removed))
rec("history_removed_named_prospective", sum(Hp$Removed & Hp$Registration %in% "prospective"))
rec("history_named_not_nco_coded", sum(Hp$Named_in_frozen_record & !Hp$NCT %in% d$NCT[d[[YV]] == 1]))
# Prospectively registered instrument (any version, including instruments later removed), primary cohort
pa <- Hp$Registration %in% "prospective"
rec("prereg_any_n", sum(pa)); w <- wilson(sum(pa), nrow(d))
rec("prereg_any_pct", 100 * w[["est"]], 1); rec("prereg_any_lo", 100 * w[["lo"]], 1); rec("prereg_any_hi", 100 * w[["hi"]], 1)
rec("prereg_any_retained", sum(pa & !Hp$Removed)); rec("prereg_any_removed", sum(pa & Hp$Removed))
rec("prereg_any_formal", sum(pa & Hp$Class_first == "formal test or battery"))
rec("prereg_any_schedule", sum(pa & Hp$Schedule_first == "Yes"))
pfs <- pa & Hp$Class_first == "formal test or battery" & Hp$Schedule_first == "Yes"
rec("prereg_formal_schedule_n", sum(pfs)); w <- wilson(sum(pfs), nrow(d))
rec("prereg_formal_schedule_pct", 100 * w[["est"]], 1)
rec("prereg_formal_schedule_lo", 100 * w[["lo"]], 1); rec("prereg_formal_schedule_hi", 100 * w[["hi"]], 1)
rec("prereg_formal_schedule_retained", sum(pfs & !Hp$Removed))
# Strict schedule rule (sensitivity analysis): no time window counts as a prespecified schedule
sw <- read.csv(p_adj("schedule_window_rule.csv"), stringsAsFactors = FALSE)
stopifnot(all(sw$Window_rule == "Yes"), all(sw$Strict_rule == "No"), all(sw$Record %in% c("analysed record", "first naming version")))
wa <- sw$NCT[sw$Record == "analysed record"]; wf <- sw$NCT[sw$Record == "first naming version"]
stopifnot(all(wa %in% pn$NCT), all(pn$NCO_schedule[match(wa, pn$NCT)] == "Yes"), all(Hp$Schedule_first[match(wf, Hp$NCT)] %in% "Yes"))
sa <- pn$NCO_schedule == "Yes" & !pn$NCT %in% wa
rec("strict_nco_schedule_yes", sum(sa)); rec("strict_nco_formal_and_schedule", sum(sa & pn$NCO_instrument_class == "formal test or battery"))
pfs_strict <- pfs & !Hp$NCT %in% wf
rec("strict_prereg_formal_schedule_n", sum(pfs_strict)); w <- wilson(sum(pfs_strict), nrow(d))
rec("strict_prereg_formal_schedule_pct", 100 * w[["est"]], 1)
rec("strict_prereg_formal_schedule_lo", 100 * w[["lo"]], 1); rec("strict_prereg_formal_schedule_hi", 100 * w[["hi"]], 1)
rec("strict_prereg_any_schedule", sum(pa & Hp$Schedule_first == "Yes" & !Hp$NCT %in% wf))
# the same measures within the cognition-critical comparisons
ns_ids <- d$NCT[d$Surgical_comparison %in% c("technique", "neurosurgical delivery")]; rt_ids <- d$NCT[d$RT_comparison == "Yes"]
local_ids <- union(ns_ids, rt_ids); other_ids <- setdiff(d$NCT, local_ids)   # local therapy = surgery, neurosurgical delivery or radiotherapy
for (g in list(list("neurosurg", ns_ids), list("rt", rt_ids), list("local", local_ids), list("other", other_ids))) {
  i <- Hp$NCT %in% g[[2]]
  # commitment cascade within the group (analysed record and registry history)
  rec(paste0("cascade_", g[[1]], "_N"), length(g[[2]])); rec(paste0("cascade_", g[[1]], "_nco"), sum(d[[YV]][d$NCT %in% g[[2]]]))
  rec(paste0("cascade_", g[[1]], "_ever"), sum(Hp$Ever_named & i)); rec(paste0("cascade_", g[[1]], "_prereg"), sum(pa & i))
  rec(paste0("cascade_", g[[1]], "_prereg_formal"), sum(pa & i & Hp$Class_first == "formal test or battery"))
  rec(paste0("cascade_", g[[1]], "_prereg_fs"), sum(pfs & i)); rec(paste0("cascade_", g[[1]], "_prereg_fs_kept"), sum(pfs & i & !Hp$Removed))
  wk <- wilson(sum(pfs & i & !Hp$Removed), length(g[[2]]))
  rec(paste0("cascade_", g[[1]], "_kept_lo"), 100 * wk[["lo"]], 1); rec(paste0("cascade_", g[[1]], "_kept_hi"), 100 * wk[["hi"]], 1)
  rec(paste0("prereg_any_", g[[1]]), sum(pa & i)); rec(paste0("prereg_formal_schedule_", g[[1]]), sum(pfs & i))
  rec(paste0("history_removed_", g[[1]]), sum(Hp$Removed & i)); rec(paste0("history_ever_named_", g[[1]]), sum(Hp$Ever_named & i))
  rec(paste0("prereg_formal_schedule_", g[[1]], "_removed"), sum(pfs & i & Hp$Removed))
  # trial identifiers, so that sentences naming these trials fail if the data change (read by the manuscript builder)
  rec(paste0("prereg_formal_schedule_", g[[1]], "_ids"), paste(sort(Hp$NCT[pfs & i]), collapse = ";"))
  rec(paste0("history_removed_", g[[1]], "_ids"), paste(sort(Hp$NCT[Hp$Removed & i]), collapse = ";"))
}
rec("history_removed_ids", paste(sort(Hp$NCT[Hp$Removed]), collapse = ";"))
write.csv(Hp[Hp$Ever_named, ], p_out("registration_history_primary.csv"), row.names = FALSE)
write.csv(H, p_out("registration_history_all_trials.csv"), row.names = FALSE)
write.csv(Hp[Hp$Removed, ], p_out("history_removed_instruments.csv"), row.names = FALSE)
day_or_month <- function(x) ifelse(nchar(x) == 7, "month", ifelse(nchar(x) == 10, "day", NA))
pc_date <- function(x) as.Date(ifelse(nchar(x) == 7, paste0(x, "-28"), x))
hp <- H[match(pn$NCT, H$NCT), ]
stopifnot(all(hp$Ever_named), all(hp$Named_in_frozen_record))   # every instrument-confirmed NCO is found in the history
timing <- ifelse(hp$First_named_version == 0, "in first registered version",
          ifelse(hp$First_named_date < pc_date(pn$Primary_completion),
                 "added later, before primary completion", "added after primary completion"))
rec("history_checked", nrow(hp))
rec("history_first_version", sum(timing == "in first registered version"))
rec("history_added_before_completion", sum(timing == "added later, before primary completion"))
rec("history_added_after_completion", sum(timing == "added after primary completion"))
# Prospective registration: the first registry version that names the instrument (whatever its version number) is dated
# on or before the study start date. Day precision where the registry gives a day; when the start date is given only as a
# month, a version dated in an earlier month is prospective, a later month retrospective, and the same month uncertain.
prec <- day_or_month(hp$Start_date)
reg_status <- hp$Registration
v0 <- timing == "in first registered version"
pros <- reg_status == "prospective"
rec("history_prospective_n", sum(pros))
rec("history_retrospective_n", sum(reg_status == "retrospective")); rec("history_uncertain_n", sum(reg_status == "uncertain"))
rec("history_first_version_prospective", sum(v0 & pros))
rec("history_later_version_prospective", sum(!v0 & pros))
rec("history_first_version_retrospective", sum(v0 & reg_status == "retrospective"))
rec("history_first_version_uncertain", sum(v0 & reg_status == "uncertain"))
rec("history_start_month_only", sum(prec == "month"))
rec("history_start_month_only_v0", sum(v0 & prec == "month"))
w <- wilson(sum(pros), nrow(d))
rec("history_prospective_pct", 100 * w[["est"]], 1); rec("history_prospective_lo", 100 * w[["lo"]], 1); rec("history_prospective_hi", 100 * w[["hi"]], 1)
rec("history_prospective_or_uncertain", sum(reg_status != "retrospective"))
dueflag <- pn$Reporting_due %in% TRUE
rec("history_first_version_due", sum(dueflag & v0))
rec("history_first_version_due_posted", sum(dueflag & v0 & pn$Reporting_status %in% "registry results posted"))
rec("history_late_due", sum(dueflag & !v0))
rec("history_late_due_posted", sum(dueflag & !v0 & pn$Reporting_status %in% "registry results posted"))
rec("history_after_completion_due_posted", sum(dueflag & timing == "added after primary completion" & pn$Reporting_status %in% "registry results posted"))
ns <- pn$Surgical_comparison %in% c("technique", "neurosurgical delivery")
rec("history_prospective_neurosurg", sum(ns & pros))
rec("history_prospective_neurosurg_formal", sum(ns & pros & pn$NCO_instrument_class == "formal test or battery"))
rec("history_prospective_rt", sum(pn$RT_comparison == "Yes" & pros))
rec("history_late_added_with_posted_results", sum(pn$Posted_cognitive_results[!v0] %in% TRUE))
hist_out <- data.frame(NCT = pn$NCT, Start_date = hp$Start_date, Start_precision = prec,
                       Named_instrument_version = hp$First_named_version, Named_instrument_date = hp$First_named_date,
                       Class_first_named = hp$Class_first, Schedule_first_named = hp$Schedule_first,
                       Timing = timing, Registration = reg_status)
write.csv(hist_out, p_out("registration_timing_primary.csv"), row.names = FALSE)

# ---- 3. Planned vs reported ------------------------------------------------------------
levs <- c("registry results posted", "reported by arm in publication", "reported by arm in conference abstract only",
          "reported, not by randomized arm", "publication found, cognition not in main article",
          "publication found, full text not accessible", "no results found")
report_block <- function(x, tag) {
  due <- x[x$Reporting_due %in% TRUE, ]
  rec(paste0(tag, "nco_trials"), nrow(x)); rec(paste0(tag, "due"), nrow(due)); rec(paste0(tag, "not_due"), nrow(x) - nrow(due))
  st <- table(factor(due$Reporting_status, levels = levs))
  stopifnot(sum(st) == nrow(due))
  for (s in names(st)) rec(paste0(tag, gsub("[^a-z]+", "_", s)), as.integer(st[[s]]))
  confirmed <- st[["registry results posted"]] + st[["reported by arm in publication"]]
  rec(paste0(tag, "confirmed_by_arm"), confirmed); rec(paste0(tag, "confirmed_pct"), 100 * confirmed / nrow(due), 0)
  mx <- confirmed + st[["reported by arm in conference abstract only"]] + st[["publication found, full text not accessible"]]
  rec(paste0(tag, "max_possible"), mx); rec(paste0(tag, "max_pct"), 100 * mx / nrow(due), 0)
  rec(paste0(tag, "completion_unconfirmed"), sum(x$Completion_unconfirmed_past %in% TRUE))
  rec(paste0(tag, "posted_other_registry"), sum(due$Reporting_status %in% "registry results posted" & !due$Posted_cognitive_results %in% TRUE))
  rec(paste0(tag, "unconfirmed_with_posted_results"), sum(x$Completion_unconfirmed_past %in% TRUE & x$Posted_cognitive_results %in% TRUE))
}
report_block(pn, "primary_reporting_")                  # main: instrument-confirmed NCO trials, primary cohort
nco <- d_all[d_all$NCO == 1, ]
report_block(nco, "reporting_")                         # supplementary: every trial with any NCO

out <- nco[, c("NCT", "NCO_Designation", "NCO_instrument_class", "NCO_schedule", "Overall_status", "Primary_completion",
               "Reporting_due", "Has_results", "Posted_cognitive_results", "Reporting_status")]
out$In_primary_analysis <- out$NCT %in% pn$NCT
out$Registration_timing <- NA_character_
out$Registration_timing[match(pn$NCT, out$NCT)] <- timing
out$Prospective_registration <- NA_character_
out$Prospective_registration[match(pn$NCT, out$NCT)] <- hist_out$Registration
write.csv(out, p_out("nco_trials_reporting.csv"), row.names = FALSE)

# ---- Commitment analysis frozen 2 Dec 2026 (docs/Commitment analysis definitions 2026-12-02.md) ------------------
# (1) Lenient schedule rule: a commitment also counts when the first naming version states any closed time frame
#     (data/adjudication/schedule_any_fixed_time_rule.csv; open-ended "up to", "until" or "end of treatment" frames and
#     records with no time frame do not count). Lenient = primary rule OR closed time frame.
lr <- read.csv(p_adj("schedule_any_fixed_time_rule.csv"), stringsAsFactors = FALSE)
stopifnot(setequal(lr$NCT, Hp$NCT[Hp$Ever_named]), all(lr$Any_fixed_time_rule %in% c("Yes", "No")))
Hp$Schedule_lenient <- ifelse(Hp$Schedule_first %in% "Yes" | lr$Any_fixed_time_rule[match(Hp$NCT, lr$NCT)] %in% "Yes", "Yes", "No")
pfl <- pa & Hp$Class_first %in% "formal test or battery" & Hp$Schedule_lenient == "Yes"
stopifnot(all(pfl[pfs]))
rec("lenient_prereg_formal_schedule_n", sum(pfl)); w <- wilson(sum(pfl), nrow(d))
rec("lenient_prereg_formal_schedule_pct", 100 * w[["est"]], 1)
rec("lenient_prereg_formal_schedule_lo", 100 * w[["lo"]], 1); rec("lenient_prereg_formal_schedule_hi", 100 * w[["hi"]], 1)
rec("lenient_prereg_formal_schedule_retained", sum(pfl & !Hp$Removed))
rec("lenient_added_ids", paste(sort(Hp$NCT[pfl & !pfs]), collapse = ";"))
# (2) Only a trial registered by the time it started could commit before it started: trial registration timing is the
#     date of the first registered version against the study start date (same month as the start = uncertain, kept).
fvd <- as.Date(hist$First_version_date[match(Hp$NCT, hist$NCT)]); stopifnot(!anyNA(fvd))
Hp$Trial_registration <- "no start date"
hs <- !is.na(Hp$Start_date)
Hp$Trial_registration[hs] <- reg_timing(fvd[hs], Hp$Start_date[hs])
# Primary rule (fixed 2 Dec 2026 after review): "before the start" must be demonstrable, so a registry version dated in
# the same month as a month-only start counts as before the start neither for the trial (denominator) nor for the
# instrument (numerator). Counting the same month in both is a sensitivity analysis (Table 3).
elig <- Hp$Trial_registration %in% "prospective"
elig_u <- Hp$Trial_registration %in% c("prospective", "uncertain")
stopifnot(!any(pa & !elig))                                # an instrument named before the start implies a registered trial
for (k in c("prospective", "uncertain", "retrospective", "no start date")) rec(paste0("trialreg_", gsub(" ", "_", k)), sum(Hp$Trial_registration == k))
rec("elig_N", sum(elig))
nyr <- d$Overall_status[match(Hp$NCT, d$NCT)] %in% "NOT_YET_RECRUITING"   # registered before an estimated start, by construction
rec("notyet_N", sum(nyr)); rec("notyet_elig", sum(nyr & elig))
w <- wilson(sum(pfs), sum(elig)); rec("elig_fs_pct", 100 * w[["est"]], 1); rec("elig_fs_lo", 100 * w[["lo"]], 1); rec("elig_fs_hi", 100 * w[["hi"]], 1)
w <- wilson(sum(pfl), sum(elig)); rec("elig_fsl_pct", 100 * w[["est"]], 1); rec("elig_fsl_lo", 100 * w[["lo"]], 1); rec("elig_fsl_hi", 100 * w[["hi"]], 1)
for (g in list(list("neurosurg", ns_ids), list("rt", rt_ids), list("local", local_ids), list("other", other_ids))) {
  i <- Hp$NCT %in% g[[2]]
  rec(paste0("elig_", g[[1]], "_N"), sum(elig & i)); rec(paste0("elig_", g[[1]], "_fs"), sum(pfs & i)); rec(paste0("elig_", g[[1]], "_fsl"), sum(pfl & i))
  rec(paste0("elig_", g[[1]], "_fs_kept"), sum(pfs & i & !Hp$Removed)); rec(paste0("elig_", g[[1]], "_fsl_kept"), sum(pfl & i & !Hp$Removed))
  w <- wilson(sum(pfl & i & !Hp$Removed), sum(elig & i)); rec(paste0("elig_", g[[1]], "_fsl_kept_hi"), 100 * w[["hi"]], 1)
}
# ---- Advance-registration sensitivity analyses (Table 3): overall, surgical and radiotherapy trials --------------------------
# (a) same month counted as before the start, for trials and instruments; (b) aphasia screening test classed as a
# screening instrument (SONOFLUO, NCT05475522); (c) lenient rule; (d) strict window rule; (e) instrument class and
# assessment times from the last version before the start (data/adjudication/commitment_version_at_start.csv).
va <- read.csv(p_adj("commitment_version_at_start.csv"), stringsAsFactors = FALSE, na.strings = character())
cand <- Hp$NCT[Hp$Registration %in% c("prospective", "uncertain") & Hp$Class_first %in% "formal test or battery"]
stopifnot(setequal(va$NCT, cand), all(va$Instrument_class_at_start == "formal test or battery"),
          all((va$Schedule_at_start_primary_rule == Hp$Schedule_first[match(va$NCT, Hp$NCT)] & va$Instrument_present_at_start == "Yes") ==
              (va$Same_as_first_naming == "Yes")))
pa_u <- Hp$Registration %in% c("prospective", "uncertain")
pfs_u <- pa_u & Hp$Class_first %in% "formal test or battery" & Hp$Schedule_first %in% "Yes"
pfl_u <- pa_u & Hp$Class_first %in% "formal test or battery" & Hp$Schedule_lenient == "Yes"
aph <- Hp$NCT == "NCT05475522"; stopifnot(sum(aph & pfs) == 1)
sch_start <- Hp$Schedule_first; i_va <- match(va$NCT, Hp$NCT); sch_start[i_va] <- va$Schedule_at_start_primary_rule
pres_start <- rep(TRUE, nrow(Hp)); pres_start[i_va] <- va$Instrument_present_at_start == "Yes"
pfs_va <- pa & Hp$Class_first %in% "formal test or battery" & sch_start %in% "Yes" & pres_start
rec("va_changed_n", sum(va$Same_as_first_naming == "No")); rec("va_checked_n", nrow(va))
sens <- list(primary = list(pfs, elig), samemonth = list(pfs_u, elig_u), aphasia = list(pfs & !aph, elig),
             lenient = list(pfl, elig), lenient_samemonth = list(pfl_u, elig_u), strictwindow = list(pfs_strict, elig),
             atstart = list(pfs_va, elig))
grp_sets <- list(all = rep(TRUE, nrow(Hp)), neurosurg = Hp$NCT %in% ns_ids, technique = Hp$NCT %in% d$NCT[d$Surgical_comparison %in% "technique"],
                 rt = Hp$NCT %in% rt_ids, other = Hp$NCT %in% other_ids)
tab3 <- list()
for (sn in names(sens)) for (gn in names(grp_sets)) {
  num <- sens[[sn]][[1]] & grp_sets[[gn]]; den <- sens[[sn]][[2]] & grp_sets[[gn]]
  stopifnot(all(den[num]))
  k <- sum(num & !Hp$Removed); w <- wilson(sum(num), sum(den)); wk <- wilson(k, sum(den))
  rec(paste0("sens_", sn, "_", gn, "_N"), sum(den)); rec(paste0("sens_", sn, "_", gn, "_n"), sum(num)); rec(paste0("sens_", sn, "_", gn, "_kept"), k)
  rec(paste0("sens_", sn, "_", gn, "_pct"), 100 * w[["est"]], 1); rec(paste0("sens_", sn, "_", gn, "_lo"), 100 * w[["lo"]], 1); rec(paste0("sens_", sn, "_", gn, "_hi"), 100 * w[["hi"]], 1)
  rec(paste0("sens_", sn, "_", gn, "_kept_hi"), 100 * wk[["hi"]], 1)
  tab3[[length(tab3) + 1]] <- data.frame(Analysis = sn, Group = gn, Denominator = sum(den), Registered_in_advance = sum(num), Retained = k,
                                         Pct = fmt_num(100 * w[["est"]], 1), Lo = fmt_num(100 * w[["lo"]], 1), Hi = fmt_num(100 * w[["hi"]], 1))
}
rec("sens_samemonth_added_ids", paste(sort(Hp$NCT[pfs_u & !pfs]), collapse = ";"))
write.csv(do.call(rbind, tab3), p_out("table3_commitment_sensitivity.csv"), row.names = FALSE)

# (3) Era of study start: before 2005 (before the journal-editor registration policy), 2005-2016, 2017 or later (FDAAA final rule)
yr <- d$Year[match(Hp$NCT, d$NCT)]
era <- ifelse(yr < 2005, "pre2005", ifelse(yr <= 2016, "y2005_2016", "from2017"))
for (e in c("pre2005", "y2005_2016", "from2017")) { i <- era == e
  rec(paste0("era_", e, "_N"), sum(i)); rec(paste0("era_", e, "_elig"), sum(i & elig))
  rec(paste0("era_", e, "_fs"), sum(i & pfs)); rec(paste0("era_", e, "_fsl"), sum(i & pfl)) }
# (4) Time from study start to the data lock for the trials that made a commitment ("kept" means not yet deleted)
lock <- as.Date(CONFIG$data_lock)
sdt <- as.Date(ifelse(nchar(Hp$Start_date) == 7, paste0(Hp$Start_date, "-15"), Hp$Start_date))
fu <- as.numeric(lock - sdt[pfl]) / 30.44
rec("fu_commit_median_months", median(fu), 0); rec("fu_commit_min_months", min(fu), 0); rec("fu_commit_max_months", max(fu), 0)
rec("fu_commit_lt24", sum(fu < 24)); rec("fu_commit_strict_lt24", sum((as.numeric(lock - sdt) / 30.44)[pfs] < 24))
# ---- ICCTF core battery (Wefel et al. 2011): HVLT-R, Trail Making Test and COWA all named -------
# Analysed record, primary cohort. Before = study start up to 2011 (the recommendations were published
# in 2011); after = start 2012 or later. Denominators: all trials in the period, and trials with an NCO.
ins <- tolower(d$NCO_Instruments)
core <- d[[YV]] == 1 & grepl("hopkins verbal|hvlt", ins) & grepl("trail|tmt", ins) & grepl("controlled oral word|cowa", ins)
pre <- d$Year <= 2011; post <- d$Year >= 2012
rec("icctf_core_n", sum(core)); rec("icctf_core_ids", paste(sort(d$NCT[core]), collapse = ";"))
# date the instrument was first named in the registry, for the core-battery trials (none before the 2011 recommendation?)
fnd <- Hp$First_named_date[match(d$NCT[core], Hp$NCT)]; stopifnot(!anyNA(fnd))
rec("icctf_core_named_pre2012", sum(fnd < as.Date("2012-01-01"))); rec("icctf_core_started_pre2012_named_from2012", sum(d$Year[core] <= 2011 & fnd >= as.Date("2012-01-01")))
rec("icctf_core_first_named_min_year", as.integer(format(min(fnd), "%Y")))
for (nm in c("pre", "post")) { i <- if (nm == "pre") pre else post
  w <- wilson(sum(core & i), sum(i))
  rec(paste0("icctf_", nm, "_N"), sum(i)); rec(paste0("icctf_", nm, "_nco"), sum(d[[YV]][i])); rec(paste0("icctf_", nm, "_core"), sum(core & i))
  rec(paste0("icctf_", nm, "_pct"), 100 * w[["est"]], 1); rec(paste0("icctf_", nm, "_lo"), 100 * w[["lo"]], 1); rec(paste0("icctf_", nm, "_hi"), 100 * w[["hi"]], 1) }

# ---- Results-posting date for trials whose instrument was added after primary completion -----------
rfp <- list()
for (f in c(list.files(p_raw("ctgov_records_2026-10-21"), pattern = "\\.json$", full.names = TRUE),
            list.files(p_raw("ctgov_records_2026-11-15"), pattern = "^supp_chunk_\\d+\\.json$", full.names = TRUE),
            list.files(p_raw("ctgov_records_2026-11-16"), pattern = "\\.json$", full.names = TRUE))) {
  j <- fromJSON(f, simplifyVector = FALSE); st <- if (!is.null(j$studies)) j$studies else j
  for (x in st) { id <- x$protocolSection$identificationModule$nctId
    rfp[[id]] <- if (is.null(x$protocolSection$statusModule$resultsFirstPostDateStruct$date)) NA_character_ else x$protocolSection$statusModule$resultsFirstPostDateStruct$date }
}
late <- pn$NCT[timing == "added after primary completion"]
lt <- Hp[match(late, Hp$NCT), c("NCT", "First_named_date")]
lt$Results_first_posted <- as.Date(vapply(lt$NCT, function(k) if (is.null(rfp[[k]])) NA_character_ else rfp[[k]], ""))
lt$Days_named_before_results <- as.numeric(lt$Results_first_posted - as.Date(lt$First_named_date))
write.csv(lt, p_out("late_added_instrument_timing.csv"), row.names = FALSE)
rec("late_after_completion_n", nrow(lt)); rec("late_with_registry_results_n", sum(!is.na(lt$Results_first_posted)))
rec("late_named_within_60d_before_results_n", sum(lt$Days_named_before_results >= 0 & lt$Days_named_before_results <= 60, na.rm = TRUE))
rec("late_named_after_results_n", sum(lt$Days_named_before_results < 0, na.rm = TRUE))

# ---- Check 3: publications of trials without a registered NCO (data/adjudication/unregistered_cognition_check.csv)
uc <- read.csv(p_adj("unregistered_cognition_check.csv"), stringsAsFactors = FALSE, na.strings = character())
cmp_local <- d$NCT %in% local_ids
due_v <- d$Primary_completion_type %in% "ACTUAL" & !is.na(d$Primary_completion) & d$Primary_completion <= "2024-10" &
  d$Overall_status %in% c("COMPLETED", "TERMINATED", "ACTIVE_NOT_RECRUITING")   # actual completion by Oct 2024 (string comparison, as in the selection)
vs <- d$NCT[d[[YV]] == 0 & (d$Phase == "PHASE3" | cmp_local) & due_v]
stopifnot(setequal(uc$NCT, vs), all(uc$Category %in% c("A", "B", "C", "D")), all(uc$Full_text_read %in% c("Yes", "No")),
          all((uc$Results_publications_PMID == "") == (uc$Category == "D")))
rec("unreg_sample_N", nrow(uc)); rec("unreg_published_n", sum(uc$Category != "D"))
for (k in c("A", "B", "C", "D")) rec(paste0("unreg_cat_", k), sum(uc$Category == k))
rec("unreg_cat_C_fulltext", sum(uc$Category == "C" & uc$Full_text_read == "Yes"))
rec("unreg_cat_A_pre2005", sum(uc$Category == "A" & d$Year[match(uc$NCT, d$NCT)] < 2005))
rec("unreg_local_n", sum(uc$Randomizes_surgery_or_RT == "Yes")); stopifnot(all((uc$Randomizes_surgery_or_RT == "Yes") == (uc$NCT %in% local_ids)))
stopifnot(all(uc$Instrument_named_in_publication[uc$Category %in% c("A", "B")] %in% c("Yes", "No")))
rec("unreg_A_instrument_named", sum(uc$Category == "A" & uc$Instrument_named_in_publication == "Yes"))
rec("unreg_A_never_registered", sum(uc$Category == "A" & !uc$NCT %in% Hp$NCT[Hp$Ever_named]))
rec("unreg_B_ever_registered_ids", paste(sort(uc$NCT[uc$Category == "B" & uc$NCT %in% Hp$NCT[Hp$Ever_named]]), collapse = ";"))
rec("unreg_AB_ids", paste(sort(uc$NCT[uc$Category %in% c("A", "B")]), collapse = ";"))
stopifnot(all(uc$Baseline_MMSE_only[uc$Category != "B"] == ""), all(uc$Baseline_MMSE_only[uc$Category == "B"] %in% c("Yes", "")))
rec("unreg_B_baseline_only", sum(uc$Category == "B" & uc$Baseline_MMSE_only == "Yes"))
rec("unreg_A_ids", paste(sort(uc$NCT[uc$Category == "A"]), collapse = ";"))

# ---- Search 5: completeness check with broader condition terms (data/adjudication/search5_completeness_2026-12-01)
s5d <- p_adj("search5_completeness_2026-12-01")
s5 <- list(); s5tot <- NA
for (f in list.files(s5d, pattern = "^page_\\d+\\.json$", full.names = TRUE)) { j <- fromJSON(f, simplifyVector = FALSE)
  if (!is.null(j$totalCount)) s5tot <- j$totalCount; s5 <- c(s5, j$studies) }
already <- readLines(file.path(s5d, "already_retrieved_searches1to4.txt"))
n01 <- read.csv(p_out("numbers_01_search.csv"), stringsAsFactors = FALSE)
stopifnot(length(already) == as.numeric(n01$value[n01$key == "total_identified"]), !anyDuplicated(already))
s5ids <- vapply(s5, function(x) x$protocolSection$identificationModule$nctId, "")
s5new <- s5[!s5ids %in% already]
ph12 <- vapply(s5new, function(x) identical(unlist(x$protocolSection$designModule$phases), c("PHASE1", "PHASE2")), TRUE)
gl <- "glioblastoma|\\bGBM\\b|high[- ]grade|grade (III|IV|3|4)\\b|anaplastic|malignant glioma|astrocytoma|\\bglioma|gliosarcoma|oligodendroglioma"
mention <- vapply(s5new, function(x) { p <- x$protocolSection
  grepl(gl, paste(p$identificationModule$briefTitle, p$identificationModule$officialTitle, paste(unlist(p$conditionsModule$conditions), collapse = " "),
                  paste(unlist(p$conditionsModule$keywords), collapse = " "), p$descriptionModule$briefSummary, p$eligibilityModule$eligibilityCriteria), ignore.case = TRUE, perl = TRUE) }, TRUE)
scr5 <- read.csv(file.path(s5d, "screening.csv"), stringsAsFactors = FALSE)
stopifnot(setequal(scr5$NCT, s5ids[!s5ids %in% already][!ph12 & mention]), all(scr5$Decision == "Excluded"))
rec("s5_total", s5tot); rec("s5_new", length(s5new)); rec("s5_phase12", sum(ph12)); rec("s5_no_glioma_term", sum(!ph12 & !mention))
rec("s5_screened", nrow(scr5)); rec("s5_eligible", sum(scr5$Decision != "Excluded"))

# ---- the changed registrations and what became of them (data/adjudication/registration_change_followthrough.csv, checked 1 Dec 2026)
ch <- read.csv(p_adj("registration_change_followthrough.csv"), stringsAsFactors = FALSE, check.names = FALSE)
c_del <- grepl("^Deleted", ch$Change); c_aft <- ch$Change == "Added after primary completion"; c_dur <- ch$Change == "Added later, before primary completion"
stopifnot(all(c_del | c_aft | c_dur), !anyDuplicated(ch$NCT),
          setequal(ch$NCT[c_del], Hp$NCT[Hp$Removed]),
          setequal(ch$NCT[c_aft], hp$NCT[timing == "added after primary completion"]),
          setequal(ch$NCT[c_dur], hp$NCT[!v0 & timing != "added after primary completion"]))
c_rep <- startsWith(ch[["Cognition reported by randomized arm"]], "Yes"); c_done <- grepl("(actual)", ch[["Primary completion"]], fixed = TRUE)
rec("chg_N", nrow(ch)); rec("chg_deleted", sum(c_del)); rec("chg_added_after", sum(c_aft)); rec("chg_added_during", sum(c_dur))
rec("chg_deleted_completed", sum(c_del & c_done)); rec("chg_deleted_completed_reported", sum(c_del & c_done & c_rep))
rec("chg_added_after_reported", sum(c_aft & c_rep)); rec("chg_added_during_completed", sum(c_dur & c_done))
rec("chg_deleted_completed_ids", paste(sort(ch$NCT[c_del & c_done]), collapse = ";"))
# did the record carry cognitive wording (a domain, no instrument) from its first version before the instrument was named?
dom0 <- ch$NCT %in% hist$NCT[hist$First_version_with_cognitive_wording %in% 0]
rec("chg_added_after_domain_v0", sum(c_aft & dom0)); rec("chg_added_during_domain_v0", sum(c_dur & dom0))
rec("chg_added_after_domain_v0_ids", paste(sort(ch$NCT[c_aft & dom0]), collapse = ";"))
rec("chg_added_after_no_wording_ids", paste(sort(ch$NCT[c_aft & !dom0]), collapse = ";"))

# ---- Posted protocols (ClinicalTrials.gov large documents) for the followed-up trials: data/adjudication/posted_protocol_check.csv
ppc <- read.csv(p_adj("posted_protocol_check.csv"), stringsAsFactors = FALSE, check.names = FALSE)
stopifnot(all(ppc$NCT %in% d$NCT), !anyDuplicated(ppc$NCT))
rec("protocol_checked_n", nrow(ppc)); rec("protocol_more_specific_n", sum(ppc[["Protocol more specific than registry"]] == "Yes"))
rec("protocol_cognitive_n", sum(ppc[["Cognitive instruments in protocol"]] != "None"))
stopifnot(all(ppc[["Protocol more specific than registry"]][ppc[["Cognitive instruments in protocol"]] != "None"] == "Yes"))
pps <- read.csv(p_adj("posted_protocol_search.csv"), stringsAsFactors = FALSE)
stopifnot(setequal(pps$NCT[pps$Protocol_or_SAP_posted == "Yes"], ppc$NCT), all(pps$NCT %in% d$NCT))
rec("protocol_search_N", nrow(pps)); rec("protocol_posted_N", sum(pps$Protocol_or_SAP_posted == "Yes"))

save_numbers(p_out("numbers_05_measurement_reporting.csv"))
cat("05_measurement_reporting.R: OK\n")
