# =============================================================================
# 01_registry_records.R
# Reads the FROZEN ClinicalTrials.gov downloads (data/raw: search 1 retrieved 2026-10-21, search 2 2026-11-15,
# searches 3 and 4 2026-11-16),
# extracts the fields used downstream, and reproduces the documented search.
# Offline: never contacts the internet. To refresh downloads use 00_fetch_registry_ONLINE.R.
# =============================================================================
source(here::here("R", "utils.R"))

RAW_CT     <- p_raw("ctgov_records_2026-10-21")
RAW_SEARCH <- p_raw("search_2026-10-21")

# ---- 1. Extract per-trial fields from the frozen full records -----------------
read_studies <- function(files) {
  out <- list()
  for (f in files) for (s in fromJSON(f, simplifyVector = FALSE)$studies) {
    out[[s$protocolSection$identificationModule$nctId]] <- s
  }
  out
}
`%||%` <- function(a, b) if (is.null(a)) b else a
age_years <- function(x) {
  if (is.null(x) || is.na(x) || x == "") return(NA_real_)
  m <- regmatches(x, regexec("^(\\d+)\\s*(Year|Month|Week|Day)", x))[[1]]
  if (length(m) == 0) return(NA_real_)
  v <- as.numeric(m[2]); switch(m[3], Year = v, Month = v / 12, Week = v / 52, Day = v / 365)
}
outcome_text <- function(om) {
  parts <- character(0)
  for (k in c("primaryOutcomes", "secondaryOutcomes", "otherOutcomes")) for (o in om[[k]] %||% list()) {
    parts <- c(parts, paste0("[", k, "] ", o$measure %||% "", " :: ", o$description %||% "", " :: TF ", o$timeFrame %||% ""))
  }
  paste(parts, collapse = " || ")
}
COG_POSTED <- "cogn|neuropsych|memory|MMSE|mini[- ]mental|MoCA|montreal|HVLT|hopkins|trail|COWA|verbal fluency|NCF|wechsler|clinical trial battery|\\bd2\\b|aphasia|stroop|digit span|symbol digit|CVLT|WAIS|FSIQ|full[- ]scale IQ|neurocog ?fx"
# a posted outcome counts as cognitive when its title or description matches; every match among NCO trials was read

extract <- function(s) {
  p   <- s$protocolSection
  idm <- p$identificationModule; sm <- p$statusModule; el <- p$eligibilityModule %||% list()
  cm  <- p$conditionsModule %||% list()
  posted_cog <- NA
  if (isTRUE(s$hasResults)) {
    oms <- s$resultsSection$outcomeMeasuresModule$outcomeMeasures %||% list()
    posted_cog <- any(vapply(oms, function(o) grepl(COG_POSTED, paste(o$title %||% "", o$description %||% ""), ignore.case = TRUE, perl = TRUE), logical(1)))
  }
  data.frame(
    NCT = idm$nctId,
    Brief_title_reg = idm$briefTitle %||% "",
    Official_title = idm$officialTitle %||% "",
    Conditions_keywords = paste(c(unlist(cm$conditions), unlist(cm$keywords)), collapse = " "),
    Eligibility_text = el$eligibilityCriteria %||% "",
    Min_age = age_years(el$minimumAge %||% NA), Max_age = age_years(el$maximumAge %||% NA),
    Primary_purpose = p$designModule$designInfo$primaryPurpose %||% NA,
    Lead_sponsor = p$sponsorCollaboratorsModule$leadSponsor$name %||% NA,
    Lead_sponsor_class_registry = p$sponsorCollaboratorsModule$leadSponsor$class %||% NA,
    Start_date = sm$startDateStruct$date %||% NA,
    Overall_status = sm$overallStatus %||% NA,
    First_posted = sm$studyFirstPostDateStruct$date %||% NA,
    Primary_completion = sm$primaryCompletionDateStruct$date %||% NA,
    Primary_completion_type = sm$primaryCompletionDateStruct$type %||% NA,
    Last_update_posted = sm$lastUpdatePostDateStruct$date %||% NA,
    Has_results = isTRUE(s$hasResults),
    Posted_cognitive_results = posted_cog,
    Outcome_text = outcome_text(p$outcomesModule %||% list()),
    Has_outcome_text = nchar(outcome_text(p$outcomesModule %||% list())) > 0,   # FALSE = record registers no outcome measures
    stringsAsFactors = FALSE)
}

st  <- read_studies(list.files(RAW_CT, pattern = "^chunk_\\d+\\.json$", full.names = TRUE))
ex  <- read_studies(file.path(RAW_CT, "expanded10.json"))
ct  <- do.call(rbind, lapply(st, extract))
cte <- do.call(rbind, lapply(ex, extract))
sp  <- read_studies(list.files(p_raw("ctgov_records_2026-11-15"), pattern = "^supp_chunk_\\d+\\.json$", full.names = TRUE))
cts <- do.call(rbind, lapply(sp, extract))
stopifnot(nrow(ct) == 277, !anyDuplicated(ct$NCT), nrow(cte) == 10, nrow(cts) == 203, !any(cts$NCT %in% c(ct$NCT, cte$NCT)))
saveRDS(ct, p_derived("ctgov_extract_277.rds"))
saveRDS(cte, p_derived("ctgov_extract_expanded10.rds"))
saveRDS(cts, p_derived("ctgov_extract_supplementary203.rds"))

# ---- 2. Reproduce the documented search -------------------------------------
read_hits <- function(dir) {
  files <- list.files(dir, pattern = "^page_\\d+\\.json$", full.names = TRUE)
  stopifnot(length(files) > 0)
  ids <- character(0); phase <- character(0); total <- NA
  for (f in files) {
    j <- fromJSON(f, simplifyVector = FALSE)
    if (!is.null(j$totalCount)) total <- j$totalCount
    for (s in j$studies) {
      id <- s$protocolSection$identificationModule$nctId
      ids <- c(ids, id)
      phase[id] <- paste(unlist(s$protocolSection$designModule$phases), collapse = "/")
    }
  }
  stopifnot(!anyDuplicated(ids))
  list(ids = ids, total = total, phase = phase)
}
orig <- read_hits(file.path(RAW_SEARCH, "original"))
expd <- read_hits(file.path(RAW_SEARCH, "expanded"))

v1   <- read.csv(p_raw("analysis_v1", "gbm_all_therapy_analysis_287.csv"), stringsAsFactors = FALSE, check.names = FALSE)
scr  <- read.csv(p_raw("analysis_v1", "gbm_all_therapy_screening_316.csv"), stringsAsFactors = FALSE, check.names = FALSE)
scr_ct  <- scr$NCT[grepl("^NCT", scr$NCT)]
incl_ct <- v1$NCT[grepl("^NCT", v1$NCT)]

phase_I_II <- names(orig$phase)[orig$phase == "PHASE1/PHASE2"]
phase_I_II_x <- names(expd$phase)[expd$phase == "PHASE1/PHASE2"]
recon <- data.frame(
  stage = c("Identified (original search)", "Excluded: phase I/II", "Screened (CT.gov records in matrix)",
            "Matrix CT.gov records recovered by search", "Included CT.gov trials recovered by search",
            "Identified (expanded-term search)", "Additional records from expanded terms"),
  n = c(length(orig$ids), length(phase_I_II), length(scr_ct),
        sum(scr_ct %in% orig$ids), sum(incl_ct %in% orig$ids),
        length(expd$ids), sum(!expd$ids %in% orig$ids)))
write.csv(recon, p_out("search_reconciliation.csv"), row.names = FALSE)

# Hard checks: the search must reproduce the cohort exactly.
stopifnot(orig$total == length(orig$ids))
stopifnot(setequal(setdiff(orig$ids, phase_I_II), scr_ct))       # every non-phase-I/II hit is a screened record
stopifnot(all(incl_ct %in% orig$ids))
stopifnot(setequal(setdiff(expd$ids, orig$ids), cte$NCT))
stopifnot(all(orig$ids %in% expd$ids))                              # the expanded query contains the original one
stopifnot(setequal(setdiff(expd$ids, phase_I_II_x), c(scr_ct, cte$NCT)))   # primary search: every non-phase-I/II hit is screened

rec("search_identified", length(orig$ids))
rec("search_phaseI_II_excluded", length(phase_I_II))
rec("search_screened_ctgov", length(scr_ct))
rec("search_included_ctgov_recovered", sum(incl_ct %in% orig$ids))
rec("search_expanded_additional", sum(!expd$ids %in% orig$ids))
rec("search_full_identified", length(expd$ids))
rec("search_full_phaseI_II_excluded", length(phase_I_II_x))
rec("search_full_screened", length(setdiff(expd$ids, phase_I_II_x)))
rec("search_full_additional_phaseI_II", sum(!phase_I_II_x %in% phase_I_II))
rec("last_first_posted_included", as.character(max(as.Date(ct$First_posted[ct$NCT %in% incl_ct]))))
# ---- 3. Supplementary search (15 Nov 2026): phase "Not Applicable" and the condition term "glioma" -------
supp <- read_hits(p_raw("search_2026-11-15", "supplementary"))
supp_new <- setdiff(supp$ids, c(orig$ids, expd$ids))
stopifnot(supp$total == length(supp$ids), setequal(supp_new, cts$NCT))
supp_p12 <- cts$NCT[vapply(sp[cts$NCT], function(s) paste(unlist(s$protocolSection$designModule$phases), collapse = "/"), "") == "PHASE1/PHASE2"]
rec("supp_identified", length(supp$ids)); rec("supp_already_retrieved", length(intersect(supp$ids, c(orig$ids, expd$ids))))
rec("supp_not_matched_again", sum(!expd$ids %in% supp$ids))   # 21 Oct records no longer returned on 15 Nov (kept, frozen)
rec("supp_new", length(supp_new)); rec("supp_phaseI_II", length(supp_p12)); rec("supp_screened", length(supp_new) - length(supp_p12))
rec("supp_new_phaseNA", sum(vapply(sp[cts$NCT], function(s) identical(unlist(s$protocolSection$designModule$phases), "NA"), TRUE)))
# ---- 4. Searches 3 and 4 (16 Nov 2026) ------------------------------------------------------------------
# Search 3 repeats search 2 with AREA[DesignAllocation]MISSING: records such as NCT00006353 (EORTC 26981/NCIC CE.3) carry
# no allocation field, so the randomized filter of searches 1 and 2 cannot retrieve them; whether each was randomized is
# read from the record text at screening (data/adjudication/allocation_missing_search_screening.csv). Search 4 repeats
# search 2 for phase 4 with allocation randomized or missing (data/adjudication/phase4_search_screening.csv).
RAW_CT3 <- p_raw("ctgov_records_2026-11-16")
s3r <- read_studies(list.files(RAW_CT3, pattern = "^alloc_chunk_\\d+\\.json$", full.names = TRUE))
s4r <- read_studies(file.path(RAW_CT3, "phase4_chunk_1.json"))
s3 <- read_hits(p_raw("search_2026-11-16", "allocation_missing")); s4 <- read_hits(p_raw("search_2026-11-16", "phase4"))
prev_ids <- unique(c(orig$ids, expd$ids, supp$ids))
stopifnot(s3$total == length(s3$ids), s4$total == length(s4$ids), setequal(names(s3r), s3$ids), setequal(names(s4r), s4$ids),
          !any(s3$ids %in% prev_ids), !any(s4$ids %in% c(prev_ids, s3$ids)), all(s4$phase == "PHASE4"))
ct34 <- do.call(rbind, lapply(c(s3r, s4r), extract))
stopifnot(nrow(ct34) == length(s3$ids) + length(s4$ids), !anyDuplicated(ct34$NCT))
saveRDS(ct34, p_derived("ctgov_extract_searches3_4.rds"))
s3_p12 <- sum(s3$phase == "PHASE1/PHASE2"); s4_p12 <- sum(s4$phase == "PHASE1/PHASE2")
rec("s3_identified", length(s3$ids)); rec("s3_already_retrieved", sum(s3$ids %in% prev_ids))
rec("s3_phaseI_II", s3_p12); rec("s3_screened", length(s3$ids) - s3_p12)
rec("s4_identified", length(s4$ids)); rec("s4_already_retrieved", sum(s4$ids %in% c(prev_ids, s3$ids)))
rec("s4_phaseI_II", s4_p12); rec("s4_screened", length(s4$ids) - s4_p12)
# Totals over the four searches
rec("total_identified", length(expd$ids) + length(supp_new) + length(s3$ids) + length(s4$ids))
rec("total_phaseI_II", length(phase_I_II_x) + length(supp_p12) + s3_p12 + s4_p12)
rec("total_screened", length(setdiff(expd$ids, phase_I_II_x)) + length(supp_new) - length(supp_p12) + length(s3$ids) - s3_p12 + length(s4$ids) - s4_p12)
save_numbers(p_out("numbers_01_search.csv"))
cat("01_registry_records.R: OK — search reproduces", sum(incl_ct %in% orig$ids), "of", length(incl_ct), "included CT.gov trials\n")
