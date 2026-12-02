# =============================================================================
# 02_build_trials.R
# Builds the trial-level analysis file (data/derived/trials.csv) from:
#   - the coded dataset for the records retrieved by the two-term search (data/raw/analysis_v1, 287 records), unchanged
#   - the coding of the eligible records retrieved only by the full search terms (data/adjudication/expanded_trials_coding.csv),
#     only by search 2 (supplementary_trials_coding.csv) and only by searches 3 and 4 (search3_search4_trials_coding.csv)
#   - frozen registry fields (from 01_registry_records.R)
#   - documented manual adjudications (data/adjudication/*.csv)
# Every derived variable is either computed by a written rule below or read from an adjudication file that records
# the evidence for each decision.
# =============================================================================
source(here::here("R", "utils.R"))

v1  <- read.csv(p_raw("analysis_v1", "gbm_all_therapy_analysis_287.csv"), stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA"))
xc  <- read.csv(p_adj("expanded_trials_coding.csv"), stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA"))
xs  <- read.csv(p_adj("expanded_search_screening.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
stopifnot(nrow(v1) == 287, !anyDuplicated(v1$NCT), identical(names(xc), c(names(v1), "Evidence")), !any(xc$NCT %in% v1$NCT))
# the coding file and the screening file must agree on every eligible record
stopifnot(setequal(xc$NCT, xs$NCT[xs$Eligible == "Yes"]))
xs1 <- xs[match(xc$NCT, xs$NCT), ]
stopifnot(identical(xs1$Phase, xc$Phase), identical(xs1$Sponsor_Class, xc$Sponsor_Class), identical(xs1$Radiation, xc$Radiation),
          identical(xs1$NCO, xc$NCO), identical(xs1$NCO_strict, xc$NCO_strict), identical(xs1$HRQoL, xc$HRQoL))
# eligible records retrieved only by the 15 Nov 2026 supplementary search
sc  <- read.csv(p_adj("supplementary_trials_coding.csv"), stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA"))
ss  <- read.csv(p_adj("supplementary_search_screening.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
stopifnot(identical(names(sc), names(xc)), setequal(sc$NCT, ss$NCT[ss$Eligible == "Yes"]), !any(sc$NCT %in% c(v1$NCT, xc$NCT)),
          all(ss$Eligible == "Yes" | !is.na(ss$Exclusion_category)))
# eligible records retrieved only by search 3 (no allocation field) or search 4 (phase 4), 16 Nov 2026
nc  <- read.csv(p_adj("search3_search4_trials_coding.csv"), stringsAsFactors = FALSE, check.names = FALSE, na.strings = c("", "NA"))
s3s <- read.csv(p_adj("allocation_missing_search_screening.csv"), stringsAsFactors = FALSE, na.strings = "")
s4s <- read.csv(p_adj("phase4_search_screening.csv"), stringsAsFactors = FALSE, na.strings = "")
stopifnot(identical(names(nc), c(names(xc), "Search")), all(nc$Search %in% c("allocation missing", "phase 4")),
          setequal(nc$NCT[nc$Search == "allocation missing"], s3s$NCT[s3s$Eligible == "Yes"]),
          setequal(nc$NCT[nc$Search == "phase 4"], s4s$NCT[s4s$Eligible == "Yes"]),
          !any(nc$NCT %in% c(v1$NCT, xc$NCT, sc$NCT)), all(nc$Phase[nc$Search == "phase 4"] == "PHASE4"),
          all(c(s3s$Eligible, s4s$Eligible) == "Yes" | !is.na(c(s3s$Exclusion_category, s4s$Exclusion_category))))
v1$Search_terms <- "original"; xc$Search_terms <- "expanded only"; sc$Search_terms <- "supplementary"; nc$Search_terms <- nc$Search
base <- rbind(v1, xc[, names(v1)], sc[, names(v1)], nc[, names(v1)])
ct  <- rbind(readRDS(p_derived("ctgov_extract_277.rds")), readRDS(p_derived("ctgov_extract_expanded10.rds")),
             readRDS(p_derived("ctgov_extract_supplementary203.rds")), readRDS(p_derived("ctgov_extract_searches3_4.rds")))
d <- merge(base, ct, by = "NCT", all.x = TRUE, sort = FALSE)
d <- d[match(base$NCT, d$NCT), ]
stopifnot(sum(!is.na(d$Outcome_text)) == 277 + nrow(xc) + nrow(sc) + nrow(nc))

# ---- 0. Lead-sponsor class follows the registry's lead-sponsor class by a fixed rule ------------
# INDUSTRY -> industry; NIH, NETWORK, OTHER_GOV, FED -> government or cooperative group; OTHER -> academic or
# investigator-initiated. Cooperative groups registered by their lead organisation as OTHER (e.g., NRG Oncology,
# Alliance) are therefore academic under this rule.
SPONSOR_RULE <- c(INDUSTRY = "Industry", NIH = "Government/Cooperative Group", NETWORK = "Government/Cooperative Group",
                  OTHER_GOV = "Government/Cooperative Group", FED = "Government/Cooperative Group", OTHER = "Academic/Investigator-Initiated")
ctg <- grepl("^NCT", d$NCT)
stopifnot(!anyNA(d$Lead_sponsor_class_registry[ctg]), all(d$Lead_sponsor_class_registry[ctg] %in% names(SPONSOR_RULE)))
bad <- d$NCT[ctg][unname(SPONSOR_RULE[d$Lead_sponsor_class_registry[ctg]]) != d$Sponsor_Class[ctg]]
if (length(bad)) stop("Sponsor class does not follow the registry lead-sponsor class for: ", paste(bad, collapse = ", "))

# ---- 1. Treatment setting: written rule, then documented manual adjudication ---------
REC_RX <- "\\b(recurren\\w*|relaps\\w*|progressi(ve|on)\\b|refractory|second[- ]line|re-?irradiat\\w*|salvage|previously treated|after failure|first recurrence)"
NEW_RX <- paste0("\\b(newly[- ]diagnosed|new(ly)? diagnosis|first[- ]line|de novo|untreated|primary (treatment|therapy)|",
                 "initial (treatment|therapy)|adjuvant|post-?operative|after (surgery|resection)|following (surgery|resection)|",
                 "concurrent (chemo)?radio|chemoradio\\w*|standard (radio|chemoradio)|radiotherapy plus|stupp)")
classify <- function(txt) {
  r <- grepl(REC_RX, txt, ignore.case = TRUE, perl = TRUE)
  n <- grepl(NEW_RX, txt, ignore.case = TRUE, perl = TRUE)
  ifelse(r & n, "mixed", ifelse(r, "recurrent", ifelse(n, "newly", NA_character_)))
}
title_txt <- ifelse(is.na(d$Brief_title_reg), d$Brief_Title, paste(d$Brief_title_reg, d$Official_title))
incl_txt  <- vapply(strsplit(ifelse(is.na(d$Eligibility_text), "", d$Eligibility_text), "(?i)exclusion criteria", perl = TRUE),
                    function(x) if (length(x)) substr(x[1], 1, 1500) else "", "")
rule <- classify(title_txt); src <- ifelse(is.na(rule), NA, "title")
x <- classify(ifelse(is.na(d$Conditions_keywords), "", d$Conditions_keywords)); src[is.na(rule) & !is.na(x)] <- "conditions"; rule[is.na(rule)] <- x[is.na(rule)]
x <- classify(incl_txt);              src[is.na(rule) & !is.na(x)] <- "inclusion";  rule[is.na(rule)] <- x[is.na(rule)]
src[is.na(src)] <- "none"

man <- read.csv(p_adj("setting_manual.csv"), stringsAsFactors = FALSE)
stopifnot(!anyDuplicated(man$NCT), all(man$NCT %in% d$NCT), all(man$Setting %in% c("newly", "recurrent", "mixed", "unclear")))
needs_manual <- src != "title" | is.na(rule) | rule == "mixed" | !grepl("^NCT", d$NCT)
missing_manual <- d$NCT[needs_manual & !d$NCT %in% man$NCT]
if (length(missing_manual)) stop("Setting needs manual adjudication for: ", paste(missing_manual, collapse = ", "))
d$Setting_rule   <- rule
d$Setting        <- ifelse(d$NCT %in% man$NCT, man$Setting[match(d$NCT, man$NCT)], rule)
d$Setting_method <- ifelse(d$NCT %in% man$NCT, "manual (see setting_manual.csv)", paste0("rule: ", src))
stopifnot(!anyNA(d$Setting))

# ---- 2. Age group from registered age limits (pediatric-only = maximum age <= 21) ------
d$Age_group <- ifelse(!is.na(d$Max_age) & d$Max_age <= 21, "pediatric",
               ifelse(!is.na(d$Min_age) & d$Min_age >= 18, "adult",
               ifelse(!is.na(d$Min_age), "adult+pediatric", "not stated")))
d$Age_group[!grepl("^NCT", d$NCT)] <- "adult"   # all 10 international-only records are adult trials (titles/protocols)
# Note: "pediatric" = maximum eligible age 21 years or younger (the upper age limit of pediatric oncology trials);
# every such trial in this dataset that states a minimum age admits children from age 3 years or younger
# (checked in 04_secondary_sensitivity.R).

# ---- 3. Intervention intent (antitumor vs symptom/toxicity-directed) -----------------
intent <- read.csv(p_adj("intervention_intent.csv"), stringsAsFactors = FALSE)
stopifnot(all(intent$NCT %in% d$NCT), all(intent$Antitumor_intent == "No"))
d$Antitumor_intent <- ifelse(d$NCT %in% intent$NCT, "No", "Yes")

# ---- 4. NCO measurement quality (every trial with any registered cognitive outcome) -----------
q <- read.csv(p_adj("nco_measurement_quality.csv"), stringsAsFactors = FALSE)
stopifnot(setequal(q$NCT, d$NCT[d$NCO == 1]),
          all(q$Instrument_class %in% c("formal test or battery", "screening instrument only", "domain named, no instrument")),
          all(q$Schedule_prespecified %in% c("Yes", "No")))
d$NCO_instrument_class <- q$Instrument_class[match(d$NCT, q$NCT)]
d$NCO_schedule         <- q$Schedule_prespecified[match(d$NCT, q$NCT)]
# Instrument names corrected against the full registered text (data/adjudication/nco_instrument_corrections.csv)
ic <- read.csv(p_adj("nco_instrument_corrections.csv"), stringsAsFactors = FALSE)
stopifnot(all(ic$NCT %in% d$NCT), identical(ic$NCO_Instruments_submitted, d$NCO_Instruments[match(ic$NCT, d$NCT)]))
d$NCO_Instruments[match(ic$NCT, d$NCT)] <- ic$NCO_Instruments_corrected
# Consistency with the submitted dataset: instrument-confirmed NCO = NCO minus "domain named, no instrument"
stopifnot(identical(as.integer(d$NCO == 1 & d$NCO_instrument_class %in% c("formal test or battery", "screening instrument only")),
                    as.integer(d$NCO_strict)))

# ---- 4a. HRQoL with the named-instrument rule (same strictness as instrument-confirmed NCO) ----
hq <- read.csv(p_adj("hrqol_instrument_check.csv"), stringsAsFactors = FALSE)
stopifnot(!anyDuplicated(hq$NCT), all(hq$NCT %in% d$NCT))
stopifnot(identical(as.integer(hq$HRQoL_submitted), as.integer(d$HRQoL[match(hq$NCT, d$NCT)])))   # file matches the data it corrects
d$HRQoL_named <- d$HRQoL
d$HRQoL_named[match(hq$NCT, d$NCT)] <- hq$HRQoL_named

# ---- 4b. What the randomized comparison tests (neurosurgical / radiotherapy) -------
cmpf <- read.csv(p_adj("comparison_type.csv"), stringsAsFactors = FALSE)
stopifnot(!anyDuplicated(cmpf$NCT), all(cmpf$NCT %in% d$NCT),
          all(cmpf$Surgical_comparison %in% c("No", "technique", "neurosurgical delivery", "unclear")),
          all(cmpf$RT_comparison %in% c("Yes", "No")))
d$Surgical_comparison <- ifelse(d$NCT %in% cmpf$NCT, cmpf$Surgical_comparison[match(d$NCT, cmpf$NCT)], "No")
d$RT_comparison       <- ifelse(d$NCT %in% cmpf$NCT, cmpf$RT_comparison[match(d$NCT, cmpf$NCT)], "No")
# A randomized radiotherapy contrast implies a radiation-containing regimen in the submitted dataset
bad <- d$NCT[d$RT_comparison == "Yes" & d$Radiation != 1]
if (length(bad)) message("Note: RT comparison but Radiation=0 in submitted dataset: ", paste(bad, collapse = ", "))

# ---- 5. Reporting status for NCO trials -------------------------------------------
# Due to report only when completion is confirmed: status COMPLETED or TERMINATED and an ACTUAL primary completion
# date at least 2 years before the data lock. Trials whose registered (estimated) completion date has passed but whose
# completion is not confirmed (status UNKNOWN or still active) are reported separately, not counted as due.
pc <- d$Primary_completion
pc_date <- as.Date(ifelse(nchar(pc) == 7, paste0(pc, "-28"), pc))   # YYYY-MM -> late in month (conservative)
confirmed <- d$Overall_status %in% c("COMPLETED", "TERMINATED") & d$Primary_completion_type %in% "ACTUAL"
d$Completion_confirmed <- ifelse(d$NCO != 1, NA, confirmed)
d$Reporting_due <- ifelse(d$NCO != 1, NA, confirmed & !is.na(pc_date) & pc_date < CONFIG$reporting_due_before)
d$Completion_unconfirmed_past <- ifelse(d$NCO != 1, NA, !confirmed & !is.na(pc_date) & pc_date < CONFIG$reporting_due_before)
# older records carry no completion-date type; they count as due when completed or terminated before the cutoff
old <- d$NCO %in% 1 & is.na(d$Primary_completion_type) & d$Overall_status %in% c("COMPLETED", "TERMINATED") &
       (is.na(pc_date) | pc_date < CONFIG$reporting_due_before)
d$Reporting_due[old] <- TRUE; d$Completion_unconfirmed_past[old] <- FALSE
pub <- read.csv(p_adj("reporting_publication_check.csv"), stringsAsFactors = FALSE)
d$Reporting_status <- NA_character_
due <- which(d$Reporting_due %in% TRUE)
d$Reporting_status[due] <- ifelse(d$Posted_cognitive_results[due] %in% TRUE, "registry results posted",
                                  pub$Publication_status[match(d$NCT[due], pub$NCT)])
if (anyNA(d$Reporting_status[due])) { write.csv(d[due[is.na(d$Reporting_status[due])], c("NCT","NCO_instrument_class","Overall_status","Primary_completion")], p_out("missing_reporting.csv")); stop("Due trial without reporting status: ", paste(d$NCT[due][is.na(d$Reporting_status[due])], collapse = ", ")) }
stopifnot(all(pub$NCT[pub$Publication_status != "completion not confirmed"] %in% d$NCT[due]))

# ---- 6. Save ------------------------------------------------------------------
keep <- c(names(v1), "Lead_sponsor", "Lead_sponsor_class_registry", "Start_date", "Has_outcome_text", "Primary_completion_type", "Last_update_posted",
          "Completion_confirmed", "Completion_unconfirmed_past", "Setting", "Setting_method", "Setting_rule", "Age_group", "Min_age", "Max_age", "Antitumor_intent",
          "Primary_purpose", "Overall_status", "First_posted", "Primary_completion", "Has_results", "Posted_cognitive_results",
          "NCO_instrument_class", "NCO_schedule", "Surgical_comparison", "RT_comparison", "HRQoL_named", "Reporting_due", "Reporting_status")
write.csv(d[, keep], p_derived("trials.csv"), row.names = FALSE)
cat("02_build_trials.R: OK —", nrow(d), "trials;", sum(d$NCT %in% man$NCT), "settings adjudicated manually;",
    sum(d$Antitumor_intent == "No"), "symptom-directed;", sum(d$Age_group == "pediatric"), "pediatric-only\n")
