# =============================================================================
# 07_export_workbook.R — ONE readable Excel file with every trial and every decision.
# Written to "3 Current documents/Study data - all trials and decisions.xlsx".
# It is regenerated (overwritten) on every run, so it is never a separate version:
# do not edit it by hand — decisions are changed in data/adjudication/ and re-run.
# =============================================================================
source(here::here("R", "utils.R"))
suppressPackageStartupMessages(library(writexl))
out_file <- p_doc("Study data - all trials and decisions.xlsx")

d    <- load_trials()
prim <- select_cohort(d)
cmpf <- read.csv(p_adj("comparison_type.csv"), stringsAsFactors = FALSE)
hq   <- read.csv(p_adj("hrqol_instrument_check.csv"), stringsAsFactors = FALSE)
setm <- read.csv(p_adj("setting_manual.csv"), stringsAsFactors = FALSE)
intent <- read.csv(p_adj("intervention_intent.csv"), stringsAsFactors = FALSE)
nq   <- read.csv(p_adj("nco_measurement_quality.csv"), stringsAsFactors = FALSE)
pub  <- read.csv(p_adj("reporting_publication_check.csv"), stringsAsFactors = FALSE)
resv <- read.csv(p_adj("rater_disagreements_resolved.csv"), stringsAsFactors = FALSE)
ntr  <- read.csv(p_out("nco_trials_reporting.csv"), stringsAsFactors = FALSE)
hist <- read.csv(p_out("registration_history_all_trials.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
fnv  <- read.csv(p_adj("registration_first_named_version.csv"), stringsAsFactors = FALSE, na.strings = c("", "NA"))
ss   <- read.csv(p_adj("supplementary_search_screening.csv"), stringsAsFactors = FALSE, na.strings = "")
sc   <- read.csv(p_adj("supplementary_trials_coding.csv"), stringsAsFactors = FALSE)
xc   <- read.csv(p_adj("expanded_trials_coding.csv"), stringsAsFactors = FALSE)
xs   <- read.csv(p_adj("expanded_search_screening.csv"), stringsAsFactors = FALSE)
nc   <- read.csv(p_adj("search3_search4_trials_coding.csv"), stringsAsFactors = FALSE)
s3s  <- read.csv(p_adj("allocation_missing_search_screening.csv"), stringsAsFactors = FALSE, na.strings = "")
s4s  <- read.csv(p_adj("phase4_search_screening.csv"), stringsAsFactors = FALSE, na.strings = "")
sw   <- read.csv(p_adj("schedule_window_rule.csv"), stringsAsFactors = FALSE)
lab_primary <- sprintf("In primary analysis (%d)", nrow(prim))
yn <- function(x) ifelse(is.na(x), "", ifelse(x == 1, "Yes", "No"))

trials <- data.frame(
  `Trial ID` = d$NCT, Title = d$Brief_Title, `Study start year` = d$Year, Phase = as.character(d$Phase),
  Sponsor = as.character(d$Sponsor_Class), `Lead sponsor (registry)` = d$Lead_sponsor, `Lead sponsor class (registry)` = d$Lead_sponsor_class_registry,
  Registry = as.character(d$Registry_Source), `Retrieved by` = c(original = "Search 1, two core terms", `expanded only` = "Search 1, additional terms only", supplementary = "Search 2 only (phase not applicable or the term glioma)",
                    `allocation missing` = "Search 3 only (no allocation field; randomization read from the record text)", `phase 4` = "Search 4 only (phase 4)")[d$Search_terms],
  `Registered outcome measures present` = ifelse(is.na(d$Has_outcome_text), "", ifelse(d$Has_outcome_text, "Yes", "No")),
  `Treatment setting` = d$Setting, `Age group` = d$Age_group, `Antitumor intent` = d$Antitumor_intent,
  primary_flag = ifelse(d$NCT %in% prim$NCT, "Yes", "No"),
  `Radiation-containing` = yn(d$Radiation), Modalities = d$Modality,
  `What the randomization compares: surgery` = d$Surgical_comparison, `What the randomization compares: radiotherapy` = d$RT_comparison,
  `Cognitive outcome registered (any)` = yn(d$NCO), `Cognitive outcome with named instrument` = yn(d$NCO_strict),
  `Cognitive outcome position` = ifelse(d$NCO == 1, d$NCO_Designation, ""), `Cognitive instruments` = ifelse(d$NCO == 1, d$NCO_Instruments, ""),
  `Cognitive instrument type` = ifelse(is.na(d$NCO_instrument_class), "", d$NCO_instrument_class),
  `Cognitive testing schedule prespecified` = ifelse(is.na(d$NCO_schedule), "", d$NCO_schedule),
  `QoL outcome registered (any)` = yn(d$HRQoL), `QoL with named questionnaire (primary definition)` = yn(d$HRQoL_named),
  `QoL instruments` = ifelse(d$HRQoL %in% 1, d$HRQoL_Instruments, ""),
  `Cognition reporting due` = ifelse(is.na(d$Reporting_due), "", ifelse(d$Reporting_due, "Yes", "No")),
  `Cognition reporting status` = ifelse(is.na(d$Reporting_status), "", d$Reporting_status),
  `Cognitive instrument first registered (primary analysis)` = ifelse(is.na(ntr$Registration_timing[match(d$NCT, ntr$NCT)]), "", ntr$Registration_timing[match(d$NCT, ntr$NCT)]),
  `Registered before study start (primary analysis)` = ifelse(is.na(ntr$Prospective_registration[match(d$NCT, ntr$NCT)]), "", ntr$Prospective_registration[match(d$NCT, ntr$NCT)]),
  check.names = FALSE, stringsAsFactors = FALSE)
names(trials)[names(trials) == "primary_flag"] <- lab_primary

title_of <- function(id) d$Brief_Title[match(id, d$NCT)]
comparisons <- data.frame(`Trial ID` = cmpf$NCT, Title = title_of(cmpf$NCT),
  `Surgery compared?` = cmpf$Surgical_comparison, `Radiotherapy compared?` = cmpf$RT_comparison,
  `What is randomized (from the registry arms)` = cmpf$Randomized_contrast,
  `Cognitive outcome (named instrument)` = yn(d$NCO_strict[match(cmpf$NCT, d$NCT)]),
  check.names = FALSE, stringsAsFactors = FALSE)
comparisons <- comparisons[order(comparisons[["Surgery compared?"]] == "No", comparisons[["Trial ID"]]), ]

decisions <- rbind(
  data.frame(Topic = "Treatment setting (manual)", `Trial ID` = setm$NCT, Decision = setm$Setting, Evidence = setm$Basis, check.names = FALSE),
  data.frame(Topic = "Symptom-directed trial (excluded from primary)", `Trial ID` = intent$NCT, Decision = "Not antitumor", Evidence = intent$Randomized_comparison, check.names = FALSE),
  data.frame(Topic = "QoL questionnaire check", `Trial ID` = hq$NCT, Decision = paste0(hq$HRQoL_submitted, " -> ", hq$HRQoL_named, " (", hq$Category, ")"), Evidence = hq$Registered_text_evidence, check.names = FALSE),
  data.frame(Topic = "Cognitive instrument type", `Trial ID` = nq$NCT, Decision = paste0(nq$Instrument_class, "; schedule: ", nq$Schedule_prespecified), Evidence = nq$Registered_cognitive_outcome, check.names = FALSE),
  data.frame(Topic = "Cognition reporting (publication check)", `Trial ID` = pub$NCT, Decision = pub$Publication_status, Evidence = paste(pub$Source, pub$Note), check.names = FALSE),
  data.frame(Topic = "Registry history (first version naming a cognitive instrument, up to the analyzed record)", `Trial ID` = hist$NCT,
             Decision = ifelse(!hist$Ever_named, "no named cognitive instrument in any version",
                               paste0("version ", hist$First_named_version, " (", hist$First_named_date, "); start ", hist$Start_date,
                                      ifelse(nchar(hist$Start_date) == 7, " (month only)", ""), "; ", hist$Registration,
                                      ifelse(hist$Removed, "; instrument later removed", ""))),
             Evidence = "", check.names = FALSE),
  data.frame(Topic = "Registry history: text of the first version naming a cognitive instrument (read by hand)", `Trial ID` = fnv$NCT,
             Decision = ifelse(fnv$Valid_match == "Yes", paste0(fnv$Instrument_class_first_named, "; schedule: ", fnv$Schedule_first_named), "Not a cognitive instrument"),
             Evidence = fnv$Basis, check.names = FALSE),
  data.frame(Topic = "Search 2 record (eligibility and coding)", `Trial ID` = ss$NCT,
             Decision = ifelse(ss$Eligible == "Yes", "Eligible", paste("Excluded:", ss$Exclusion_reason)),
             Evidence = ifelse(ss$NCT %in% sc$NCT, sc$Evidence[match(ss$NCT, sc$NCT)], ifelse(is.na(ss$Note), "", ss$Note)), check.names = FALSE),
  data.frame(Topic = "Full-search record (eligibility and coding)", `Trial ID` = xs$NCT,
             Decision = ifelse(xs$Eligible == "Yes", "Eligible", paste("Excluded:", xs$Exclusion_reason)),
             Evidence = ifelse(xs$NCT %in% xc$NCT, xc$Evidence[match(xs$NCT, xc$NCT)], xs$Note), check.names = FALSE),
  data.frame(Topic = "Search 3 record (no allocation field): eligibility", `Trial ID` = s3s$NCT,
             Decision = ifelse(s3s$Eligible == "Yes", "Eligible", paste("Excluded:", s3s$Exclusion_reason)),
             Evidence = ifelse(s3s$NCT %in% nc$NCT, paste(nc$Evidence[match(s3s$NCT, nc$NCT)], "|", s3s$Randomization_evidence), s3s$Randomization_evidence), check.names = FALSE),
  data.frame(Topic = "Search 4 record (phase 4): eligibility", `Trial ID` = s4s$NCT,
             Decision = ifelse(s4s$Eligible == "Yes", "Eligible", paste("Excluded:", s4s$Exclusion_reason)),
             Evidence = ifelse(s4s$NCT %in% nc$NCT, nc$Evidence[match(s4s$NCT, nc$NCT)], ifelse(is.na(s4s$Note), "", s4s$Note)), check.names = FALSE),
  data.frame(Topic = "Schedule written as a time window (strict-rule sensitivity analysis)", `Trial ID` = sw$NCT,
             Decision = paste0(sw$Record, ": window rule ", sw$Window_rule, ", strict rule ", sw$Strict_rule), Evidence = paste(sw$Registered_time_frame, "-", sw$Reason), check.names = FALSE),
  data.frame(Topic = "Second-rater disagreement", `Trial ID` = resv$NCT, Decision = paste0(resv$Item, ": kept ", resv$Resolution), Evidence = resv$Reason, check.names = FALSE))
decisions$Title <- title_of(decisions[["Trial ID"]])
decisions <- decisions[, c("Topic", "Trial ID", "Title", "Decision", "Evidence")]

numf <- list.files(p_out(), pattern = "^numbers_.*\\.csv$", full.names = TRUE)
nums <- do.call(rbind, lapply(numf, function(f) { x <- read.csv(f, stringsAsFactors = FALSE); x$file <- basename(f); x }))
key_numbers <- data.frame(`Result (internal name)` = nums$key, Value = nums$shown, Source = nums$file, check.names = FALSE)

readme <- data.frame(`How to read this file` = c(
  "One file with every trial and every decision for the GBM neurocognitive paper.",
  "It is rebuilt automatically each time the analysis runs (Rscript run_all.R). Do not edit it; it will be overwritten.",
  paste0("Sheet 'All trials': the ", nrow(d), " records, one row each, with every variable. Filter '", lab_primary, "' = Yes for the main analysis."),
  "Sheet 'Comparisons': trials where surgery, a neurosurgically delivered therapy or radiotherapy is randomized, with what is randomized.",
  "Sheet 'Decisions and evidence': every judgment made by hand, with the registry text it is based on.",
  "Sheet 'Key numbers': every number the manuscript may use, exactly as calculated.",
  "Sheet 'Changed registrations': the trials that deleted a cognitive instrument or named one after the first registered version, and what was found in registries and publications (manuscript Table 2).",
  "Sheet 'Publication check': completed phase III, surgical or radiotherapy trials with no cognitive instrument in the analyzed record, and whether their publications report cognitive testing (Online Resource 1, Table S8).",
  "Sheet 'Search 5 screening': the completeness search with general brain tumor terms; every record that named a glioma term, with the screening decision.",
  "Tables 1-2 and Figures 1-3 are made by R/08_tables_figures.R; the figures are in the folder 'Figures' next to this file.",
  paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M %Z"))), check.names = FALSE)

dir.create(dirname(out_file), showWarnings = FALSE)
chg_x <- read.csv(p_adj("registration_change_followthrough.csv"), stringsAsFactors = FALSE, check.names = FALSE)
pubchk_x <- read.csv(p_adj("unregistered_cognition_check.csv"), stringsAsFactors = FALSE, check.names = FALSE)
s5_x <- read.csv(p_adj("search5_completeness_2026-12-01/screening.csv"), stringsAsFactors = FALSE, check.names = FALSE)
write_xlsx(list(`Read me` = readme, `All trials` = trials, `Comparisons` = comparisons,
                `Decisions and evidence` = decisions, `Changed registrations` = chg_x, `Publication check` = pubchk_x,
                `Search 5 screening` = s5_x, `Key numbers` = key_numbers), out_file)
stopifnot(nrow(trials) == 287 + nrow(xc) + nrow(sc) + nrow(nc), sum(d$Search_terms == "supplementary") == nrow(sc),
          sum(d$Search_terms %in% c("allocation missing", "phase 4")) == nrow(nc))
cat("07_export_workbook.R: OK — wrote", out_file, "\n")
