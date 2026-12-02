# =============================================================================
# 06_interrater_agreement.R — agreement between the first rater (M.A.K.) and the independent second
# rater (W.M.). Form 1 (search 1) is described here; form 2 (searches 2 to 4) at the end of the file.
# Form 1: a blinded sample of 94 records: a random 30% of the 287 records retrieved by the
# two-term search (seed 20261021) plus the eligible records retrieved only by the full search terms
# that were available when the form was built.
# Prespecified rules:
#   * NCO is compared on the instrument-confirmed definition; "Unsure" counts as "No"
#     (an outcome without a named instrument cannot be instrument-confirmed).
#   * HRQoL is compared on the named-instrument rule; records either rater marked
#     "Not classifiable" are excluded from the HRQoL comparison.
#   * Disagreements are resolved by discussion; resolutions are recorded in
#     data/adjudication/rater_disagreements_resolved.csv.
# =============================================================================
source(here::here("R", "utils.R"))
form_path <- p_doc("Second rater form - completed by Dr Man.xlsx")   # form 1 (search 1)
if (!file.exists(form_path)) {
  cat("06_interrater_agreement.R: waiting — put the completed form at", form_path, "\n")
} else {
  suppressPackageStartupMessages(library(readxl))
  r2 <- as.data.frame(read_excel(form_path, sheet = "Rating"))
  stopifnot(nrow(r2) == 94, !anyDuplicated(r2[["Trial ID"]]))
  blank <- is.na(r2[["NCO (Yes/No/Unsure)"]]) | is.na(r2[["HRQoL (Yes/No/Not classifiable)"]]) |
           is.na(r2[["Treatment setting"]]) | is.na(r2[["Antitumor intent (Yes/No)"]])
  if (any(blank)) stop("Form incomplete for: ", paste(r2[["Trial ID"]][blank], collapse = ", "))

  # First-rater codes from the analysis file
  tr <- load_trials()
  set3 <- function(s) ifelse(s %in% c("newly", "recurrent"), s, "mixed/unclear")
  r1 <- data.frame(NCT = tr$NCT, nco = tr$NCO_strict, hrqol = tr$HRQoL_named, setting = set3(tr$Setting), antitumor = tr$Antitumor_intent)
  r1 <- r1[match(r2[["Trial ID"]], r1$NCT), ]
  stopifnot(!anyNA(r1$NCT))
  rec("rater_sample_original", sum(tr$Search_terms[match(r2[["Trial ID"]], tr$NCT)] == "original"))
  rec("rater_sample_expanded", sum(tr$Search_terms[match(r2[["Trial ID"]], tr$NCT)] == "expanded only"))
  rec("rater_expanded_not_in_sample", sum(tr$Search_terms == "expanded only" & !tr$NCT %in% r2[["Trial ID"]]))

  r2_nco   <- as.integer(r2[["NCO (Yes/No/Unsure)"]] == "Yes")
  r2_hrqol <- c(Yes = 1L, No = 0L, "Not classifiable" = NA_integer_)[r2[["HRQoL (Yes/No/Not classifiable)"]]]
  r2_set   <- c("Newly diagnosed" = "newly", "Recurrent/progressive" = "recurrent", "Mixed" = "mixed/unclear", "Unclear" = "mixed/unclear")[r2[["Treatment setting"]]]
  stopifnot(!anyNA(r2_set))

  res <- list(nco = cohen_kappa(r1$nco, r2_nco), hrqol = cohen_kappa(r1$hrqol, r2_hrqol),
              setting = cohen_kappa(r1$setting, r2_set), antitumor = cohen_kappa(r1$antitumor, r2[["Antitumor intent (Yes/No)"]]))
  for (nm in names(res)) {
    k <- res[[nm]]
    rec(paste0("kappa_", nm), k[["kappa"]], 2); rec(paste0("kappa_", nm, "_lo"), k[["lo"]], 2); rec(paste0("kappa_", nm, "_hi"), k[["hi"]], 2)
    rec(paste0("agree_", nm, "_pct"), 100 * k[["agreement"]], 1); rec(paste0("kappa_", nm, "_n"), k[["n"]])
  }
  rec("rater_sample_N", nrow(r2)); rec("rater_unsure_nco", sum(r2[["NCO (Yes/No/Unsure)"]] == "Unsure"))
  rec("rater_nco_pos_r1", sum(r1$nco == 1)); rec("rater_nco_pos_r2", sum(r2_nco == 1)); rec("rater_nco_pos_both", sum(r1$nco == 1 & r2_nco == 1))
  rec("rater_hrqol_pos_r1", sum(r1$hrqol == 1 & !is.na(r2_hrqol), na.rm = TRUE)); rec("rater_hrqol_pos_both", sum(r1$hrqol == 1 & r2_hrqol == 1, na.rm = TRUE))
  # HRQoL agreement against the first rater's initial codes (any quality-of-life outcome), the agreement reported
  r1_hq_orig <- setNames(tr$HRQoL, tr$NCT)[r2[["Trial ID"]]]
  ko <- cohen_kappa(r1_hq_orig, r2_hrqol)
  rec("kappa_hrqol_orig", ko[["kappa"]], 2); rec("kappa_hrqol_orig_lo", ko[["lo"]], 2); rec("kappa_hrqol_orig_hi", ko[["hi"]], 2)
  rec("agree_hrqol_orig_pct", 100 * ko[["agreement"]], 1); rec("kappa_hrqol_orig_n", ko[["n"]])
  rec("agree_hrqol_orig_n", round(ko[["agreement"]] * ko[["n"]]))
  rec("rater_hrqol_not_classifiable", sum(is.na(r2_hrqol)))
  rec("rater_hrqol_r1_na", sum(is.na(r1$hrqol))); rec("rater_hrqol_either_na", sum(is.na(r1$hrqol) | is.na(r2_hrqol)))

  dis <- data.frame(NCT = r2[["Trial ID"]],
                    item = NA_character_, r1 = NA_character_, r2 = NA_character_, comment_r2 = r2[["Comments"]])
  out <- list()
  add <- function(item, a, b) { i <- which(!is.na(a) & !is.na(b) & a != b); if (length(i)) out[[length(out) + 1]] <<- data.frame(NCT = r2[["Trial ID"]][i], item = item, r1 = a[i], r2 = b[i], comment_r2 = r2[["Comments"]][i]) }
  add("NCO", r1$nco, r2_nco); add("HRQoL", r1$hrqol, r2_hrqol); add("Setting", r1$setting, r2_set); add("Antitumor", r1$antitumor, r2[["Antitumor intent (Yes/No)"]])
  dis <- if (length(out)) do.call(rbind, out) else dis[0, ]
  write.csv(dis, p_out("rater_disagreements.csv"), row.names = FALSE)
  resolved <- read.csv(p_adj("rater_disagreements_resolved.csv"), stringsAsFactors = FALSE)
  unresolved <- setdiff(paste(dis$NCT, dis$item), paste(resolved$NCT, resolved$Item))
  if (length(unresolved)) stop("Unresolved rater disagreements: ", paste(unresolved, collapse = "; "))
  rec("rater_disagreements", nrow(dis))

  # ---- Second form: searches 2 to 4 (Rating sheet 99 records; First registration sheet 49 trials) ----------------------
  # Rating sheet: every eligible trial of searches 2 to 4 (74 when the form was sent; NCT06831461 was excluded on
  # 16 Nov 2026 for its population, so agreement is reported on the 73 trials in the cohort and its one disagreement is
  # counted separately), a random 20 of the 68 non-antitumor exclusions of search 2 (seed 20261116) and the 5 antitumor-
  # intent exclusions of searches 3 and 4. First registration sheet: every trial in the cohort that named a cognitive
  # instrument in a registry version up to the analysed record. Agreement uses the first rater's INITIAL codes: the coded
  # value in the dataset, except where data/adjudication/rater_disagreements_resolved.csv records a different first-rater
  # code for this form (the code was changed at resolution); there the first rater's code before resolution is used.
  form2 <- p_doc("Second rater form - searches 2 to 4 - completed by Dr Man.xlsx")
  stopifnot(file.exists(form2))
  man2 <- read.csv(here::here("data", "second_rater", "search2to4_sample_manifest.csv"), stringsAsFactors = FALSE)
  man2 <- man2[order(man2$Sheet, man2$Order), ]
  q2 <- as.data.frame(read_excel(form2, sheet = "Rating")); f2 <- as.data.frame(read_excel(form2, sheet = "First registration"))
  col <- function(df, pat) { i <- grep(pat, names(df), fixed = TRUE); stopifnot(length(i) == 1); df[[i]] }
  stopifnot(identical(q2[["Trial ID"]], man2$NCT[man2$Sheet == "Rating"]), identical(f2[["Trial ID"]], man2$NCT[man2$Sheet == "First registration"]))
  pc <- select_cohort(tr)
  strat <- man2$Stratum[man2$Sheet == "Rating"]
  on_form_eligible <- grepl("^eligible", strat)
  in_cohort <- q2[["Trial ID"]] %in% pc$NCT
  stopifnot(all(in_cohort <= on_form_eligible), all(f2[["Trial ID"]] %in% pc$NCT))
  excl_after <- q2[["Trial ID"]][on_form_eligible & !in_cohort]
  scr <- do.call(rbind, lapply(c("supplementary_search_screening.csv", "allocation_missing_search_screening.csv", "phase4_search_screening.csv"),
                               function(f) read.csv(p_adj(f), stringsAsFactors = FALSE, na.strings = "")[, c("NCT", "Eligible", "Exclusion_category")]))
  stopifnot(all(excl_after %in% scr$NCT[scr$Eligible == "No"]))
  # comparison type as one label
  cmp_lab <- function(s, r) ifelse(s == "technique", ifelse(r == "Yes", "surgical technique + radiotherapy", "surgical technique"),
                            ifelse(s == "neurosurgical delivery", ifelse(r == "Yes", "neurosurgical delivery + radiotherapy", "neurosurgical delivery"),
                            ifelse(r == "Yes", "radiotherapy", "none")))
  CMP2 <- c("Surgical technique or extent" = "surgical technique", "Neurosurgically delivered therapy" = "neurosurgical delivery",
            "Radiotherapy" = "radiotherapy", "Surgical technique + radiotherapy" = "surgical technique + radiotherapy",
            "Neurosurgically delivered therapy + radiotherapy" = "neurosurgical delivery + radiotherapy", "None of these" = "none")
  ids <- q2[["Trial ID"]]; j <- match(ids, tr$NCT)
  # first-rater codes as coded in the dataset
  a <- data.frame(NCT = ids, nco = tr$NCO_strict[j], hrqol = tr$HRQoL_named[j], setting = set3(tr$Setting[j]),
                  antitumor = ifelse(!is.na(j), tr$Antitumor_intent[j],
                                     ifelse(scr$Exclusion_category[match(ids, scr$NCT)] %in% c("SUP", "DIA", "HSR"), "No", "Yes")),
                  cmp = cmp_lab(tr$Surgical_comparison[j], tr$RT_comparison[j]), stringsAsFactors = FALSE)
  fv2 <- read.csv(p_adj("registration_first_named_version.csv"), stringsAsFactors = FALSE)
  fa <- data.frame(NCT = f2[["Trial ID"]], cls = fv2$Instrument_class_first_named[match(f2[["Trial ID"]], fv2$NCT)],
                   sch = fv2$Schedule_first_named[match(f2[["Trial ID"]], fv2$NCT)], stringsAsFactors = FALSE)
  stopifnot(!anyNA(fa$cls), !anyNA(fa$sch))
  # second-rater codes
  b <- data.frame(NCT = ids, nco = as.integer(col(q2, "NCO (Yes/No/Unsure)") == "Yes"),
                  hrqol = c(Yes = 1L, No = 0L, "Not classifiable" = NA_integer_)[col(q2, "HRQoL (Yes/No/Not classifiable)")],
                  setting = unname(c("Newly diagnosed" = "newly", "Recurrent/progressive" = "recurrent", "Mixed" = "mixed/unclear", "Unclear" = "mixed/unclear")[col(q2, "Treatment setting")]),
                  antitumor = col(q2, "Antitumor intent (Yes/No)"), cmp = unname(CMP2[col(q2, "What is randomized")]), stringsAsFactors = FALSE)
  fb <- data.frame(NCT = f2[["Trial ID"]], cls = unname(c("Formal test or battery" = "formal test or battery", "Screening instrument only" = "screening instrument only")[col(f2, "Instrument class")]),
                   sch = col(f2, "Assessment schedule prespecified (Yes/No)"), stringsAsFactors = FALSE)
  stopifnot(!anyNA(b$setting), !anyNA(b$cmp), all(b$antitumor %in% c("Yes", "No")), !anyNA(fb$cls), all(fb$sch %in% c("Yes", "No")))
  # initial first-rater codes: undo the changes made at resolution
  res2 <- resolved[grepl("^Second form", resolved$Reason), ]
  ITEM <- c(NCO = "nco", HRQoL = "hrqol", Setting = "setting", Comparison = "cmp", First_class = "cls", First_schedule = "sch")
  stopifnot(all(res2$Item %in% names(ITEM)))
  for (i in seq_len(nrow(res2))) {
    it <- ITEM[[res2$Item[i]]]; tab <- if (it %in% c("cls", "sch")) "fa" else "a"
    x <- get(tab); k <- match(res2$NCT[i], x$NCT); stopifnot(!is.na(k))
    stopifnot(as.character(x[[it]][k]) == res2$Resolution[i])           # the dataset holds the resolved code
    x[[it]][k] <- if (it %in% c("nco", "hrqol")) as.integer(res2$First_rater[i]) else res2$First_rater[i]
    assign(tab, x)
  }
  rec("r2_rating_N", nrow(q2)); rec("r2_rating_eligible_on_form", sum(on_form_eligible)); rec("r2_rating_in_cohort", sum(in_cohort))
  rec("r2_excluded_after_rating", length(excl_after)); rec("r2_first_N", nrow(f2))
  rec("r2_rating_nonantitumor_sample", sum(grepl("^non-antitumor", strat))); rec("r2_rating_exclusions_s34", sum(grepl("^exclusion", strat)))
  rec("r2_unsure_nco", sum(col(q2, "NCO (Yes/No/Unsure)")[in_cohort] == "Unsure"))
  rec("r2_nco_pos_r1", sum(a$nco[in_cohort] == 1)); rec("r2_nco_pos_r2", sum(b$nco[in_cohort] == 1)); rec("r2_nco_pos_both", sum(a$nco[in_cohort] == 1 & b$nco[in_cohort] == 1))
  rec("r2_hrqol_not_classifiable", sum(is.na(b$hrqol[in_cohort])))
  sets <- list(nco = list(a$nco[in_cohort], b$nco[in_cohort]), hrqol = list(a$hrqol[in_cohort], b$hrqol[in_cohort]),
               setting = list(a$setting[in_cohort], b$setting[in_cohort]), cmp = list(a$cmp[in_cohort], b$cmp[in_cohort]),
               antitumor = list(a$antitumor, b$antitumor), first_class = list(fa$cls, fb$cls), first_schedule = list(fa$sch, fb$sch))
  for (nm in names(sets)) {
    k <- cohen_kappa(sets[[nm]][[1]], sets[[nm]][[2]])
    rec(paste0("kappa_r2_", nm), k[["kappa"]], 2); rec(paste0("kappa_r2_", nm, "_lo"), k[["lo"]], 2); rec(paste0("kappa_r2_", nm, "_hi"), k[["hi"]], 2)
    rec(paste0("agree_r2_", nm, "_pct"), 100 * k[["agreement"]], 1); rec(paste0("kappa_r2_", nm, "_n"), k[["n"]])
    rec(paste0("agree_r2_", nm, "_n"), round(k[["agreement"]] * k[["n"]]))
  }
  out2 <- list()
  add2 <- function(item, id, x, y) { i <- which(!is.na(x) & !is.na(y) & x != y)
    if (length(i)) out2[[length(out2) + 1]] <<- data.frame(NCT = id[i], item = item, r1_initial = as.character(x[i]), r2 = as.character(y[i])) }
  add2("NCO", ids[in_cohort], a$nco[in_cohort], b$nco[in_cohort]); add2("HRQoL", ids[in_cohort], a$hrqol[in_cohort], b$hrqol[in_cohort])
  add2("Setting", ids[in_cohort], a$setting[in_cohort], b$setting[in_cohort]); add2("Comparison", ids[in_cohort], a$cmp[in_cohort], b$cmp[in_cohort])
  add2("Antitumor", ids, a$antitumor, b$antitumor); add2("First_class", fa$NCT, fa$cls, fb$cls); add2("First_schedule", fa$NCT, fa$sch, fb$sch)
  dis2 <- if (length(out2)) do.call(rbind, out2) else data.frame(NCT = character(), item = character(), r1_initial = character(), r2 = character())
  dis2 <- dis2[!is.na(dis2$NCT), ]
  write.csv(dis2, p_out("rater_disagreements_search2to4.csv"), row.names = FALSE)
  unresolved2 <- setdiff(paste(dis2$NCT, dis2$item), paste(resolved$NCT, resolved$Item))
  if (length(unresolved2)) stop("Unresolved rater disagreements (second form): ", paste(unresolved2, collapse = "; "))
  rec("r2_disagreements_in_cohort", nrow(dis2)); rec("r2_disagreements_excluded_trial", sum(resolved$NCT %in% excl_after))
  rec("r2_disagreements_setting", sum(dis2$item == "Setting"))
  rec("r2_resolved_r2_revised", sum(res2$Resolution == res2$First_rater)); rec("r2_resolved_r1_changed", sum(res2$Resolution != res2$First_rater & res2$Resolution != "not applicable"))
  # assessment schedule in the analysed record (asked on the Rating sheet): reported, not used for resolution
  s2 <- col(q2, "Cognitive assessment schedule prespecified")
  s1 <- tr$NCO_schedule[j]
  ok <- in_cohort & !is.na(s1) & s2 %in% c("Yes", "No")
  rec("r2_schedule_n", sum(ok)); rec("r2_schedule_agree_n", sum(s1[ok] == s2[ok]))
  write.csv(data.frame(NCT = ids[ok], r1 = s1[ok], r2 = s2[ok])[s1[ok] != s2[ok], ], p_out("rater_schedule_analysed_record_search2to4.csv"), row.names = FALSE)

  # ---- form 3 (2 December 2026): changed registrations and the publication check ----
  # W.M. coded both from the sources, blinded to the first coding. Agreement uses the first rater's INITIAL codes,
  # kept beside the consensus codes in the two adjudication files (Category_rater1_initial, Reported_rater1_initial).
  form3 <- p_doc("Second rater form - changed registrations and publication check - completed by Dr Man.xlsx")
  stopifnot(file.exists(form3))
  pc3 <- as.data.frame(read_excel(form3, sheet = "Publication check")); cr3 <- as.data.frame(read_excel(form3, sheet = "Changed registrations"))
  ucx <- read.csv(p_adj("unregistered_cognition_check.csv"), stringsAsFactors = FALSE, na.strings = character())
  chx <- read.csv(p_adj("registration_change_followthrough.csv"), stringsAsFactors = FALSE, check.names = FALSE, na.strings = character())
  stopifnot(setequal(pc3$Trial, ucx$NCT), nrow(pc3) == nrow(ucx), setequal(cr3$Trial, chx$NCT), nrow(cr3) == nrow(chx))
  r2c <- trimws(pc3[["Category (A/B/C/D)"]][match(ucx$NCT, pc3$Trial)])
  stopifnot(identical(r2c, ucx$Category_rater2), all(r2c %in% c("A", "B", "C", "D")), all(ucx$Adjudication != "UNRESOLVED"),
            all(ucx$Category[ucx$Category != ucx$Category_rater1_initial] == r2c[ucx$Category != ucx$Category_rater1_initial]))
  kp <- cohen_kappa(ucx$Category_rater1_initial, r2c)
  rec("kappa_pub", kp[["kappa"]], 2); rec("kappa_pub_lo", kp[["lo"]], 2); rec("kappa_pub_hi", kp[["hi"]], 2)
  rec("kappa_pub_n", nrow(ucx)); rec("agree_pub_n", sum(ucx$Category_rater1_initial == r2c))
  rec("pub_changed_at_adjudication", sum(ucx$Category != ucx$Category_rater1_initial))
  rec("pub_changed_to_A", sum(ucx$Category == "A" & ucx$Category_rater1_initial != "A"))
  map4 <- function(x) ifelse(startsWith(x, "Yes"), "Yes", ifelse(startsWith(x, "Not due"), "Not due", ifelse(startsWith(x, "Not determined"), "Not determined", "No")))
  a3 <- map4(chx$Reported_rater1_initial); b3 <- trimws(cr3[["Cognitive results by randomized arm reported"]][match(chx$NCT, cr3$Trial)])
  stopifnot(all(b3 %in% c("Yes", "No", "Not due", "Not determined")), identical(b3, chx$Reported_rater2))
  kc <- cohen_kappa(a3, b3)
  rec("kappa_chg", kc[["kappa"]], 2); rec("kappa_chg_n", length(a3)); rec("agree_chg_n", sum(a3 == b3))

  save_numbers(p_out("numbers_06_kappa.csv"))
  cat("06_interrater_agreement.R: OK —", nrow(dis), "disagreements on form 1 and", nrow(dis2), "on form 2, all resolved\n")
}
