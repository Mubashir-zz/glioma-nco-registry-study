# =============================================================================
# 08_tables_figures.R — Table 1, Supplementary tables and Figures 1-3 for the manuscript.
# Everything is computed from data/derived/trials.csv and the output/ files of steps 01-06,
# so the tables and figures cannot drift from the numbers in the text.
# Figures follow Springer Nature artwork rules: TIFF, 600 dpi (combination art), Arial,
# 8 pt text at final size, no title inside the figure. Colour is used sparingly and never alone: one blue
# ordinal ramp for the commitment stages (Fig. 2) and blue filled vs orange open circles for the two models
# (Fig. 3), both checked for colour-vision deficiency (dataviz validator, 2 Dec 2026); every mark is also
# labelled or distinguished by shape, so the figures read in greyscale. Written to "../3 Current documents/Figures".
# =============================================================================
source(here::here("R", "utils.R"))
suppressPackageStartupMessages({ library(ggplot2); library(patchwork) })
d_all <- load_trials()
d  <- select_cohort(d_all)
YV <- nco_var(CONFIG$primary_nco)
fig_dir <- p_doc("Figures")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
n_fmt <- function(k, n) sprintf("%d (%s)", k, fmt_num(100 * k / n, 1))

# ---- Table 1: characteristics of the primary cohort, with NCO and HRQoL by row --------
yr_band <- cut(d$Year, c(-Inf, 2004, 2009, 2014, 2019, Inf),
               labels = c(paste0(min(d$Year), "-2004"), "2005-2009", "2010-2014", "2015-2019", paste0("2020-", max(d$Year))))   # max may be an estimated start
status4 <- with(d, ifelse(Overall_status == "COMPLETED", "Completed",
                   ifelse(Overall_status %in% c("RECRUITING", "ACTIVE_NOT_RECRUITING", "NOT_YET_RECRUITING", "ENROLLING_BY_INVITATION"), "Ongoing or not yet recruiting",
                   ifelse(Overall_status %in% c("TERMINATED", "WITHDRAWN", "SUSPENDED"), "Terminated, withdrawn or suspended", "Unknown status"))))
rows <- list(
  list("Phase", c("II" = "PHASE2", "II/III" = "PHASE2/PHASE3", "III" = "PHASE3", "IV" = "PHASE4", "Not applicable" = "NOT_APPLICABLE"), as.character(d$Phase)),
  list("Lead sponsor", c("Industry" = "Industry", "Academic or investigator-initiated" = "Academic/Investigator-Initiated",
                         "Government or cooperative group" = "Government/Cooperative Group"), as.character(d$Sponsor_Class)),
  list("Treatment setting", c("Newly diagnosed" = "newly", "Recurrent or progressive" = "recurrent", "Mixed or not stated" = "mixed/unclear"), as.character(d$Setting3)),
  list("Study start year", setNames(levels(yr_band), levels(yr_band)), as.character(yr_band)),
  list("Radiotherapy in any arm", c("Yes" = "1", "No" = "0"), as.character(d$Radiation)),
  list("Recruitment status", setNames(c("Completed", "Ongoing or not yet recruiting", "Terminated, withdrawn or suspended", "Unknown status"),
                                      c("Completed", "Ongoing or not yet recruiting", "Terminated, withdrawn or suspended", "Unknown status")), status4))
t1 <- data.frame(Characteristic = "All trials", Trials = n_fmt(nrow(d), nrow(d)),
                 NCO = n_fmt(sum(d[[YV]]), nrow(d)), HRQoL = n_fmt(sum(d$HRQoL), nrow(d)), stringsAsFactors = FALSE)
for (r in rows) {
  t1 <- rbind(t1, data.frame(Characteristic = r[[1]], Trials = "", NCO = "", HRQoL = ""))
  for (lab in names(r[[2]])) {
    i <- r[[3]] == r[[2]][[lab]]
    t1 <- rbind(t1, data.frame(Characteristic = paste0("  ", lab), Trials = n_fmt(sum(i), nrow(d)),
                               NCO = n_fmt(sum(d[[YV]][i]), sum(i)), HRQoL = n_fmt(sum(d$HRQoL[i]), sum(i))))
  }
}
# What the randomization compares (not mutually exclusive)
cmp <- list("Surgical technique or extent of surgery" = d$Surgical_comparison == "technique",
            "Therapy delivered by a neurosurgical procedure" = d$Surgical_comparison == "neurosurgical delivery",
            "Radiotherapy dose, fractionation, technique or use" = d$RT_comparison == "Yes")
cmp[["None of the above"]] <- !Reduce(`|`, cmp)
t1 <- rbind(t1, data.frame(Characteristic = "Randomized comparison", Trials = "", NCO = "", HRQoL = ""))
for (lab in names(cmp)) { i <- cmp[[lab]]
  t1 <- rbind(t1, data.frame(Characteristic = paste0("  ", lab), Trials = n_fmt(sum(i), nrow(d)),
                             NCO = n_fmt(sum(d[[YV]][i]), sum(i)), HRQoL = n_fmt(sum(d$HRQoL[i]), sum(i)))) }
en <- d$Enrollment[!is.na(d$Enrollment) & d$Enrollment > 0]
q <- quantile(en, c(.25, .5, .75), type = 7)
t1 <- rbind(t1, data.frame(Characteristic = "Planned or actual enrollment, median (IQR)",
                           Trials = sprintf("%s (%s-%s)", fmt_num(q[[2]], 0), fmt_num(q[[1]], 0), fmt_num(q[[3]], 0)), NCO = "", HRQoL = ""))
write.csv(t1, p_out("table1.csv"), row.names = FALSE)
rec("t1_enrol_n", length(en)); rec("t1_enrol_missing", sum(is.na(d$Enrollment))); rec("t1_enrol_zero", sum(d$Enrollment %in% 0)); rec("t1_enrol_median", q[[2]], 0); rec("t1_enrol_q1", q[[1]], 0); rec("t1_enrol_q3", q[[3]], 0)
rec("t1_rt_and_neurosurgical_overlap", sum(cmp[[2]] & cmp[[3]])); rec("t1_rt_and_technique_overlap", sum(cmp[[1]] & cmp[[3]]))
rec("t1_none_N", sum(cmp[["None of the above"]])); rec("t1_none_nco", sum(d[[YV]][cmp[["None of the above"]]]))
rec("t1_delivery_N", sum(cmp[[2]])); rec("t1_delivery_nco", sum(d[[YV]][cmp[[2]]]))
for (b in levels(yr_band)) { i <- yr_band == b; k <- gsub("-", "_", b)
  rec(paste0("t1_year_", k, "_N"), sum(i)); rec(paste0("t1_year_", k, "_nco"), sum(d[[YV]][i])) }

# ---- Supplementary tables ------------------------------------------------------------
nco_tab <- read.csv(p_out("nco_trials_reporting.csv"), stringsAsFactors = FALSE)
pn <- d[d[[YV]] == 1, c("NCT", "Brief_Title", "Year", "Phase", "Sponsor_Class", "Setting", "NCO_Designation", "NCO_Instruments",
                        "NCO_instrument_class", "NCO_schedule", "Primary_completion", "Reporting_due", "Reporting_status")]
pn$Registration_timing <- nco_tab$Registration_timing[match(pn$NCT, nco_tab$NCT)]
pn$Prospective_registration <- nco_tab$Prospective_registration[match(pn$NCT, nco_tab$NCT)]
hreg <- read.csv(p_out("registration_history_all_trials.csv"), stringsAsFactors = FALSE)
pn$Class_first_named <- hreg$Class_first[match(pn$NCT, hreg$NCT)]
pn$Schedule_first_named <- hreg$Schedule_first[match(pn$NCT, hreg$NCT)]
pn$Completion_unconfirmed <- d$Completion_unconfirmed_past[match(pn$NCT, d$NCT)]
write.csv(pn[order(pn$Year, pn$NCT), ], p_out("esm_nco_trials.csv"), row.names = FALSE)
# instruments registered and later deleted, and prospectively registered instruments, primary cohort
hp <- hreg[hreg$NCT %in% d$NCT & hreg$Ever_named, ]
hp <- merge(hp, d[, c("NCT", "Brief_Title", "Phase", "Sponsor_Class", "Surgical_comparison", "RT_comparison", "NCO_instrument_class", "NCO_schedule")], by = "NCT")
fnv <- read.csv(p_adj("registration_first_named_version.csv"), stringsAsFactors = FALSE)
hp$Basis_first_named <- fnv$Basis[match(hp$NCT, fnv$NCT)]
stopifnot(nrow(hp) == sum(hreg$Ever_named & hreg$NCT %in% d$NCT))
write.csv(hp[order(!hp$Removed, hp$Registration != "prospective", hp$NCT), ], p_out("esm_registration_history.csv"), row.names = FALSE)
cr <- d[Reduce(`|`, cmp[1:3]),
        c("NCT", "Brief_Title", "Year", "Phase", "Surgical_comparison", "RT_comparison", "NCO_strict", "HRQoL")]
cmpf <- read.csv(p_adj("comparison_type.csv"), stringsAsFactors = FALSE)
cr$Randomized_contrast <- cmpf$Randomized_contrast[match(cr$NCT, cmpf$NCT)]
write.csv(cr[order(cr$Surgical_comparison == "No", cr$Surgical_comparison, cr$Year), ], p_out("esm_comparison_trials.csv"), row.names = FALSE)
# Surgical-technique trials of the kinds named in the Results and Discussion as registering no cognitive instrument:
# fluorescence-guided resection, intraoperative MRI, awake versus asleep surgery, laser interstitial thermal therapy,
# resection versus biopsy in older patients and surgery at recurrence (matched on the written-out randomized contrast)
named_kinds <- c(fluorescence = "fluoresc", iMRI = "intraoperative MRI", awake_asleep = "^awake (vs|craniotomy vs)",
                 LITT = "laser interstitial", biopsy_elderly = "vs biopsy then radiotherapy", recurrence = "^(repeat resection|surgery followed by second-line|surgical resection before bevacizumab)")
nk <- sapply(named_kinds, function(rx) cr$Surgical_comparison == "technique" & grepl(rx, cr$Randomized_contrast, ignore.case = TRUE))
stopifnot(all(colSums(nk) > 0))   # every named kind is present
rec("surg_named_kinds_N", sum(rowSums(nk) > 0)); rec("surg_named_kinds_nco", sum(cr$NCO_strict[rowSums(nk) > 0] == 1))

# ---- Common figure settings ---------------------------------------------------------------
# Forest-style figures are built as aligned panels (label column | plot | value columns) that share
# one y scale, so every value sits on the same line as its row label. White background, Arial,
# 8 pt text, 600 dpi TIFF, 174 mm (double-column) width.
FS <- 8; GS <- FS / .pt
# editorial palette (validated all-pairs for colour-vision deficiency, 2 Dec 2026): blue, coral, teal; near-black for totals
BLUE <- "#2f6eba"; CORAL <- "#e4572e"; TEAL <- "#12a38a"; INK <- "#262626"; INK2 <- "#4d4d4d"
TINT <- "#eaf1fa"; BAND <- "#f4f6f9"; RULE <- "#9aa5b1"; GRID <- "#e3e6ea"
ORANGE <- CORAL
th <- theme_classic(base_family = "Arial", base_size = FS) +
  theme(axis.text = element_text(colour = "black", size = FS), axis.title = element_text(colour = "black", size = FS),
        axis.line = element_line(linewidth = 0.3), axis.ticks = element_line(linewidth = 0.3),
        legend.position = "none", plot.background = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "white", colour = NA), plot.margin = margin(2, 2, 2, 2),
        plot.tag = element_text(face = "bold", size = 10, family = "Arial"), plot.tag.position = c(0, 1))
save_tiff <- function(p, file, w_mm, h_mm) {
  ggsave(file.path(fig_dir, file), p, device = ragg::agg_tiff, width = w_mm, height = h_mm, units = "mm",
         dpi = 600, compression = "lzw", bg = "white")
}
ci_txt <- function(est, lo, hi, dig) sprintf("%s (%s–%s)", fmt_num(est, dig), fmt_num(lo, dig), fmt_num(hi, dig))
# rows: data.frame with y (0 = column-title row, 1.. = rows from the top), and text columns
ylim_rows <- function(ny) scale_y_reverse(limits = c(ny + 0.6, -0.7), expand = c(0, 0))
txt_col <- function(rows, col, title, ny, hjust = 0, tag = NULL) {
  x0 <- c(`0` = 0.02, `0.5` = 0.5, `1` = 0.98)[[as.character(hjust)]]
  r <- rows[!is.na(rows[[col]]) & rows[[col]] != "", ]
  r$xx <- x0 + if (hjust == 0 && "indent" %in% names(r)) 0.05 * r$indent else 0
  r$ff <- if ("bold" %in% names(r) && col == "label") ifelse(r$bold, "bold", "plain") else "plain"
  ggplot(r) + geom_text(aes(x = xx, y = y, label = .data[[col]], fontface = ff), hjust = hjust, size = GS, family = "Arial", lineheight = 0.95) +
    annotate("text", x = x0, y = 0, label = title, hjust = hjust, size = GS, family = "Arial", fontface = "bold") +
    ylim_rows(ny) + scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) + labs(tag = tag) +
    theme_void(base_family = "Arial") + theme(plot.margin = margin(2, 1, 2, 1), plot.background = element_rect(fill = "white", colour = NA),
                                              plot.tag = element_text(face = "bold", size = 10, family = "Arial"), plot.tag.position = c(0, 1))
}
plot_col <- function(rows, ny, xscale, xlab, ref = NULL, ref_lty = "dashed") {
  r <- rows[!is.na(rows$est), ]
  p <- ggplot(r, aes(y = y))
  if (!is.null(ref)) p <- p + geom_vline(xintercept = ref, linetype = ref_lty, linewidth = 0.3, colour = "grey35")
  p + ylim_rows(ny) + xscale + labs(x = xlab, y = NULL) + th +
    theme(axis.line.y = element_blank(), axis.ticks.y = element_blank(), axis.text.y = element_blank(), plot.margin = margin(2, 9, 2, 6))
}

# ---- Fig. 1: flow diagram (PRISMA 2020 layout) -----------------------------------------
sr <- read.csv(p_out("numbers_01_search.csv"), stringsAsFactors = FALSE); sv <- function(k) as.numeric(sr$value[sr$key == k])
scr <- read.csv(p_raw("analysis_v1", "gbm_all_therapy_screening_316.csv"), stringsAsFactors = FALSE)
scr_ct <- scr[scr$Registry_Source == "ClinicalTrials.gov", ]
xs <- read.csv(p_adj("expanded_search_screening.csv"), stringsAsFactors = FALSE)
xs_out <- xs[xs$Eligible != "Yes", ]
stopifnot(all(grepl("^(supportive|symptom|diagnostic)", xs_out$Exclusion_reason)))   # every exclusion among the added records is non-antitumor
ss <- read.csv(p_adj("supplementary_search_screening.csv"), stringsAsFactors = FALSE, na.strings = "")
stopifnot(nrow(ss) == sv("supp_new"), sum(ss$Exclusion_category %in% "P12") == sv("supp_phaseI_II"),
          sum(ss$Eligible == "Yes") == sum(d_all$Search_terms == "supplementary"),
          all(ss$Exclusion_category[ss$Eligible != "Yes"] %in% c("SUP", "DIA", "HSR", "LGG", "OTH", "PED", "P12")))
# searches 3 (no allocation field) and 4 (phase 4)
s3s <- read.csv(p_adj("allocation_missing_search_screening.csv"), stringsAsFactors = FALSE, na.strings = "")
s4s <- read.csv(p_adj("phase4_search_screening.csv"), stringsAsFactors = FALSE, na.strings = "")
s34 <- rbind(s3s[, c("NCT", "Eligible", "Exclusion_category")], s4s[, c("NCT", "Eligible", "Exclusion_category")])
stopifnot(nrow(s3s) == sv("s3_identified"), nrow(s4s) == sv("s4_identified"),
          sum(s3s$Exclusion_category %in% "P12") == sv("s3_phaseI_II"), sum(s4s$Exclusion_category %in% "P12") == sv("s4_phaseI_II"),
          sum(s34$Eligible == "Yes") == sum(d_all$Search_terms %in% c("allocation missing", "phase 4")),
          all(s34$Exclusion_category[s34$Eligible != "Yes"] %in% c("NRZ", "SUP", "DIA", "HSR", "LGG", "OTH", "PED", "P12")),
          !any(s4s$Exclusion_category %in% "NRZ"))
ex_nonantitumor <- sum(scr_ct$Final_Disposition %in% c("Supportive_Excluded", "Adjudicated_Excluded")) + nrow(xs_out) +
                   sum(d_all$Registry_Source == "ClinicalTrials.gov" & d_all$Antitumor_intent == "No") +
                   sum(ss$Exclusion_category %in% c("SUP", "DIA", "HSR")) + sum(s34$Exclusion_category %in% c("SUP", "DIA", "HSR"))
ex_population   <- sum(scr_ct$Final_Disposition == "Population_Excluded") + sum(ss$Exclusion_category %in% c("LGG", "OTH")) +
                   sum(s34$Exclusion_category %in% c("LGG", "OTH"))
ex_pediatric    <- sum(d_all$Registry_Source == "ClinicalTrials.gov" & d_all$Age_group == "pediatric" & d_all$Antitumor_intent == "Yes") +
                   sum(ss$Exclusion_category %in% "PED") + sum(s34$Exclusion_category %in% "PED")
ex_not_random   <- sum(s34$Exclusion_category %in% "NRZ")
stopifnot(sv("total_screened") - ex_nonantitumor - ex_population - ex_pediatric - ex_not_random == nrow(d),
          sv("total_phaseI_II") == sv("search_full_phaseI_II_excluded") + sv("supp_phaseI_II") + sv("s3_phaseI_II") + sv("s4_phaseI_II"))
rec("flow_excluded_total", ex_nonantitumor + ex_population + ex_pediatric + ex_not_random)
rec("flow_excluded_not_randomized", ex_not_random)
rec("flow_s34_excluded_nonantitumor", sum(s34$Exclusion_category %in% c("SUP", "DIA", "HSR")))
rec("flow_s34_excluded_population", sum(s34$Exclusion_category %in% c("LGG", "OTH")))
rec("flow_s34_excluded_pediatric", sum(s34$Exclusion_category %in% "PED"))
rec("flow_s3_excluded_nonantitumor", sum(s3s$Exclusion_category %in% c("SUP", "DIA", "HSR"))); rec("flow_s3_excluded_pediatric", sum(s3s$Exclusion_category %in% "PED"))
rec("flow_s4_excluded_nonantitumor", sum(s4s$Exclusion_category %in% c("SUP", "DIA", "HSR"))); rec("flow_s4_excluded_pediatric", sum(s4s$Exclusion_category %in% "PED"))
rec("flow_excluded_nonantitumor", ex_nonantitumor); rec("flow_excluded_population", ex_population); rec("flow_excluded_pediatric", ex_pediatric)
rec("flow_supp_excluded_nonantitumor", sum(ss$Exclusion_category %in% c("SUP", "DIA", "HSR")))
rec("flow_supp_excluded_population", sum(ss$Exclusion_category %in% c("LGG", "OTH")))
rec("flow_supp_excluded_pediatric", sum(ss$Exclusion_category %in% "PED"))
stopifnot(sv("search_full_identified") + sv("supp_new") + sv("s3_identified") + sv("s4_identified") == sv("total_identified"),
          sv("total_identified") - sv("total_phaseI_II") == sv("total_screened"))

LW <- 0.35; TS <- 8 / .pt
box <- function(x1, x2, y1, y2, label, fill = BAND, hjust = 0.5, bold = FALSE) list(
  annotate("rect", xmin = x1, xmax = x2, ymin = y1, ymax = y2, fill = fill, colour = if (fill == BLUE) BLUE else RULE, linewidth = LW),
  annotate("text", x = if (hjust == 0) x1 + 1.6 else (x1 + x2) / 2, y = (y1 + y2) / 2, label = label, size = TS, family = "Arial",
           hjust = hjust, lineheight = 1.0, fontface = if (bold) "bold" else "plain", colour = if (fill == BLUE) "white" else INK))
seg <- function(x1, y1, x2, y2, arrow = TRUE) {
  if (arrow) annotate("segment", x = x1, y = y1, xend = x2, yend = y2, linewidth = LW, colour = INK2, arrow = grid::arrow(length = unit(1.5, "mm"), type = "closed"))
  else annotate("segment", x = x1, y = y1, xend = x2, yend = y2, linewidth = LW, colour = INK2) }
stage <- function(y1, y2, label) list(
  annotate("rect", xmin = 0.5, xmax = 4.5, ymin = y1, ymax = y2, fill = BLUE, colour = NA),
  annotate("text", x = 2.5, y = (y1 + y2) / 2, label = label, angle = 90, size = TS, family = "Arial", fontface = "bold", colour = "white"))
MX <- 36   # centre of the main column (boxes 14-58); side column 64-98
f1 <- ggplot() + coord_cartesian(xlim = c(0, 100), ylim = c(6, 99), expand = FALSE) + theme_void(base_family = "Arial") +
  theme(plot.background = element_rect(fill = "white", colour = NA)) +
  stage(63.5, 98.5, "Identification") + stage(37.5, 62.5, "Screening") + stage(7.5, 36.5, "Included") +
  box(8, 34, 85, 98.5, sprintf("Search 1 (21 Oct 2026)\nRandomized, phase 2 or 3\nn = %d", sv("search_full_identified"))) +
  box(37, 63, 85, 98.5, sprintf("Search 2 (15 Nov 2026)\nAdds phase \"not applicable\"\nand the term \"glioma\"\nn = %d (%d new)", sv("supp_identified"), sv("supp_new"))) +
  box(66, 98, 85, 98.5, sprintf("Searches 3 and 4 (16 Nov 2026)\nNo allocation field, n = %d\nPhase 4, n = %d\n(all new)", sv("s3_identified"), sv("s4_identified"))) +
  seg(21, 85, 21, 80.5, FALSE) + seg(50, 85, 50, 80.5, FALSE) + seg(82, 85, 82, 80.5, FALSE) + seg(21, 80.5, 82, 80.5, FALSE) +
  seg(MX, 80.5, MX, 76.5) +
  box(14, 58, 70.5, 76.5, sprintf("Unique records identified, n = %d", sv("total_identified"))) +
  seg(MX, 70.5, MX, 62.5) + seg(MX, 66.5, 64, 66.5) +
  box(64, 98, 63.5, 69.5, sprintf("Records labeled phase 1/2 removed, n = %d", sv("total_phaseI_II")), hjust = 0) +
  box(14, 58, 56.5, 62.5, sprintf("Records screened, n = %d", sv("total_screened"))) +
  seg(MX, 56.5, MX, 36.5) + seg(MX, 47, 64, 47) +
  box(64, 98, 37.5, 56.5, sprintf("Records excluded, n = %d\n   No antitumor intervention, n = %d\n   Population not glioblastoma or\n      high-grade glioma, n = %d\n   Pediatric-only eligibility, n = %d\n   No allocation field and no random\n      allocation in the record text, n = %d",
                                  ex_nonantitumor + ex_population + ex_pediatric + ex_not_random, ex_nonantitumor, ex_population, ex_pediatric, ex_not_random), hjust = 0) +
  box(14, 58, 27.5, 36.5, sprintf("Trials included (primary cohort), n = %d\nrandomized antitumor trials in adults\nor mixed-age populations", nrow(d)), fill = BLUE, bold = TRUE) +
  seg(MX, 27.5, MX, 23.5, FALSE) + seg(22, 23.5, 50, 23.5, FALSE) + seg(22, 23.5, 22, 19.5) + seg(50, 23.5, 50, 19.5) +
  box(8, 36, 9.5, 19.5, sprintf("Instrument-confirmed\ncognitive outcome (NCO)\nn = %d", sum(d[[YV]]))) +
  box(37, 63, 9.5, 19.5, sprintf("No instrument-confirmed\ncognitive outcome\nn = %d", nrow(d) - sum(d[[YV]])))
save_tiff(f1, "Fig1.tif", 174, 135)

# ---- Fig. 2: registration of cognitive testing, all trials and by what the trial randomizes ---------------------
# Stages read from the registry history (R/05): instrument ever named; named before study start; formal test
# before start; formal test with assessment times before start (advance registration); retained in the analysed record.
n5 <- read.csv(p_out("numbers_05_measurement_reporting.csv"), stringsAsFactors = FALSE); v5 <- function(k) { x <- n5$value[n5$key == k]; stopifnot(length(x) == 1); as.numeric(x) }
stg <- c("Cognitive test named in any\nregistry version", "Named before the\nstudy started", "Formal test,\nnamed before start",
         "Formal test with assessment\ntimes, named before start", "That registration retained\nin the analyzed record")
grpn <- c(all = "All trials", neurosurg = "Surgery or neurosurgically\ndelivered therapy", rt = "Radiotherapy", other = "Neither surgery\nnor radiotherapy")
cas <- do.call(rbind, lapply(names(grpn), function(g) {
  if (g == "all") { N <- nrow(d); k <- c(v5("history_ever_named"), v5("prereg_any_n"), v5("prereg_any_formal"), v5("prereg_formal_schedule_n"), v5("prereg_formal_schedule_retained")) }
  else { N <- v5(paste0("cascade_", g, "_N")); k <- sapply(c("ever", "prereg", "prereg_formal", "prereg_fs", "prereg_fs_kept"), function(x) v5(paste0("cascade_", g, "_", x))) }
  w <- t(sapply(k, function(x) 100 * unlist(wilson(x, N))[c("est", "lo", "hi")]))
  data.frame(grp = grpn[[g]], stage = factor(stg, levels = rev(stg)), k = k, N = N, est = w[, 1], lo = w[, 2], hi = w[, 3]) }))
stopifnot(all(diff(cas$k[cas$grp == "All trials"]) <= 0), max(cas$hi) < 50,
          v5("cascade_other_N") + v5("cascade_local_N") == nrow(d))
cas$grp <- factor(cas$grp, levels = unname(grpn))
cas$lab <- sprintf("%d/%d", cas$k, cas$N)
stg_short <- c("Named in any\nregistry version", "Named before\nstudy start", "Formal test,\nbefore start",
               "Formal test with\nassessment times,\nbefore start", "Retained in\nanalyzed record")
cas$x <- as.integer(factor(cas$stage, levels = stg))
GCOL <- setNames(c(INK, CORAL, BLUE, TEAL), unname(grpn)); GSHP <- setNames(c(18, 16, 15, 17), unname(grpn))
glab <- setNames(gsub("\n", " ", unname(grpn)), unname(grpn))
dg <- position_dodge(width = 0.42)
p2a <- ggplot(cas, aes(x = x, y = est, colour = grp, shape = grp, group = grp)) +
  annotate("rect", xmin = 3.5, xmax = 5.5, ymin = -Inf, ymax = Inf, fill = BAND, colour = NA) +
  annotate("text", x = 4.5, y = 47.5, label = "Advance registration", size = GS, family = "Arial", fontface = "bold", colour = INK2) +
  geom_hline(yintercept = seq(0, 50, 10), linewidth = 0.25, colour = GRID) +
  geom_line(position = dg, linewidth = 0.55, alpha = 0.9) +
  geom_errorbar(aes(ymin = lo, ymax = hi), position = dg, width = 0, linewidth = 0.45) +
  geom_point(position = dg, size = 2.1, stroke = 0) +
  scale_colour_manual(NULL, values = GCOL, labels = glab) + scale_shape_manual(NULL, values = GSHP, labels = glab) +
  scale_x_continuous(NULL, breaks = 1:5, labels = stg_short, limits = c(0.5, 5.5), expand = c(0, 0), position = "top") +
  scale_y_continuous("Trials, % (95% CI)", limits = c(-2, 50), breaks = seq(0, 50, 10), expand = c(0, 0)) +
  th + theme(legend.position = "top", legend.justification = "left", legend.text = element_text(size = FS, family = "Arial", colour = INK),
             legend.key.width = unit(5, "mm"), legend.margin = margin(0, 0, 0, 0), legend.box.margin = margin(0, 0, -4, -30),
             axis.line.x = element_blank(), axis.ticks.x = element_blank(), axis.line.y = element_blank(),
             axis.text.x.top = element_text(colour = INK, size = FS, lineheight = 0.95, vjust = 0), axis.text.y = element_text(colour = INK2), axis.title.y = element_text(colour = INK2, size = FS),
             axis.ticks.y = element_blank(), plot.margin = margin(2, 6, 0, 2))
tab2 <- cas; tab2$row <- as.integer(tab2$grp)
p2b <- ggplot(tab2, aes(x = x, y = row)) +
  annotate("rect", xmin = 3.5, xmax = 5.5, ymin = -Inf, ymax = Inf, fill = BAND, colour = NA) +
  geom_text(aes(label = lab), size = GS, family = "Arial", colour = INK) +
  geom_point(data = unique(tab2[, c("grp", "row")]), aes(x = 0.62, y = row, colour = grp, shape = grp), size = 2, stroke = 0, inherit.aes = FALSE) +
  scale_colour_manual(values = GCOL, guide = "none") + scale_shape_manual(values = GSHP, guide = "none") +
  scale_x_continuous(limits = c(0.5, 5.5), expand = c(0, 0)) + scale_y_reverse(limits = c(4.6, 0.4), expand = c(0, 0)) +
  labs(x = NULL, y = "Trials, n/N") + th +
  theme(axis.line = element_blank(), axis.ticks = element_blank(), axis.text = element_blank(),
        axis.title.y = element_text(colour = INK2, size = FS), plot.margin = margin(0, 6, 2, 2))
f2 <- p2a / p2b + plot_layout(heights = c(3.2, 1))
save_tiff(f2, "Fig2.tif", 174, 112)
rec("fig2_rows", nrow(cas))

# ---- Fig. 3: adjusted odds ratios (primary model; alternative model as sensitivity) -------
fp <- read.csv(p_out("firth_primary_primary.csv"), stringsAsFactors = FALSE)
ff <- read.csv(p_out("firth_model_full.csv"), stringsAsFactors = FALSE)
gt <- function(tab, term) { r <- tab[tab$term == term, ]; stopifnot(nrow(r) == 1); r }
A <- "Sponsor_ClassAcademic/Investigator-Initiated"; Gv <- "Sponsor_ClassGovernment/Cooperative Group"
spec3 <- list(
  list("Lead sponsor (reference: industry)", NA, NA, TRUE, 0),
  list("Academic or investigator-initiated", fp, A, FALSE, 1), list("", ff, A, FALSE, 1),
  list("Government or cooperative group", fp, Gv, FALSE, 1), list("", ff, Gv, FALSE, 1),
  list("Phase", NA, NA, TRUE, 0),
  list("III vs all other phases", fp, "Phase3", FALSE, 1),
  list("III vs II", ff, "PhasePHASE3", FALSE, 1), list("Not applicable vs II", ff, "PhaseNOT_APPLICABLE", FALSE, 1),
  list("Newly diagnosed (vs other settings)", fp, "Newly", FALSE, 0),
  list("Study start year (per year)", fp, "year_c", FALSE, 0), list("", ff, "year_c", FALSE, 0),
  list("Radiotherapy in any arm", ff, "Radiation", FALSE, 0))
r3 <- do.call(rbind, lapply(seq_along(spec3), function(i) { s <- spec3[[i]]
  if (isTRUE(s[[4]])) return(data.frame(y = i, label = s[[1]], model = NA, est = NA, lo = NA, hi = NA, txt = NA, bold = TRUE, indent = s[[5]], shp = NA))
  r <- gt(s[[2]], s[[3]]); prim <- identical(s[[2]], fp)
  data.frame(y = i, label = s[[1]], model = if (prim) "Primary" else "Alternative", est = r$OR, lo = r$lo, hi = r$hi,
             txt = ci_txt(r$OR, r$lo, r$hi, 2), bold = FALSE, indent = s[[5]], shp = if (prim) 16 else 21) }))
stopifnot(all(r3$lo[!is.na(r3$lo)] > 0.25), all(r3$hi[!is.na(r3$hi)] < 16),
          nrow(fp) == 5, sum(r3$model == "Primary", na.rm = TRUE) == 5)   # every primary-model term is shown
ny3 <- nrow(r3)
r3$col <- ifelse(r3$model == "Primary", BLUE, CORAL)
p3 <- plot_col(r3, ny3, scale_x_log10("Adjusted odds ratio (95% CI), log scale", breaks = c(0.25, 0.5, 1, 2, 4, 8, 16),
                                       labels = c("0.25", "0.5", "1", "2", "4", "8", "16"), limits = c(0.25, 16), expand = c(0, 0)), NULL, ref = 1) +
  geom_errorbarh(aes(xmin = lo, xmax = hi, colour = col), height = 0, linewidth = 0.5) +
  geom_point(aes(x = est, shape = shp, colour = col), size = 2, fill = "white", stroke = 0.8) + scale_shape_identity() + scale_colour_identity()
f3 <- txt_col(r3, "label", "Characteristic", ny3) + txt_col(r3, "model", "Model", ny3) + p3 + txt_col(r3, "txt", "OR (95% CI)", ny3, hjust = 1) +
  plot_layout(widths = c(60, 18, 66, 30))
save_tiff(f3, "Fig3.tif", 174, 92)

# ---- Table 2: registrations whose cognitive instrument was deleted or added later ----------------------
ch <- read.csv(p_adj("registration_change_followthrough.csv"), stringsAsFactors = FALSE, check.names = FALSE)
cd <- read.csv(p_adj("registration_change_display.csv"), stringsAsFactors = FALSE)
stopifnot(setequal(ch$NCT, cd$NCT), nrow(ch) == nrow(cd), all(ch$NCT %in% d$NCT))
t2 <- merge(cd, ch, by = "NCT")
grp_t2 <- ifelse(grepl("^Deleted", t2$Change), "Instrument deleted from the record",
           ifelse(t2$Change == "Added after primary completion", "Instrument first named after primary completion", "Instrument first named during the trial"))
t2$ord <- match(grp_t2, c("Instrument deleted from the record", "Instrument first named after primary completion", "Instrument first named during the trial"))
t2$named <- substr(t2[["Instrument first named"]], 1, 7)
t2$pc <- paste0(substr(t2[["Primary completion"]], 1, 7), ifelse(grepl("estimated", t2[["Primary completion"]]), " (est.)", ""))
t2$rep <- t2[["Cognition reported by randomized arm"]]
t2$rep <- ifelse(startsWith(t2$rep, "Yes"), sub("^Yes \\((.*)\\)$", "Yes (\\1)", t2$rep), t2$rep)
t2$Group <- grp_t2
t2 <- t2[order(t2$ord, t2$named), ]
write.csv(t2[, c("Group", "Trial", "NCT", "Randomized_comparison", "Instrument", "named", "pc", "rep")], p_out("table2.csv"), row.names = FALSE)
rec("table2_rows", nrow(t2))

save_numbers(p_out("numbers_08_tables_figures.csv"))
cat("08_tables_figures.R: OK — Table 1 and Figs 1-3 written to", fig_dir, "\n")
