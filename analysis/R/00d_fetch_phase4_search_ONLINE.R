# =============================================================================
# 00d_fetch_phase4_search_ONLINE.R — run ONCE, on a computer with internet access.
# Search 4. Searches 1 to 3 allow phase 2, phase 3 and phase "not applicable". Randomized trials registered as
# phase 4 are randomized trials too, so this search repeats search 2 (same condition terms and first-posted cutoff)
# for phase 4, with allocation RANDOMIZED or MISSING.
# Writes to new files under data/raw; never touches earlier frozen files.
#   In a terminal on the Mac:  Rscript R/00d_fetch_phase4_search_ONLINE.R
# =============================================================================
source(here::here("R", "utils.R"))
suppressPackageStartupMessages(library(httr))
today <- format(Sys.time(), "%Y-%m-%d", tz = "UTC")
out_search  <- p_raw(paste0("search_", today), "phase4")
out_records <- p_raw(paste0("ctgov_records_", today))
stopifnot(!dir.exists(out_search), length(list.files(out_records, "^phase4_chunk")) == 0)   # never overwrite a frozen download
dir.create(out_search, recursive = TRUE, showWarnings = FALSE)
dir.create(out_records, recursive = TRUE, showWarnings = FALSE)

COND <- paste('glioblastoma OR "glioblastoma multiforme" OR gliosarcoma OR "high-grade glioma" OR "high grade glioma" OR',
              '"malignant glioma" OR "anaplastic astrocytoma" OR "grade 4 astrocytoma" OR "diffuse midline glioma" OR glioma')
ADV  <- sprintf(paste("AREA[StudyType]INTERVENTIONAL AND (AREA[DesignAllocation]RANDOMIZED OR AREA[DesignAllocation]MISSING) AND",
                      "AREA[Phase]PHASE4 AND AREA[StudyFirstPostDate]RANGE[MIN,%s]"), format(CONFIG$search_cutoff))

ids <- character(0); token <- NULL; page <- 0; total <- NA
repeat {
  page <- page + 1
  q <- list(`query.cond` = COND, `filter.advanced` = ADV, pageSize = 1000, countTotal = "true",
            fields = "NCTId,BriefTitle,Phase,DesignAllocation,DesignPrimaryPurpose,StudyFirstPostDate,Condition")
  if (!is.null(token)) q$pageToken <- token
  r <- GET("https://clinicaltrials.gov/api/v2/studies", query = q, timeout(120)); stop_for_status(r)
  txt <- content(r, as = "text", encoding = "UTF-8")
  writeLines(txt, file.path(out_search, sprintf("page_%d.json", page)))
  j <- fromJSON(txt, simplifyVector = FALSE)
  if (!is.null(j$totalCount)) total <- j$totalCount
  ids <- c(ids, vapply(j$studies, function(s) s$protocolSection$identificationModule$nctId, ""))
  token <- j$nextPageToken
  if (is.null(token)) break
}
stopifnot(!anyDuplicated(ids), length(ids) == total)
writeLines(c(paste("Run:", format(Sys.time(), tz = "UTC", usetz = TRUE)), paste("query.cond =", COND),
             paste("filter.advanced =", ADV), paste0("totalCount=", total)), file.path(out_search, "search_log.txt"))

old_files <- unlist(lapply(c("search_2026-10-21", "search_2026-11-15", "search_2026-11-16/allocation_missing"), function(d)
  list.files(p_raw(d), "^page_\\d+\\.json$", recursive = TRUE, full.names = TRUE)))
old_ids <- unique(unlist(lapply(old_files, function(f)
  vapply(fromJSON(f, simplifyVector = FALSE)$studies, function(s) s$protocolSection$identificationModule$nctId, ""))))
new_ids <- setdiff(ids, old_ids)
cat("Search 4 (phase 4):", total, "records;", length(intersect(ids, old_ids)), "already retrieved by searches 1 to 3;",
    length(new_ids), "new\n")
r <- GET("https://clinicaltrials.gov/api/v2/studies",
         query = list(`filter.ids` = paste(new_ids, collapse = ","), pageSize = 1000, format = "json"), timeout(120))
stop_for_status(r)
writeLines(content(r, as = "text", encoding = "UTF-8"), file.path(out_records, "phase4_chunk_1.json"))
got <- vapply(fromJSON(file.path(out_records, "phase4_chunk_1.json"), simplifyVector = FALSE)$studies,
              function(s) s$protocolSection$identificationModule$nctId, "")
stopifnot(setequal(got, new_ids))
cat("Full records saved for", length(got), "records in", out_records, "\n")
