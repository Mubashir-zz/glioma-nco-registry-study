# =============================================================================
# 00c_fetch_allocation_missing_search_ONLINE.R — run ONCE, on a computer with internet access.
# Search 3. Searches 1 and 2 require AREA[DesignAllocation]RANDOMIZED. Older records can have no allocation
# field at all (designInfo empty), and randomized trials among them are not retrieved: the EORTC 26981/NCIC CE.3
# trial of radiotherapy with or without temozolomide (NCT00006353) is one. This search repeats search 2
# (same condition terms, phases and first-posted cutoff) with AREA[DesignAllocation]MISSING, so that every
# record without an allocation field can be read and screened for randomization from its own text.
# Writes to new dated folders (UTC date) under data/raw; never touches earlier frozen files.
#   In a terminal on the Mac:  Rscript R/00c_fetch_allocation_missing_search_ONLINE.R
# =============================================================================
source(here::here("R", "utils.R"))
suppressPackageStartupMessages(library(httr))
today <- format(Sys.time(), "%Y-%m-%d", tz = "UTC")
out_search  <- p_raw(paste0("search_", today), "allocation_missing")
out_records <- p_raw(paste0("ctgov_records_", today))
stopifnot(!dir.exists(out_search), !dir.exists(out_records))     # never overwrite a frozen download
dir.create(out_search, recursive = TRUE, showWarnings = FALSE)
dir.create(out_records, recursive = TRUE, showWarnings = FALSE)

COND <- paste('glioblastoma OR "glioblastoma multiforme" OR gliosarcoma OR "high-grade glioma" OR "high grade glioma" OR',
              '"malignant glioma" OR "anaplastic astrocytoma" OR "grade 4 astrocytoma" OR "diffuse midline glioma" OR glioma')
ADV  <- sprintf(paste("AREA[StudyType]INTERVENTIONAL AND AREA[DesignAllocation]MISSING AND",
                      "(AREA[Phase]PHASE2 OR AREA[Phase]PHASE3 OR AREA[Phase]NA) AND AREA[StudyFirstPostDate]RANGE[MIN,%s]"),
                format(CONFIG$search_cutoff))

# ---- 1. Search -----------------------------------------------------------------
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

# ---- 2. Full records (none of these can have been retrieved by searches 1 or 2) ------------
old_files <- c(list.files(p_raw("search_2026-10-21"), "^page_\\d+\\.json$", recursive = TRUE, full.names = TRUE),
               list.files(p_raw("search_2026-11-15"), "^page_\\d+\\.json$", recursive = TRUE, full.names = TRUE))
old_ids <- unique(unlist(lapply(old_files, function(f)
  vapply(fromJSON(f, simplifyVector = FALSE)$studies, function(s) s$protocolSection$identificationModule$nctId, ""))))
new_ids <- setdiff(ids, old_ids)
cat("Search 3 (allocation missing):", total, "records;", length(intersect(ids, old_ids)),
    "already retrieved by searches 1 or 2;", length(new_ids), "new\n")
chunks <- split(new_ids, ceiling(seq_along(new_ids) / 50))
for (k in seq_along(chunks)) {
  r <- GET("https://clinicaltrials.gov/api/v2/studies",
           query = list(`filter.ids` = paste(chunks[[k]], collapse = ","), pageSize = 1000, format = "json"), timeout(120))
  stop_for_status(r)
  writeLines(content(r, as = "text", encoding = "UTF-8"), file.path(out_records, sprintf("alloc_chunk_%d.json", k)))
  Sys.sleep(1)
}
got <- unlist(lapply(list.files(out_records, "^alloc_chunk_\\d+\\.json$", full.names = TRUE), function(f)
  vapply(fromJSON(f, simplifyVector = FALSE)$studies, function(s) s$protocolSection$identificationModule$nctId, "")))
stopifnot(setequal(got, new_ids))
cat("Full records saved for", length(got), "records in", out_records, "\n")
cat("Known positive (should be TRUE): NCT00006353", "NCT00006353" %in% ids, "\n")
