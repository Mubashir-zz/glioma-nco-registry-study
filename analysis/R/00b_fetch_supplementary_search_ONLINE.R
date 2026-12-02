# =============================================================================
# 00b_fetch_phaseNA_ONLINE.R — run ONCE, on a computer with internet access.
# Supplementary search (15 November 2026) that closes two gaps in the 21 October 2026 search:
#   1. phase "Not Applicable" records (randomized surgical, device and radiotherapy-technique trials),
#      which the phase 2/3 filter excluded;
#   2. records whose condition field says only "glioma" (all-grade or unspecified-grade glioma trials).
# Same filters and first-posted cutoff as the primary search. Records already retrieved on 2026-10-21 keep
# their frozen versions; only records not retrieved then are downloaded here.
# Writes to new dated folders under data/raw; never touches the frozen 2026-10-21 files.
#   In Cursor's terminal:  Rscript R/00b_fetch_phaseNA_ONLINE.R
# =============================================================================
source(here::here("R", "utils.R"))
suppressPackageStartupMessages(library(httr))
today <- format(Sys.Date(), "%Y-%m-%d")
out_search  <- p_raw(paste0("search_", today), "supplementary")
out_records <- p_raw(paste0("ctgov_records_", today))
dir.create(out_search, recursive = TRUE, showWarnings = FALSE)
dir.create(out_records, recursive = TRUE, showWarnings = FALSE)

COND <- paste('glioblastoma OR "glioblastoma multiforme" OR gliosarcoma OR "high-grade glioma" OR "high grade glioma" OR',
              '"malignant glioma" OR "anaplastic astrocytoma" OR "grade 4 astrocytoma" OR "diffuse midline glioma" OR glioma')
ADV  <- sprintf(paste("AREA[StudyType]INTERVENTIONAL AND AREA[DesignAllocation]RANDOMIZED AND",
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

# ---- 2. Records not retrieved on 2026-10-21 -------------------------------------
old_ids <- unlist(lapply(list.files(p_raw("search_2026-10-21"), "^page_\\d+\\.json$", recursive = TRUE, full.names = TRUE), function(f)
  vapply(fromJSON(f, simplifyVector = FALSE)$studies, function(s) s$protocolSection$identificationModule$nctId, "")))
new_ids <- setdiff(ids, old_ids)
cat("Supplementary search:", total, "records;", length(intersect(ids, old_ids)), "already retrieved on 2026-10-21;",
    length(new_ids), "new\n")
chunks <- split(new_ids, ceiling(seq_along(new_ids) / 50))
for (k in seq_along(chunks)) {
  r <- GET("https://clinicaltrials.gov/api/v2/studies",
           query = list(`filter.ids` = paste(chunks[[k]], collapse = ","), pageSize = 1000, format = "json"), timeout(120))
  stop_for_status(r)
  writeLines(content(r, as = "text", encoding = "UTF-8"), file.path(out_records, sprintf("supp_chunk_%d.json", k)))
  Sys.sleep(1)
}
got <- unlist(lapply(list.files(out_records, "^supp_chunk_\\d+\\.json$", full.names = TRUE), function(f)
  vapply(fromJSON(f, simplifyVector = FALSE)$studies, function(s) s$protocolSection$identificationModule$nctId, "")))
stopifnot(setequal(got, new_ids))
cat("Full records saved for", length(got), "new records in", out_records, "\n")
cat("Spot check (should be TRUE TRUE): NCT03621748", "NCT03621748" %in% ids, "; NCT04471844", "NCT04471844" %in% ids, "\n")
