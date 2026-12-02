# =============================================================================
# 00_fetch_registry_ONLINE.R — run ONLY when you deliberately want fresh registry data.
# It never overwrites the frozen files used by the analysis: it writes to a new folder
# named with today's date. Compare against the frozen copy before switching.
# =============================================================================
source(here::here("R", "utils.R"))
suppressPackageStartupMessages(library(httr))
today <- format(Sys.Date(), "%Y-%m-%d")
out <- p_raw(paste0("refresh_", today)); dir.create(file.path(out, "original"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(out, "expanded"), showWarnings = FALSE)

search <- function(cond, dest) {
  adv <- sprintf("AREA[StudyType]INTERVENTIONAL AND AREA[DesignAllocation]RANDOMIZED AND (AREA[Phase]PHASE2 OR AREA[Phase]PHASE3) AND AREA[StudyFirstPostDate]RANGE[MIN,%s]",
                 format(CONFIG$search_cutoff))
  token <- NULL; page <- 0
  repeat {
    page <- page + 1
    q <- list(`query.cond` = cond, `filter.advanced` = adv, pageSize = 1000, countTotal = "true",
              fields = "NCTId,BriefTitle,Phase,DesignAllocation,DesignPrimaryPurpose,StudyFirstPostDate,Condition")
    if (!is.null(token)) q$pageToken <- token
    r <- GET("https://clinicaltrials.gov/api/v2/studies", query = q, timeout(120)); stop_for_status(r)
    txt <- content(r, as = "text", encoding = "UTF-8")
    writeLines(txt, file.path(out, dest, sprintf("page_%d.json", page)))
    token <- fromJSON(txt)$nextPageToken
    if (is.null(token)) break
  }
  writeLines(c(paste("Run:", format(Sys.time(), tz = "UTC", usetz = TRUE)), paste("query.cond =", cond), paste("filter.advanced =", adv)),
             file.path(out, dest, "search_log.txt"))
}
search('glioblastoma OR "high-grade glioma"', "original")
search(paste('glioblastoma OR "glioblastoma multiforme" OR gliosarcoma OR "high-grade glioma" OR "high grade glioma" OR',
             '"malignant glioma" OR "anaplastic astrocytoma" OR "grade 4 astrocytoma" OR "diffuse midline glioma"'), "expanded")
cat("Fresh search written to", out, "\n")
