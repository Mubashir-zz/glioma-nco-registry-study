# =============================================================================
# run_all.R — runs the whole analysis from the frozen raw data, then the tests.
# In Cursor: open this file and run it, or in the terminal:  Rscript run_all.R
# Output: output/*.csv (every number), output/run_log.txt, test results.
# =============================================================================
here::i_am("run_all.R")
log_file <- here::here("output", "run_log.txt")
dir.create(here::here("output"), showWarnings = FALSE)
for (f in list.files(here::here("output"), full.names = TRUE)) file.remove(f)   # no stale output can survive a run

steps <- c("01_registry_records.R", "02_build_trials.R", "03_primary_analysis.R",
           "04_secondary_sensitivity.R", "05_measurement_reporting.R", "06_interrater_agreement.R",
           "07_export_workbook.R", "08_tables_figures.R")
sink(log_file, split = TRUE)
cat("Run started:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n\n")
for (s in steps) {
  cat("---", s, "---\n")
  local(source(here::here("R", s), local = TRUE, echo = FALSE))   # each step stops on any failed check
}
cat("\n--- tests ---\n")
res <- testthat::test_file(here::here("tests", "test_results.R"), reporter = "summary", stop_on_failure = FALSE)
res_df <- as.data.frame(res)
cat("\nTests:", sum(res_df$passed), "expectations passed;", sum(res_df$failed), "failed;", sum(res_df$skipped), "skipped\n")
cat("\n--- session ---\n"); print(sessionInfo())
sink()
if (sum(res_df$failed) > 0) stop("TESTS FAILED — do not use any number from this run. See output/run_log.txt")
cat("\nALL CHECKS PASSED\n")
