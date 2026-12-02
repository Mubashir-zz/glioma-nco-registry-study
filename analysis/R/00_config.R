# =============================================================================
# 00_config.R — every analysis choice lives here and nowhere else.
# Change a value here, re-run run_all.R, and every number, table and test follows.
# =============================================================================

CONFIG <- list(
  # ---- Analysis decisions
  # "full"     = all four searches: 21 Oct 2026 (search 1: full condition terms, phase 2/3), 15 Nov 2026 (search 2: adds
  #              phase "Not Applicable" records and records whose condition is "glioma"), 16 Nov 2026 (search 3: records
  #              with no allocation field, randomization read from the record text; search 4: phase 4);
  # "search12" = searches 1 and 2 only; sensitivity analysis
  # "oct21"    = the 21 Oct 2026 search only (phase 2/3, full condition terms); sensitivity analysis
  # "phase23"  = phase II, II/III or III records from all searches; sensitivity analysis
  # "original" = the two core terms (glioblastoma OR "high-grade glioma"), phase 2/3; sensitivity analysis
  primary_search = "full",
  # "core" = adult/mixed-age trials of antitumor interventions; "all" = also symptom-directed and pediatric-only trials
  primary_cohort = "core",
  # "instrument" = an objective cognitive instrument is named in the registered outcome (NCO_strict)
  # "any"        = instrument named OR cognitive domain named (any registered cognitive outcome)
  primary_nco    = "instrument",
  # HRQoL rule applied with the same strictness as NCO: "named" = a named validated instrument is registered
  # (data/adjudication/hrqol_instrument_check.csv); "coded" = any registered quality-of-life outcome, named or not
  primary_hrqol  = "named",
  # "ctgov" = ClinicalTrials.gov records only (documented, reproducible search); "all" = adds 10 international-only records
  registry_scope = "ctgov",
  # "reduced" = prespecified 5-df model (sponsor, phase III, newly diagnosed, study start year)
  # "full"    = alternative model (phase as categories: II, II/III, III, IV, not applicable; sponsor, year, radiation, registry provenance)
  primary_model  = "reduced",

  # ---- Fixed dates
  search_cutoff        = as.Date("2026-08-10"),  # last first-posted date covered by the registry search
  data_lock            = as.Date("2026-10-21"),  # search-1 records frozen on this date (search 2: 2026-11-15; searches 3-4: 2026-11-16)
  reporting_due_before = as.Date("2024-10-21"),  # ACTUAL primary completion >= 2 years before data lock

  # ---- Reproducibility
  seed        = 20260722,
  n_bootstrap = 10000
)

COHORT_LABEL <- c(core = "Core set (adult/mixed-age, antitumor intent)", all = "All trials (any intent, any age)")
NCO_LABEL    <- c(instrument = "Instrument-confirmed NCO", any = "Any registered NCO")
