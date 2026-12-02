# Do randomized high-grade glioma trials commit in advance to measuring cognition?

Data and code for a meta-epidemiological study of 345 randomized glioblastoma and high-grade glioma trials registered on
ClinicalTrials.gov (Khan MA, Young JS, Man W; manuscript in preparation).

The question: surgery, radiotherapy and several systemic therapies for high-grade glioma can harm cognition. Before a trial
starts, does its registration commit to a formal cognitive test with fixed assessment times? Is that commitment kept? And do
trials that randomize surgery or radiotherapy commit more often than other trials?

To answer it I read every archived version of every registry record, not only the current one. That gives a five-step
"commitment cascade" for each trial: a cognitive instrument named in any version; named before the study started; a formal
neuropsychological test named before the study started; a formal test with assessment times named before the study started;
and that commitment still present in the analyzed record. Registrations that deleted an instrument, or added one late, are
followed to registry results and publications, and the publications of completed trials with no registered cognitive
instrument are checked for cognitive testing the registry never mentioned.

Because only a trial registered by its start date can commit before it starts, commitment is also reported for those
trials, under a strict schedule rule (baseline plus follow-up) and a lenient one (any closed time frame). The definitions
were written down on 2 December 2026 and are in `analysis/COMMITMENT_DEFINITIONS.md`.

Every number in the paper comes out of this pipeline. Nothing is typed by hand.

## Reproduce

Requirements: R ≥ 4.3 with `here`, `jsonlite`, `logistf`, `sandwich`, `lmtest`, `readxl`, `writexl`, `ggplot2`,
`patchwork`, `ragg`, `testthat`. For the independent check, Python 3 with `numpy`, `scipy` and `openpyxl`.

```
cd analysis
Rscript run_all.R                              # last line must read ALL CHECKS PASSED
python3 tests/verify_independent.py . --compare  # recomputes the numbers in Python; expects 0 mismatches
```

`run_all.R` runs the analysis on the frozen registry files (no internet needed). Numbers go to `analysis/output/numbers_*.csv`;
the trial-level workbook and Figures 1–3 go to `documents/`. The second-rater forms are read from `documents/` (set
`GBM_DOC_DIR` to use another folder).

## Layout

| Path | What it holds |
|---|---|
| `analysis/R/00_config.R` | Every analysis choice: cohort, outcome definitions, model, dates |
| `analysis/R/01`–`08` | Search reconstruction, trial dataset, primary analysis, sensitivity analyses, registry history and reporting (commitment cascade, changed registrations, publication check, ICCTF battery), rater agreement, workbook, tables and figures |
| `analysis/R/00*_ONLINE.R` | Re-download searches 1 to 4 (not run by `run_all.R`) |
| `analysis/data/raw/` | Frozen ClinicalTrials.gov downloads (searches 1–4), the record history of every record, and the registry and literature checks |
| `analysis/data/adjudication/` | Every manual decision, one row per trial, with the text it rests on. Includes search 5 (completeness check with general brain tumor terms), `registration_change_followthrough.csv` (the 14 changed registrations) and `unregistered_cognition_check.csv` (publication check of 63 completed trials) |
| `analysis/data/derived/` | Analysis dataset rebuilt by `R/02_build_trials.R` |
| `analysis/data/second_rater/` | Sample manifest for the second rater |
| `analysis/tests/` | Locked expected values (`test_results.R`) and the independent Python recomputation |
| `analysis/output/` | Number register, model tables, Table 1 and 2 data, run log |
| `documents/` | Second-rater forms (independent coding by W.M.), trial-level workbook with every decision, Figures 1–3 |

## Searches (ClinicalTrials.gov API v2, records first posted on or before 10 August 2026)

- Search 1 (21 Oct 2026): glioblastoma and high-grade glioma condition terms; interventional; randomized; phase 2 or 3 — 364 records.
- Search 2 (15 Nov 2026): adds the term glioma and phase "not applicable" — 566 records, 203 new.
- Search 3 (16 Nov 2026): records with no allocation field (randomization read from the record text) — 102 records.
- Search 4 (16 Nov 2026): phase 4 — 7 records.
- 676 unique records → 81 phase 1/2 removed → 595 screened → 250 excluded → 345 trials.
- Search 5 (2 Dec 2026, completeness check): general brain tumor terms — 1,232 records, 583 not seen before, none eligible.

Full query strings are in `analysis/data/raw/search_*/` and `analysis/data/adjudication/search5_completeness_2026-12-01/query.txt`.

## Earlier version

An earlier version of this repository held a 289-trial analysis of the current registry records only. It was replaced in
December 2026 by this pipeline; the old files remain in the git history.

## Licence

Code: MIT (`LICENSE`). Data and coding decisions: CC BY 4.0 (`DATA_LICENSE.md`). Registry records are public
ClinicalTrials.gov data.
