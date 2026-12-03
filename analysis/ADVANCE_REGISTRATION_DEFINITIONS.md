# Advance registration of cognitive testing: definitions

Written down 2 December 2026, after the first analysis (registration of a named cognitive instrument in the analyzed
record) and after two internal hostile reviews; before submission. Exploratory. Code: `analysis/R/05_measurement_reporting.R` and
`analysis/tests/verify_independent.py`. Earlier name of this analysis: "commitment".

1. Advance registration (primary rule): a formal neuropsychological test or battery (anything other than the MMSE or MoCA
   alone) with assessment times, named in a registry version dated on or before the study start date (day precision).
   Assessment times = a baseline plus at least one follow-up time, or a repeating interval. A time frame written as a
   window counts only when it starts at a baseline and ends at a fixed time; a follow-up time given as a window after a
   pre-treatment baseline ("before and within 10 days after surgery", SONOFLUO) counts. Class and times are coded from the
   first version that names the instrument.
2. Start given only as a month: only a version from an earlier month counts. A version in the same month counts as before
   the start for neither the trial (denominator) nor the instrument (numerator). Counted in a sensitivity analysis.
3. Denominator: trials whose first registered version is dated on or before the start (same rule as 2). 209 of 345.
4. Retained: the instrument is still named in the analyzed record. Reported with the time from start to the data lock
   (21 Oct 2026), because "retained" describes the record so far.
5. Sensitivity analyses (Table 3), one rule changed at a time:
   - same month counted (trial and instrument);
   - Bilingual Aphasia Screening Test classed as screening (SONOFLUO);
   - lenient rule: any closed time frame (fixed time, list of times, repeating interval, window ending at a fixed time),
     with or without a baseline; open-ended frames ("up to", "until", end of treatment) do not count;
   - lenient rule with the same month counted;
   - strict rule: no window counts, including a follow-up window (`data/adjudication/schedule_window_rule.csv`:
     NCT05708352 and NCT05475522);
   - class and times from the version in force at the start (`data/adjudication/commitment_version_at_start.csv`).
6. Groups: surgical = surgical technique or extent, or a therapy delivered by a neurosurgical procedure; the technique or
   extent subset is also shown; radiotherapy; neither. Trials in both surgical and radiotherapy groups count in both.
   Descriptive; no formal test between groups.
7. Era of start: before 2005; 2005–2016; 2017 or later (FDAAA Final Rule effective 18 Jan 2017).
8. ICCTF core battery: HVLT-R, TMT and COWA all named in the analyzed record; reported with the date first named.
