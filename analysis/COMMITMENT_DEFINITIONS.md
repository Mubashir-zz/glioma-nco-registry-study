# Commitment analysis — definitions written down 2 December 2026

Written after the initial analysis (registration of a named cognitive instrument in the analyzed record) and after an
independent internal review; before the manuscript was submitted anywhere. Exploratory. Code: R/05_measurement_reporting.R
(block "Commitment analysis frozen 2 Dec 2026") and tests/verify_independent.py.

1. Commitment (primary rule): the first registry version that names a cognitive instrument is dated on or before the study
   start date, the instrument is a formal neuropsychological test or battery (anything other than the MMSE or MoCA alone),
   and that version states a baseline assessment and at least one follow-up time, or a repeating interval (window rule as in
   Table S2). Instrument class and schedule are coded from the text of that first naming version.
2. Lenient rule: as 1, but any closed time frame in the first naming version counts (fixed time point, list of times,
   repeating interval, window ending at a fixed time). Open-ended frames ("up to", "until", "end of treatment") and no time
   frame do not. Lenient = primary OR closed time frame. Coding: data/adjudication/schedule_any_fixed_time_rule.csv,
   applied mechanically to the deposited first-version assessment-time text.
3. Kept: the instrument is still named in the analyzed record (not deleted). Reported with the time from study start to the
   data lock (21 Oct 2026), because "kept" can only describe the record so far.
4. Trials able to commit: first registered version dated on or before the study start (same month counts when the start is
   given only as a month). Proportions are given for all 345 trials and for these trials.
5. Era of start: before 2005; 2005–2016; 2017 or later (FDAAA Final Rule effective 18 Jan 2017).
6. ICCTF core battery: HVLT-R, TMT and COWA all named in the analyzed record; reported with the date the instrument was
   first named in the registry, not the study start year.
7. Groups by randomized comparison: surgical technique or extent, or therapy placed by a neurosurgical procedure; radiotherapy;
   neither. Trials in both surgical and radiotherapy groups count in both. Descriptive; no formal test between groups.
