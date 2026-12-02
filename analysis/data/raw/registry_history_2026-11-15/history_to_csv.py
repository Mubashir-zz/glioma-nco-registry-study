# Converts the record-history service output (history_service_output_2026-11-15.json, one object per trial, produced by
# history_browser_script.js) into registration_history_all_trials.csv. Usage: python3 history_to_csv.py
import json, csv, re
R = json.load(open("history_service_output_2026-11-15.json"))
cols = ["NCT", "First_version_date", "Versions", "Outcome_versions_checked", "First_version_with_named_instrument",
        "Date_named_instrument_first_registered", "Named_instrument_versions", "Current_named_instrument",
        "First_version_with_cognitive_wording", "Date_cognitive_wording_first_registered", "Versions_with_cognitive_wording",
        "Current_cognitive_wording", "Start_date", "Start_date_type", "Registered_text_at_first_named_instrument"]
with open("registration_history_all_trials.csv", "w", newline="") as f:
    w = csv.writer(f); w.writerow(cols)
    for r in R:
        nm, wd = r["named"], r["word"]
        w.writerow([r["id"], r["first_date"], r["n_versions"], r["outcome_versions"],
                    nm[0][0] if nm else "", nm[0][1] if nm else "", ";".join(f"{v}:{d}" for v, d in nm),
                    str(r["current_named"]).upper(), wd[0][0] if wd else "", wd[0][1] if wd else "", len(wd),
                    str(r["current_word"]).upper(), r["start"], r["start_type"], re.sub(r"\s*\n\s*", " ", r["first_named_text"] or "")])
