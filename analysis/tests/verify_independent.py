# Independent recomputation (Python) of the locked test values, from the raw and adjudication files only.
# Does not read data/derived or the R pipeline's numbers. Prints KEY = VALUE lines whose keys match the R number
# register, so the two implementations can be compared one key at a time.
# Usage: python3 tests/verify_independent.py <project dir> [--compare]
import sys, os, csv, json, glob, re, math
import numpy as np
sys.path.insert(0, os.path.dirname(__file__))
from firth import firth
from scipy.stats import norm, binomtest

P = sys.argv[1]
rd = lambda *a: list(csv.DictReader(open(os.path.join(P, *a), encoding="utf-8")))
OUT = {}
def put(k, v): OUT[k] = v

# ---- registry records (search 1 frozen 21 Oct 2026; search 2 records retrieved 15 Nov 2026) ----
reg = {}
for f in sorted(glob.glob(os.path.join(P, "data/raw/ctgov_records_2026-10-21/*.json")) +
                glob.glob(os.path.join(P, "data/raw/ctgov_records_2026-11-15/supp_chunk_*.json")) +
                glob.glob(os.path.join(P, "data/raw/ctgov_records_2026-11-16/*.json"))):
    j = json.load(open(f))
    for s in (j["studies"] if isinstance(j, dict) else j):
        reg.setdefault(s["protocolSection"]["identificationModule"]["nctId"], s)
def age(x):
    if not x: return None
    m = re.match(r"^(\d+)\s*(Year|Month|Week|Day)", x)
    if not m: return None
    v = float(m.group(1)); return {"Year": v, "Month": v / 12, "Week": v / 52, "Day": v / 365}[m.group(2)]
def outtext(p):
    om = p.get("outcomesModule", {}); parts = []
    for k in ("primaryOutcomes", "secondaryOutcomes", "otherOutcomes"):
        for o in om.get(k, []) or []:
            parts.append(o.get("measure", "") + " || " + o.get("description", "") + " || TF " + o.get("timeFrame", ""))
    return " ## ".join(parts)

v1 = rd("data/raw/analysis_v1/gbm_all_therapy_analysis_287.csv")
xc = rd("data/adjudication/expanded_trials_coding.csv")
sc = rd("data/adjudication/supplementary_trials_coding.csv")
nc = rd("data/adjudication/search3_search4_trials_coding.csv")   # searches 3 (no allocation field) and 4 (phase 4)
for r in v1: r["src"] = "original"
for r in xc: r["src"] = "expanded"
for r in sc: r["src"] = "supplementary"
for r in nc: r["src"] = "s34"
T = v1 + xc + sc + nc
assert len({r["NCT"] for r in T}) == len(T) == 369
intent = {r["NCT"] for r in rd("data/adjudication/intervention_intent.csv")}
hq = {r["NCT"]: int(r["HRQoL_named"]) for r in rd("data/adjudication/hrqol_instrument_check.csv")}
cmpf = {r["NCT"]: r for r in rd("data/adjudication/comparison_type.csv")}
nq = {r["NCT"]: r for r in rd("data/adjudication/nco_measurement_quality.csv")}
man = {r["NCT"]: r["Setting"] for r in rd("data/adjudication/setting_manual.csv")}

REC = r"\b(recurren\w*|relaps\w*|progressi(ve|on)\b|refractory|second[- ]line|re-?irradiat\w*|salvage|previously treated|after failure|first recurrence)"
NEW = (r"\b(newly[- ]diagnosed|new(ly)? diagnosis|first[- ]line|de novo|untreated|primary (treatment|therapy)|"
       r"initial (treatment|therapy)|adjuvant|post-?operative|after (surgery|resection)|following (surgery|resection)|"
       r"concurrent (chemo)?radio|chemoradio\w*|standard (radio|chemoradio)|radiotherapy plus|stupp)")
def cls(t):
    r = re.search(REC, t, re.I) is not None; n = re.search(NEW, t, re.I) is not None
    return "mixed" if r and n else "recurrent" if r else "newly" if n else None

for r in T:
    n = r["NCT"]; s = reg.get(n)
    r["ctgov"] = n.startswith("NCT")
    if s:
        p = s["protocolSection"]; el = p.get("eligibilityModule", {}); sm = p["statusModule"]
        r["min"] = age(el.get("minimumAge")); r["max"] = age(el.get("maximumAge"))
        r["otext"] = outtext(p); r["has_out"] = r["otext"] != ""
        r["start"] = sm.get("startDateStruct", {}).get("date")
        r["pc"] = sm.get("primaryCompletionDateStruct", {}).get("date"); r["pc_type"] = sm.get("primaryCompletionDateStruct", {}).get("type")
        r["status"] = sm.get("overallStatus"); r["lup"] = sm["lastUpdatePostDateStruct"]["date"]
        title = p["identificationModule"].get("briefTitle", "") + " " + p["identificationModule"].get("officialTitle", "")
        r["posted_cog"] = None
        if s.get("hasResults"):
            pat = (r"cogn|neuropsych|memory|MMSE|mini[- ]mental|MoCA|montreal|HVLT|hopkins|trail|COWA|verbal fluency|NCF|wechsler|"
                   r"clinical trial battery|\bd2\b|aphasia|stroop|digit span|symbol digit|CVLT|WAIS|FSIQ|full[- ]scale IQ|neurocog ?fx")
            r["posted_cog"] = any(re.search(pat, (o.get("title", "") + " " + o.get("description", "")), re.I)
                                  for o in s["resultsSection"]["outcomeMeasuresModule"].get("outcomeMeasures", []))
    else:
        r["min"] = r["max"] = None; r["has_out"] = True; title = r["Brief_Title"]; r["otext"] = ""
    r["ped"] = r["ctgov"] and r["max"] is not None and r["max"] <= 21
    r["anti"] = n not in intent
    r["setting"] = man.get(n) or cls(title)
    r["nco"] = int(r["NCO_strict"]); r["nco_any"] = int(r["NCO"])
    r["hq"] = hq.get(n, int(r["HRQoL"]) if r["HRQoL"] not in ("", "NA") else None)
    c = cmpf.get(n, {}); r["surg"] = c.get("Surgical_comparison", "No"); r["rt"] = c.get("RT_comparison", "No") == "Yes"
    r["Year"] = int(r["Year"])
    if r["nco_any"]:
        assert (nq[n]["Instrument_class"] != "domain named, no instrument") == bool(r["nco"]), n

def wilson(k, n, z=norm.ppf(.975)):
    p = k / n; den = 1 + z * z / n; ctr = (p + z * z / (2 * n)) / den
    h = z * math.sqrt(p * (1 - p) / n + z * z / (4 * n * n)) / den
    return 100 * p, 100 * max(0, ctr - h), 100 * min(1, ctr + h)
def newcombe(x, y):
    n = len(x); a = sum(1 for i, j in zip(x, y) if i and j); b = sum(1 for i, j in zip(x, y) if not i and j)
    c = sum(1 for i, j in zip(x, y) if i and not j); d = n - a - b - c
    py, px = (a + b) / n, (a + c) / n
    _, ly, hy = [v / 100 for v in wilson(a + b, n)]; _, lx, hx = [v / 100 for v in wilson(a + c, n)]
    num = a * d - b * c
    if num > 0: num = max(num - n / 2, 0)
    den = (a + b) * (c + d) * (a + c) * (b + d); phi = num / math.sqrt(den) if den else 0
    dd = py - px
    lo = dd - math.sqrt((py - ly) ** 2 - 2 * phi * (py - ly) * (hx - px) + (hx - px) ** 2)
    hi = dd + math.sqrt((hy - py) ** 2 - 2 * phi * (hy - py) * (px - lx) + (px - lx) ** 2)
    return (a, b, c, d), 100 * dd, 100 * lo, 100 * hi

def cohort(search="full"):
    keep = {"full": lambda r: True, "oct21": lambda r: r["src"] in ("original", "expanded"), "original": lambda r: r["src"] == "original",
            "search12": lambda r: r["src"] != "s34", "phase23": lambda r: r["Phase"] in ("PHASE2", "PHASE2/PHASE3", "PHASE3")}[search]
    return [r for r in T if r["ctgov"] and not r["ped"] and r["anti"] and keep(r)]
def model(C, extra=None, spons=None):
    names = ["int", "Acad", "Gov", "Phase3", "Newly", "year_c"] + ([extra] if extra else [])
    ym = np.mean([r["Year"] for r in C]); sp = spons or (lambda r: r["Sponsor_Class"])
    X = np.array([[1, sp(r).startswith("Academic"), sp(r).startswith("Government"), r["Phase"] == "PHASE3",
                   r["setting"] == "newly", r["Year"] - ym] + ([r["rt"]] if extra else []) for r in C], float)
    y = np.array([r["nco"] for r in C], float)
    return firth(X, y, names)
def put_or(tag, res, terms=("Acad", "Gov", "Phase3", "Newly", "year_c", "RT_cmp")):
    key = {"Acad": "Sponsor_ClassAcademic_Investigator_Initiated", "Gov": "Sponsor_ClassGovernment_Cooperative_Group",
           "Phase3": "Phase3", "Newly": "Newly", "year_c": "year_c", "RT_cmp": "RT_cmp"}
    for a, b, c, d, e in res:
        if a in terms: put(f"{tag}_or_{key[a]}_OR", b); put(f"{tag}_or_{key[a]}_lo", c); put(f"{tag}_or_{key[a]}_hi", d); put(f"{tag}_or_{key[a]}_p", e)

# ---- prevalence, paired comparison, primary model: primary and search sensitivity cohorts ----
for tag, search in (("primary", "full"), ("search12", "search12"), ("oct21", "oct21"), ("phase23", "phase23"), ("origterms", "original")):
    C = cohort(search); N = len(C); k = sum(r["nco"] for r in C)
    put(f"{tag}_N", N); put(f"{tag}_nco_n", k)
    for nm, v in zip(("pct", "lo", "hi"), wilson(k, N)): put(f"{tag}_nco_{nm}", v)
    for lv in ("Primary", "Secondary", "Exploratory"): put(f"{tag}_nco_{lv.lower()}", sum(1 for r in C if r["nco"] and r["NCO_Designation"] == lv))
    h = [r["hq"] for r in C]; assert None not in h
    put(f"{tag}_hrqol_n", sum(h)); put(f"{tag}_hrqol_N", N)
    for nm, v in zip(("pct", "lo", "hi"), wilson(sum(h), N)): put(f"{tag}_hrqol_{nm}", v)
    cells, dd, lo, hi = newcombe([r["nco"] for r in C], h)
    put(f"{tag}_pair_both", cells[0]); put(f"{tag}_pair_hrqol_only", cells[1]); put(f"{tag}_pair_nco_only", cells[2]); put(f"{tag}_pair_neither", cells[3])
    put(f"{tag}_pair_diff", dd); put(f"{tag}_pair_lo", lo); put(f"{tag}_pair_hi", hi)
    put(f"{tag}_exact_mcnemar_p", binomtest(cells[2], cells[1] + cells[2], 0.5).pvalue)
    for s, lab in (("Industry", "Industry"), ("Academic", "Academic_Investigator_Initiated"), ("Government", "Government_Cooperative_Group")):
        g = [r for r in C if r["Sponsor_Class"].startswith(s)]; put(f"{tag}_sponsor_{lab}_n", sum(r["nco"] for r in g)); put(f"{tag}_sponsor_{lab}_N", len(g))
    yrs = sorted(r["Year"] for r in C); put(f"{tag}_year_min", yrs[0]); put(f"{tag}_year_max", yrs[-1]); put(f"{tag}_year_median", float(np.median(yrs)))
    res, lr = model(C); put_or(tag, res); put(f"{tag}_model_lr_chisq", lr); put(f"{tag}_model_events", k)

C = cohort(); N = len(C); YV = lambda r: r["nco"]
pc_ = cohort()
put("supplementary_eligible_n", sum(r["src"] == "supplementary" for r in C)); put("supplementary_nco_n", sum(r["nco"] for r in C if r["src"] == "supplementary"))
put("search34_eligible_n", sum(r["src"] == "s34" for r in C)); put("search34_nco_n", sum(r["nco"] for r in C if r["src"] == "s34"))
put("primary_phase4_n", sum(r["Phase"] == "PHASE4" for r in C)); put("primary_phase4_nco_n", sum(r["nco"] for r in C if r["Phase"] == "PHASE4"))
put("primary_phaseNA_n", sum(r["Phase"] == "NOT_APPLICABLE" for r in C)); put("primary_phaseNA_nco_n", sum(r["nco"] for r in C if r["Phase"] == "NOT_APPLICABLE"))
put("broad_N", len(T)); put("broad_nco_n", sum(r["nco_any"] for r in T))
put("primary_hrqol_coded_n", sum(int(r["HRQoL"]) for r in C if r["HRQoL"] not in ("", "NA")))

# ---- secondary analyses ----
res, _ = model(C, "RT_cmp"); put_or("model_plus_rtcmp", res)
for s, lab in (("Industry", "industry"), ("Academic", "academic"), ("Government", "government")):
    put(f"rtcmp_{lab}_n", sum(1 for r in C if r["rt"] and r["Sponsor_Class"].startswith(s)))
for st, lab in (("newly", "newly"), ("recurrent", "recurrent")):
    g = [r for r in C if r["setting"] == st]; put(f"setting_{lab}_N", len(g)); put(f"setting_{lab}_nco", sum(r["nco"] for r in g))
g = [r for r in C if r["setting"] not in ("newly", "recurrent")]; put("setting_mixed_unclear_N", len(g)); put("setting_mixed_unclear_nco", sum(r["nco"] for r in g))
put("radiation_total", sum(int(r["Radiation"]) for r in C)); put("radiation_newly", sum(int(r["Radiation"]) for r in C if r["setting"] == "newly"))
grp = {"surgical_technique": lambda r: r["surg"] == "technique", "neurosurgical_any": lambda r: r["surg"] in ("technique", "neurosurgical delivery"),
       "rt_comparison": lambda r: r["rt"], "newly_phase3": lambda r: r["setting"] == "newly" and r["Phase"] == "PHASE3"}
for gname, f in grp.items():
    g = [r for r in C if f(r)]; put(f"grp_{gname}_N", len(g)); put(f"grp_{gname}_nco", sum(r["nco"] for r in g))
U = [r for r in C if grp["neurosurgical_any"](r) or grp["rt_comparison"](r) or grp["newly_phase3"](r)]
put("grp_critical_union_N", len(U)); put("grp_critical_union_nco", sum(r["nco"] for r in U))
put("grp_other_N", N - len(U)); put("grp_other_nco", sum(r["nco"] for r in C) - sum(r["nco"] for r in U))
put("newly_phase3_N", OUT["grp_newly_phase3_N"]); put("newly_phase3_nco", OUT["grp_newly_phase3_nco"])
g = [r for r in C if r["Year"] >= 2005]; put("reg2005_N", len(g)); put("reg2005_nco", sum(r["nco"] for r in g))
for nm, v in zip(("pct", "lo", "hi"), wilson(sum(r["nco"] for r in g), len(g))): put(f"reg2005_{nm}", v)
# surgical-technique trials of the kinds the text names as registering no cognitive instrument
KINDS = (r"fluoresc", r"intraoperative MRI", r"^awake (vs|craniotomy vs)", r"laser interstitial", r"vs biopsy then radiotherapy",
         r"^(repeat resection|surgery followed by second-line|surgical resection before bevacizumab)")
g = [r for r in C if r["NCT"] in cmpf and cmpf[r["NCT"]]["Surgical_comparison"] == "technique"
     and any(re.search(k, cmpf[r["NCT"]]["Randomized_contrast"], re.I) for k in KINDS)]
put("surg_named_kinds_N", len(g)); put("surg_named_kinds_nco", sum(r["nco"] for r in g))
# ICCTF core battery, matched in the registered outcome text itself (independent of the extracted instrument list)
def core_b(r):
    t = r["otext"]
    return r["nco"] == 1 and bool(re.search(r"hopkins verbal|HVLT", t, re.I)) and bool(re.search(r"trail[- ]ma(r)?king|\bTMT\b", t, re.I)) \
        and bool(re.search(r"controlled oral word|\bCOWAT?\b", t, re.I))
cb = [r for r in C if core_b(r)]; put("icctf_core_n", len(cb))
assert ";".join(sorted(r["NCT"] for r in cb)) == R["icctf_core_ids"] if "R" in globals() and "icctf_core_ids" in R else True
for nm, f in (("pre", lambda r: r["Year"] <= 2011), ("post", lambda r: r["Year"] >= 2012)):
    g = [r for r in C if f(r)]; k = sum(core_b(r) for r in g)
    put(f"icctf_{nm}_N", len(g)); put(f"icctf_{nm}_nco", sum(r["nco"] for r in g)); put(f"icctf_{nm}_core", k)
    for x, v in zip(("pct", "lo", "hi"), wilson(k, len(g))): put(f"icctf_{nm}_{x}", v)
g = [r for r in C if r["Year"] >= 2010]; put("post2010_N", len(g)); put("post2010_events", sum(r["nco"] for r in g))
W = [r for r in C if r["has_out"]]; put("no_outcome_N", N - len(W)); put("withoutcomes_N", len(W)); put("withoutcomes_nco", sum(r["nco"] for r in W))
for nm, v in zip(("pct", "lo", "hi"), wilson(sum(r["nco"] for r in W), len(W))): put(f"withoutcomes_{nm}", v)
for gname in ("neurosurgical_any", "surgical_technique", "rt_comparison"):
    g = [r for r in W if grp[gname](r)]; put(f"withoutcomes_{gname}_N", len(g)); put(f"withoutcomes_{gname}_nco", sum(r["nco"] for r in g))
cgs = {r["NCT"] for r in rd("data/adjudication/sponsor_cooperative_groups_registered_other.csv")}
res, _ = model(C, spons=lambda r: "Government/Cooperative Group" if r["NCT"] in cgs else r["Sponsor_Class"])
put_or("model_coopreclass", res, ("Acad", "Gov"))
put("coopother_N", sum(r["NCT"] in cgs for r in C)); put("coopother_nco", sum(r["nco"] for r in C if r["NCT"] in cgs))
mixed = [r for r in C if r["min"] is not None and r["min"] < 18]; put("primary_mixed_age_N", len(mixed)); put("primary_mixed_age_nco", sum(r["nco"] for r in mixed))
put("primary_nco_primary_rt", sum(1 for r in C if r["nco"] and r["NCO_Designation"] == "Primary" and r["rt"]))
put("grp_neurosurgical_any_formal", sum(1 for r in C if r["nco"] and r["surg"] in ("technique", "neurosurgical delivery") and nq[r["NCT"]]["Instrument_class"] == "formal test or battery"))
put("primary_phaseNA_neurosurg", sum(1 for r in C if r["Phase"] == "NOT_APPLICABLE" and r["surg"] in ("technique", "neurosurgical delivery")))
put("primary_phaseNA_rt_only", sum(1 for r in C if r["Phase"] == "NOT_APPLICABLE" and r["rt"] and r["surg"] not in ("technique", "neurosurgical delivery")))
put("primary_nco_primary_neurosurg", sum(1 for r in C if r["nco"] and r["NCO_Designation"] == "Primary" and r["surg"] in ("technique", "neurosurgical delivery")))
ped = [r for r in T if r["ctgov"] and r["ped"] and r["anti"]]; put("pediatric_N", len(ped))
# withdrawn trials and trials with a registered enrolment of zero (sensitivity analysis)
wdf = lambda r: r["status"] == "WITHDRAWN" or r["Enrollment"] in ("0", "0.0")
put("withdrawn_N", sum(r["status"] == "WITHDRAWN" for r in C)); put("zero_enrol_N", sum(r["Enrollment"] in ("0", "0.0") for r in C))
put("withdrawn_or_zero_N", sum(wdf(r) for r in C)); put("withdrawn_or_zero_nco", sum(r["nco"] for r in C if wdf(r)))
ND = [r for r in C if not wdf(r)]; put("nowd_N", len(ND)); put("nowd_nco", sum(r["nco"] for r in ND))
for nm, v in zip(("pct", "lo", "hi"), wilson(sum(r["nco"] for r in ND), len(ND))): put(f"nowd_{nm}", v)
for gname in ("neurosurgical_any", "surgical_technique", "rt_comparison"):
    g = [r for r in ND if grp[gname](r)]; put(f"nowd_{gname}_N", len(g)); put(f"nowd_{gname}_nco", sum(r["nco"] for r in g))
res, _ = model(ND); put_or("model_nowd", res, ("Acad", "Gov"))
# leave one trial out: industry trials with an NCO and their influence on the academic-vs-industry OR
from firth import fit as ffit
def acad(Cx):
    ym = np.mean([r["Year"] for r in Cx])
    X = np.array([[1, r["Sponsor_Class"].startswith("Academic"), r["Sponsor_Class"].startswith("Government"), r["Phase"] == "PHASE3",
                   r["setting"] == "newly", r["Year"] - ym] for r in Cx], float)
    return float(np.exp(ffit(X, np.array([r["nco"] for r in Cx], float))[1]))
full_acad = acad(C); loo = [acad(C[:i] + C[i + 1:]) for i in range(len(C))]
shift = [abs(math.log(x) - math.log(full_acad)) for x in loo]
IND = [i for i, r in enumerate(C) if r["Sponsor_Class"] == "Industry" and r["nco"]]
put("loo_ind_nco_n", len(IND)); put("loo_ind_nco_or_min", min(loo[i] for i in IND)); put("loo_ind_nco_or_max", max(loo[i] for i in IND))
put("loo_ind_nco_are_top", int(set(sorted(range(len(C)), key=lambda i: -shift[i])[:len(IND)]) == set(IND)))
put("loo_other_or_max_shift", max(shift[i] for i in range(len(C)) if i not in IND))
put("loo_ind_nco_withdrawn", sum(C[i]["status"] == "WITHDRAWN" for i in IND))
put("loo_ind_nco_withdrawn_enrol_zero", sum(C[i]["status"] == "WITHDRAWN" and C[i]["Enrollment"] in ("0", "0.0") for i in IND))
en = sorted(float(r["Enrollment"]) for r in C if r["Enrollment"] not in ("", "NA") and float(r["Enrollment"]) > 0)
put("t1_enrol_n", len(en)); put("t1_enrol_missing", sum(r["Enrollment"] in ("", "NA") for r in C)); put("t1_enrol_zero", sum(r["Enrollment"] in ("0", "0.0") for r in C)); put("t1_enrol_median", float(np.median(en))); put("t1_enrol_q1", float(np.percentile(en, 25))); put("t1_enrol_q3", float(np.percentile(en, 75)))
none = [r for r in C if not (r["surg"] in ("technique", "neurosurgical delivery") or r["rt"])]
put("t1_none_N", len(none)); put("t1_none_nco", sum(r["nco"] for r in none))
dl = [r for r in C if r["surg"] == "neurosurgical delivery"]; put("t1_delivery_N", len(dl)); put("t1_delivery_nco", sum(r["nco"] for r in dl))
put("t1_rt_and_neurosurgical_overlap", sum(1 for r in C if r["rt"] and r["surg"] == "neurosurgical delivery"))

# ---- measurement quality (analysed record) ----
pn = [r for r in C if r["nco"]]
put("primary_any_nco", sum(r["nco_any"] for r in C))
put("primary_formal", sum(nq[r["NCT"]]["Instrument_class"] == "formal test or battery" for r in C if r["nco_any"]))
put("primary_schedule_yes", sum(nq[r["NCT"]]["Schedule_prespecified"] == "Yes" for r in C if r["nco_any"]))
put("primary_nco_formal", sum(nq[r["NCT"]]["Instrument_class"] == "formal test or battery" for r in pn))
put("primary_nco_screening", sum(nq[r["NCT"]]["Instrument_class"] == "screening instrument only" for r in pn))
put("primary_nco_schedule_yes", sum(nq[r["NCT"]]["Schedule_prespecified"] == "Yes" for r in pn))
put("primary_nco_formal_and_schedule", sum(nq[r["NCT"]]["Instrument_class"] == "formal test or battery" and nq[r["NCT"]]["Schedule_prespecified"] == "Yes" for r in pn))
allnco = [r for r in T if r["nco_any"]]
put("all_any_nco", len(allnco))
for c_, lab in (("formal test or battery", "formal"), ("screening instrument only", "screening"), ("domain named, no instrument", "domain_only")):
    put(f"all_{lab}", sum(nq[r["NCT"]]["Instrument_class"] == c_ for r in allnco))
put("all_schedule_yes", sum(nq[r["NCT"]]["Schedule_prespecified"] == "Yes" for r in allnco))

# ---- registration history: every version up to the analysed record ----
NAMED = re.compile(r"(mini[- ]?mental|\bMMSE|\bMoCA\b|montreal cognitive|\bHVLT|hopkins'? verbal|trail[- ]making|\bTMT\b|\bCOWA|controlled oral word|"
                   r"\bCVLT|california verbal|digit span|digit symbol|symbol digit|stroop|finger tapping|wechsler|weschler|\bWISC|\bWAIS|"
                   r"clinical trial battery|\bBLTT|brain lesion tracking|verbal memory test|CNS vital signs|brief visuospatial|verbal fluency|"
                   r"western aphasia|aphasia battery|aphasia examination|\bCANTAB|neurocog ?fx|\bd2[- ]test|\bd2 test|full[- ]scale IQ|\bFSIQ)", re.I)
H = {r["NCT"]: r for r in rd("data/raw/registry_history_2026-11-15/registration_history_all_trials.csv")}
for r in rd("data/adjudication/registration_history_searches3_4.csv"):
    assert r["NCT"] not in H; H[r["NCT"]] = r
FV = {r["NCT"]: r for r in rd("data/adjudication/registration_first_named_version.csv")}
def lup(x): return x + "-28" if len(x) == 7 else x
def timing(named, start):
    if len(start) == 10: return "prospective" if named <= start else "retrospective"
    return "prospective" if named[:7] < start else ("retrospective" if named[:7] > start else "uncertain")
hist = {}
for r in T:
    if not r["ctgov"]: continue
    hh = H[r["NCT"]]; vs = []
    if hh["Named_instrument_versions"]:
        vs = [(int(a), b) for a, b in (x.split(":") for x in hh["Named_instrument_versions"].split(";")) if b <= lup(r["lup"])]
    valid = FV.get(r["NCT"], {}).get("Valid_match") == "Yes"
    first = min(vs) if (vs and valid) else None
    frozen = valid and NAMED.search(r["otext"]) is not None
    assert not (frozen and first is None), r["NCT"]
    hist[r["NCT"]] = dict(first=first, frozen=frozen, removed=first is not None and not frozen,
                          reg=timing(first[1], r["start"]) if first else None,
                          cls=FV.get(r["NCT"], {}).get("Instrument_class_first_named"), sch=FV.get(r["NCT"], {}).get("Schedule_first_named"))
put("history_named_after_freeze_only", sum(1 for r in T if r["ctgov"] and H[r["NCT"]]["Named_instrument_versions"] and
                                           not [1 for x in H[r["NCT"]]["Named_instrument_versions"].split(";") if x.split(":")[1] <= lup(r["lup"])]))
Hp = [hist[r["NCT"]] for r in C]
put("history_ever_named", sum(h["first"] is not None for h in Hp)); put("history_removed_named", sum(h["removed"] for h in Hp))
put("history_removed_named_prospective", sum(h["removed"] and h["reg"] == "prospective" for h in Hp))
pa = [h for h in Hp if h["reg"] == "prospective"]
put("prereg_any_n", len(pa))
for nm, v in zip(("pct", "lo", "hi"), wilson(len(pa), N)): put(f"prereg_any_{nm}", v)
put("prereg_any_removed", sum(h["removed"] for h in pa))
put("prereg_any_formal", sum(h["cls"] == "formal test or battery" for h in pa)); put("prereg_any_schedule", sum(h["sch"] == "Yes" for h in pa))
pfs = [h for h in pa if h["cls"] == "formal test or battery" and h["sch"] == "Yes"]
put("prereg_formal_schedule_n", len(pfs))
for nm, v in zip(("pct", "lo", "hi"), wilson(len(pfs), N)): put(f"prereg_formal_schedule_{nm}", v)
loc = lambda r: grp["neurosurgical_any"](r) or grp["rt_comparison"](r)
for gname, f in (("neurosurg", grp["neurosurgical_any"]), ("rt", grp["rt_comparison"]), ("local", loc), ("other", lambda r: not loc(r))):
    G = [hist[r["NCT"]] for r in C if f(r)]
    put(f"cascade_{gname}_N", len(G)); put(f"cascade_{gname}_nco", sum(r["nco"] for r in C if f(r)))
    put(f"cascade_{gname}_ever", sum(h["first"] is not None for h in G)); put(f"cascade_{gname}_prereg", sum(h["reg"] == "prospective" for h in G))
    put(f"cascade_{gname}_prereg_formal", sum(h["reg"] == "prospective" and h["cls"] == "formal test or battery" for h in G))
    put(f"cascade_{gname}_prereg_fs", sum(h["reg"] == "prospective" and h["cls"] == "formal test or battery" and h["sch"] == "Yes" for h in G))
    put(f"cascade_{gname}_prereg_fs_kept", sum(h["reg"] == "prospective" and h["cls"] == "formal test or battery" and h["sch"] == "Yes" and not h["removed"] for h in G))
    _k = sum(h["reg"] == "prospective" and h["cls"] == "formal test or battery" and h["sch"] == "Yes" and not h["removed"] for h in G)
    _w = wilson(_k, len(G)); put(f"cascade_{gname}_kept_lo", _w[1]); put(f"cascade_{gname}_kept_hi", _w[2])
    if gname in ("local", "other"): continue
    put(f"prereg_any_{gname}", sum(h["reg"] == "prospective" for h in G))
    put(f"prereg_formal_schedule_{gname}", sum(h["reg"] == "prospective" and h["cls"] == "formal test or battery" and h["sch"] == "Yes" for h in G))
    put(f"history_removed_{gname}", sum(h["removed"] for h in G)); put(f"history_ever_named_{gname}", sum(h["first"] is not None for h in G))
hp = [(r, hist[r["NCT"]]) for r in pn]
put("history_checked", len(hp)); put("history_first_version", sum(h["first"][0] == 0 for r, h in hp))
put("history_added_before_completion", sum(h["first"][0] != 0 and h["first"][1] < lup(r["pc"]) for r, h in hp))
put("history_added_after_completion", sum(h["first"][0] != 0 and h["first"][1] >= lup(r["pc"]) for r, h in hp))
for st in ("prospective", "retrospective", "uncertain"):
    put({"prospective": "history_prospective_n", "retrospective": "history_retrospective_n", "uncertain": "history_uncertain_n"}[st], sum(h["reg"] == st for r, h in hp))
put("history_later_version_prospective", sum(h["first"][0] != 0 and h["reg"] == "prospective" for r, h in hp))
put("history_first_version_prospective", sum(h["first"][0] == 0 and h["reg"] == "prospective" for r, h in hp))
put("history_first_version_retrospective", sum(h["first"][0] == 0 and h["reg"] == "retrospective" for r, h in hp))

put("prereg_formal_schedule_neurosurg_removed", sum(h["reg"] == "prospective" and h["cls"] == "formal test or battery" and h["sch"] == "Yes" and h["removed"]
                                                    for r in C if grp["neurosurgical_any"](r) for h in [hist[r["NCT"]]]))
# strict schedule rule: no time window counts
SW = rd("data/adjudication/schedule_window_rule.csv")
wa = {r["NCT"] for r in SW if r["Record"] == "analysed record"}; wf = {r["NCT"] for r in SW if r["Record"] == "first naming version"}
put("strict_nco_schedule_yes", sum(nq[r["NCT"]]["Schedule_prespecified"] == "Yes" and r["NCT"] not in wa for r in pn))
put("strict_nco_formal_and_schedule", sum(nq[r["NCT"]]["Schedule_prespecified"] == "Yes" and nq[r["NCT"]]["Instrument_class"] == "formal test or battery" and r["NCT"] not in wa for r in pn))
pfs_s = [r for r in C if hist[r["NCT"]]["reg"] == "prospective" and hist[r["NCT"]]["cls"] == "formal test or battery"
         and hist[r["NCT"]]["sch"] == "Yes" and r["NCT"] not in wf]
put("strict_prereg_formal_schedule_n", len(pfs_s))
for nm, v in zip(("pct", "lo", "hi"), wilson(len(pfs_s), N)): put(f"strict_prereg_formal_schedule_{nm}", v)

# ---- second form (searches 2 to 4): agreement on the first rater's initial codes ----
import openpyxl
_dd = [d for d in (os.environ.get("GBM_DOC_DIR", ""), os.path.join(P, "..", "3 Current documents"), os.path.join(P, "..", "documents")) if d and os.path.isdir(d)][0]
wb = openpyxl.load_workbook(os.path.join(_dd, "Second rater form - searches 2 to 4 - completed by Dr Man.xlsx"), read_only=True, data_only=True)
def sheet(nm):
    rows = list(wb[nm].iter_rows(values_only=True)); return [dict(zip(rows[0], x)) for x in rows[1:] if x[1]]
Q, FR = sheet("Rating"), sheet("First registration")
cohortids = {r["NCT"] for r in C}; TT = {r["NCT"]: r for r in T}
def colv(row, pat): ks = [k for k in row if k and pat in k]; assert len(ks) == 1, pat; return row[ks[0]]
s3l = lambda s: s if s in ("newly", "recurrent") else "mixed/unclear"
def cmpl(r):
    s, t = r["surg"], r["rt"]
    return {"technique": "surgical technique", "neurosurgical delivery": "neurosurgical delivery"}.get(s, "") + (" + radiotherapy" if t and s in ("technique", "neurosurgical delivery") else ("radiotherapy" if t else "")) or "none"
CM2 = {"Surgical technique or extent": "surgical technique", "Neurosurgically delivered therapy": "neurosurgical delivery", "Radiotherapy": "radiotherapy",
       "Surgical technique + radiotherapy": "surgical technique + radiotherapy", "Neurosurgically delivered therapy + radiotherapy": "neurosurgical delivery + radiotherapy", "None of these": "none"}
RES2 = {(r["NCT"], r["Item"]): r["First_rater"] for r in rd("data/adjudication/rater_disagreements_resolved.csv") if r["Reason"].startswith("Second form")}
def first(nct, item, coded):
    if (nct, item) in RES2: return RES2[(nct, item)]
    return coded
pairs = {k: [] for k in ("nco", "hrqol", "setting", "cmp", "first_class", "first_schedule")}
for q in Q:
    n = q["Trial ID"]
    if n not in cohortids: continue
    r = TT[n]
    pairs["nco"].append((str(first(n, "NCO", r["nco"])), str(int(colv(q, "NCO (Yes") == "Yes"))))
    h2 = {"Yes": "1", "No": "0"}.get(colv(q, "HRQoL (Yes"))
    if h2 is not None: pairs["hrqol"].append((str(first(n, "HRQoL", r["hq"])), h2))
    w = {"Newly diagnosed": "newly", "Recurrent/progressive": "recurrent"}.get(colv(q, "Treatment setting"), "mixed/unclear")
    pairs["setting"].append((first(n, "Setting", s3l(r["setting"])), w))
    pairs["cmp"].append((first(n, "Comparison", cmpl(r)), CM2[colv(q, "What is randomized")]))
for q in FR:
    n = q["Trial ID"]; fvr = FV[n]
    pairs["first_class"].append((first(n, "First_class", fvr["Instrument_class_first_named"]), colv(q, "Instrument class").lower()))
    pairs["first_schedule"].append((first(n, "First_schedule", fvr["Schedule_first_named"]), colv(q, "Assessment schedule prespecified")))
def kappa(v):
    n = len(v); cats = sorted({x for p in v for x in p}); po = sum(a == b for a, b in v) / n
    pe = sum((sum(a == c for a, _ in v) / n) * (sum(b == c for _, b in v) / n) for c in cats)
    return (po - pe) / (1 - pe)
for k, v in pairs.items():
    put(f"kappa_r2_{k}_n", len(v)); put(f"agree_r2_{k}_n", sum(a == b for a, b in v)); put(f"kappa_r2_{k}", kappa(v))
put("kappa_r2_antitumor_n", len(Q))
SCRN = {r["NCT"]: r for f in ("supplementary_search_screening.csv", "allocation_missing_search_screening.csv", "phase4_search_screening.csv") for r in rd("data/adjudication", f)}
at = [(("No" if not TT[q["Trial ID"]]["anti"] else "Yes") if q["Trial ID"] in TT else ("No" if SCRN[q["Trial ID"]]["Exclusion_category"] in ("SUP", "DIA", "HSR") else "Yes"),
       colv(q, "Antitumor intent")) for q in Q]
put("agree_r2_antitumor_n", sum(a == b for a, b in at)); put("kappa_r2_antitumor", kappa(at))
put("r2_rating_N", len(Q)); put("r2_first_N", len(FR)); put("r2_rating_in_cohort", sum(q["Trial ID"] in cohortids for q in Q))

# ---- reporting: due only when completion is confirmed ----
pub = {r["NCT"]: r["Publication_status"] for r in rd("data/adjudication/reporting_publication_check.csv")}
def due(r):
    if r["status"] not in ("COMPLETED", "TERMINATED"): return False
    if r["pc_type"] is None: return r["pc"] is None or lup(r["pc"]) < "2024-10-21"
    return r["pc_type"] == "ACTUAL" and r["pc"] is not None and lup(r["pc"]) < "2024-10-21"
def unconfirmed(r):
    ok = r["status"] in ("COMPLETED", "TERMINATED") and r["pc_type"] == "ACTUAL"
    if r["pc_type"] is None and r["status"] in ("COMPLETED", "TERMINATED"): return False
    return (not ok) and r["pc"] is not None and lup(r["pc"]) < "2024-10-21"
def rstat(r): return "registry results posted" if r["posted_cog"] else pub[r["NCT"]]
for tag, X in (("primary_reporting_", pn), ("reporting_", [r for r in T if r["nco_any"]])):
    D = [r for r in X if r["ctgov"] and due(r)]
    put(tag + "nco_trials", len(X)); put(tag + "due", len(D)); put(tag + "completion_unconfirmed", sum(1 for r in X if r["ctgov"] and unconfirmed(r)))
    for st in ("registry results posted", "reported by arm in publication", "reported by arm in conference abstract only",
               "reported, not by randomized arm", "publication found, full text not accessible", "no results found"):
        put(tag + re.sub(r"[^a-z]+", "_", st), sum(rstat(r) == st for r in D))
    put(tag + "posted_other_registry", sum(rstat(r) == "registry results posted" and not r["posted_cog"] for r in D))
    put(tag + "unconfirmed_with_posted_results", sum(1 for r in X if r["ctgov"] and unconfirmed(r) and r["posted_cog"]))

D_ = [(r, hist[r["NCT"]]) for r in pn if due(r)]
put("history_first_version_due", sum(h["first"][0] == 0 for r, h in D_)); put("history_first_version_due_posted", sum(h["first"][0] == 0 and rstat(r) == "registry results posted" for r, h in D_))
put("history_late_due", sum(h["first"][0] != 0 for r, h in D_)); put("history_late_due_posted", sum(h["first"][0] != 0 and rstat(r) == "registry results posted" for r, h in D_))
put("history_after_completion_due_posted", sum(h["first"][0] != 0 and h["first"][1] >= lup(r["pc"]) and rstat(r) == "registry results posted" for r, h in D_))
# ---- searches 3 and 4 and the screening flow (raw search pages and screening files) ----
def page_ids(d):
    ids, ph = [], {}
    for f in sorted(glob.glob(os.path.join(P, "data/raw", d, "page_*.json"))):
        for s in json.load(open(f))["studies"]:
            i = s["protocolSection"]["identificationModule"]["nctId"]; ids.append(i); ph[i] = "/".join(s["protocolSection"]["designModule"].get("phases", []))
    return ids, ph
for tag, d in (("s3", "search_2026-11-16/allocation_missing"), ("s4", "search_2026-11-16/phase4")):
    ids, ph = page_ids(d); p12 = sum(v == "PHASE1/PHASE2" for v in ph.values())
    put(f"{tag}_identified", len(ids)); put(f"{tag}_phaseI_II", p12); put(f"{tag}_screened", len(ids) - p12)
SS = rd("data/adjudication/supplementary_search_screening.csv")
S34 = rd("data/adjudication/allocation_missing_search_screening.csv") + rd("data/adjudication/phase4_search_screening.csv")
for tag, X in (("flow_supp_", SS), ("flow_s34_", S34)):
    put(tag + "excluded_nonantitumor", sum(r["Exclusion_category"] in ("SUP", "DIA", "HSR") for r in X))
    put(tag + "excluded_population", sum(r["Exclusion_category"] in ("LGG", "OTH") for r in X))
    put(tag + "excluded_pediatric", sum(r["Exclusion_category"] == "PED" for r in X))
put("flow_excluded_not_randomized", sum(r["Exclusion_category"] == "NRZ" for r in S34))
assert sum(r["Eligible"] == "Yes" for r in SS) == sum(r["src"] == "supplementary" for r in T) and sum(r["Eligible"] == "Yes" for r in S34) == len(nc)

# ---- instruments added after primary completion: timing relative to registry results posting ----
import datetime as _dt
late = [(r, h) for r, h in hp if h["first"][0] != 0 and h["first"][1] >= lup(r["pc"])]
put("late_after_completion_n", len(late))
dd = []
for r, h in late:
    rp = reg[r["NCT"]]["protocolSection"]["statusModule"].get("resultsFirstPostDateStruct", {}).get("date")
    if rp: dd.append((_dt.date.fromisoformat(rp) - _dt.date.fromisoformat(h["first"][1][:10])).days)
put("late_with_registry_results_n", len(dd)); put("late_named_within_60d_before_results_n", sum(0 <= x <= 60 for x in dd))
put("late_named_after_results_n", sum(x < 0 for x in dd))
# ---- check 3: publications of trials without a registered NCO ----
UC = rd("data/adjudication/unregistered_cognition_check.csv")
loc_ = lambda r: grp["neurosurgical_any"](r) or grp["rt_comparison"](r)
vs = {r["NCT"] for r in C if r["nco"] == 0 and (r["Phase"] == "PHASE3" or loc_(r)) and r["pc_type"] == "ACTUAL" and r["pc"] <= "2024-10"
      and r["status"] in ("COMPLETED", "TERMINATED", "ACTIVE_NOT_RECRUITING")}
assert vs == {r["NCT"] for r in UC}, "validation sample differs"
put("unreg_sample_N", len(UC)); put("unreg_published_n", sum(r["Category"] != "D" for r in UC))
for k in "ABCD": put(f"unreg_cat_{k}", sum(r["Category"] == k for r in UC))
put("unreg_cat_C_fulltext", sum(r["Category"] == "C" and r["Full_text_read"] == "Yes" for r in UC))
yr = {r["NCT"]: r["Year"] for r in C}
put("unreg_cat_A_pre2005", sum(r["Category"] == "A" and yr[r["NCT"]] < 2005 for r in UC))
put("unreg_local_n", sum(loc_(r) for r in C if r["NCT"] in vs))
put("unreg_A_instrument_named", sum(r["Category"] == "A" and r["Instrument_named_in_publication"] == "Yes" for r in UC))
put("unreg_A_never_registered", sum(r["Category"] == "A" and hist[r["NCT"]]["first"] is None for r in UC))
put("unreg_B_baseline_only", sum(r["Category"] == "B" and r["Baseline_MMSE_only"] == "Yes" for r in UC))
wb3 = openpyxl.load_workbook(os.path.join(_dd, "Second rater form - changed registrations and publication check - completed by Dr Man.xlsx"), read_only=True, data_only=True)
def sheet3(nm):
    rows = list(wb3[nm].iter_rows(values_only=True)); return {x[0]: dict(zip(rows[0], x)) for x in rows[1:] if x[0]}
P3, C3 = sheet3("Publication check"), sheet3("Changed registrations")
assert set(P3) == {r["NCT"] for r in UC} and set(C3) == {r["NCT"] for r in rd("data/adjudication/registration_change_followthrough.csv")}
vp = [(r["Category_rater1_initial"], str(P3[r["NCT"]]["Category (A/B/C/D)"]).strip()) for r in UC]
put("kappa_pub", kappa(vp)); put("kappa_pub_n", len(vp)); put("agree_pub_n", sum(a == b for a, b in vp))
put("pub_changed_at_adjudication", sum(r["Category"] != r["Category_rater1_initial"] for r in UC))
put("pub_changed_to_A", sum(r["Category"] == "A" and r["Category_rater1_initial"] != "A" for r in UC))
m4 = lambda x: "Yes" if x.startswith("Yes") else "Not due" if x.startswith("Not due") else "Not determined" if x.startswith("Not determined") else "No"
vc = [(m4(r["Reported_rater1_initial"]), str(C3[r["NCT"]]["Cognitive results by randomized arm reported"]).strip()) for r in rd("data/adjudication/registration_change_followthrough.csv")]
put("kappa_chg", kappa(vc)); put("kappa_chg_n", len(vc)); put("agree_chg_n", sum(a == b for a, b in vc))
# ---- commitment analysis frozen 2 Dec 2026: lenient rule, trials registered by start, era, follow-up ----
LR = {r["NCT"]: r["Any_fixed_time_rule"] for r in rd("data/adjudication/schedule_any_fixed_time_rule.csv")}
assert set(LR) == {r["NCT"] for r in C if hist[r["NCT"]]["first"] is not None}
def comm(h, lenient=False):
    if not (h["reg"] == "prospective" and h["cls"] == "formal test or battery"): return False
    return h["sch"] == "Yes" or (lenient and LR.get(h_id[id(h)]) == "Yes")
h_id = {id(hist[r["NCT"]]): r["NCT"] for r in C}
pfl_ = [r for r in C if comm(hist[r["NCT"]], True)]; pfs_ = [r for r in C if comm(hist[r["NCT"]])]
put("lenient_prereg_formal_schedule_n", len(pfl_))
for nm, v in zip(("pct", "lo", "hi"), wilson(len(pfl_), N)): put(f"lenient_prereg_formal_schedule_{nm}", v)
put("lenient_prereg_formal_schedule_retained", sum(not hist[r["NCT"]]["removed"] for r in pfl_))
def treg(r):
    if not r["start"]: return "no start date"
    return timing(H[r["NCT"]]["First_version_date"][:10], r["start"])
TR = {r["NCT"]: treg(r) for r in C}
for k in ("prospective", "uncertain", "retrospective", "no start date"): put("trialreg_" + k.replace(" ", "_"), sum(v == k for v in TR.values()))
EL = {k for k, v in TR.items() if v == "prospective"}          # same month as the start does not count (primary rule)
ELU = {k for k, v in TR.items() if v in ("prospective", "uncertain")}
assert all(r["NCT"] in EL for r in pfl_)
put("elig_N", len(EL))
put("notyet_N", sum(r["status"] == "NOT_YET_RECRUITING" for r in C)); put("notyet_elig", sum(r["status"] == "NOT_YET_RECRUITING" and r["NCT"] in EL for r in C))
for nm, v in zip(("pct", "lo", "hi"), wilson(len(pfs_), len(EL))): put(f"elig_fs_{nm}", v)
for nm, v in zip(("pct", "lo", "hi"), wilson(len(pfl_), len(EL))): put(f"elig_fsl_{nm}", v)
for gname, f in (("neurosurg", grp["neurosurgical_any"]), ("rt", grp["rt_comparison"]), ("local", loc), ("other", lambda r: not loc(r))):
    put(f"elig_{gname}_N", sum(f(r) and r["NCT"] in EL for r in C))
    put(f"elig_{gname}_fs", sum(f(r) for r in pfs_)); put(f"elig_{gname}_fsl", sum(f(r) for r in pfl_))
    put(f"elig_{gname}_fs_kept", sum(f(r) and not hist[r["NCT"]]["removed"] for r in pfs_))
    kk = sum(f(r) and not hist[r["NCT"]]["removed"] for r in pfl_); put(f"elig_{gname}_fsl_kept", kk)
    put(f"elig_{gname}_fsl_kept_hi", wilson(kk, sum(f(r) and r["NCT"] in EL for r in C))[2])
for e, f in (("pre2005", lambda y: y < 2005), ("y2005_2016", lambda y: 2005 <= y <= 2016), ("from2017", lambda y: y >= 2017)):
    g = [r for r in C if f(r["Year"])]
    put(f"era_{e}_N", len(g)); put(f"era_{e}_elig", sum(r["NCT"] in EL for r in g))
    put(f"era_{e}_fs", sum(r in pfs_ for r in g)); put(f"era_{e}_fsl", sum(r in pfl_ for r in g))
def mo(r):
    st = r["start"] + "-15" if len(r["start"]) == 7 else r["start"]
    return (_dt.date(2026, 10, 21) - _dt.date.fromisoformat(st)).days / 30.44
fu_ = sorted(mo(r) for r in pfl_)
put("fu_commit_median_months", float(np.median(fu_))); put("fu_commit_min_months", fu_[0]); put("fu_commit_max_months", fu_[-1])
put("fu_commit_lt24", sum(x < 24 for x in fu_)); put("fu_commit_strict_lt24", sum(mo(r) < 24 for r in pfs_))
# ---- commitment sensitivity analyses (Table 3) ----
VA = rd("data/adjudication/commitment_version_at_start.csv")
put("va_checked_n", len(VA)); put("va_changed_n", sum(r["Same_as_first_naming"] == "No" for r in VA))
VAm = {r["NCT"]: r for r in VA}
def comm_u(r, lenient=False):
    h = hist[r["NCT"]]
    if not (h["reg"] in ("prospective", "uncertain") and h["cls"] == "formal test or battery"): return False
    return h["sch"] == "Yes" or (lenient and LR.get(r["NCT"]) == "Yes")
WF = {r["NCT"] for r in rd("data/adjudication/schedule_window_rule.csv") if r["Record"] == "first naming version"}
def comm_va(r):
    h = hist[r["NCT"]]; v = VAm.get(r["NCT"])
    if not (h["reg"] == "prospective" and h["cls"] == "formal test or battery"): return False
    if v is None: return h["sch"] == "Yes"
    return v["Schedule_at_start_primary_rule"] == "Yes" and v["Instrument_present_at_start"] == "Yes"
SENS = {"primary": (lambda r: comm(hist[r["NCT"]]), EL), "samemonth": (lambda r: comm_u(r), ELU),
        "aphasia": (lambda r: comm(hist[r["NCT"]]) and r["NCT"] != "NCT05475522", EL),
        "lenient": (lambda r: comm(hist[r["NCT"]], True), EL), "lenient_samemonth": (lambda r: comm_u(r, True), ELU),
        "strictwindow": (lambda r: comm(hist[r["NCT"]]) and r["NCT"] not in WF, EL), "atstart": (comm_va, EL)}
GRPS = {"all": lambda r: True, "neurosurg": grp["neurosurgical_any"], "technique": grp["surgical_technique"], "rt": grp["rt_comparison"], "other": lambda r: not loc(r)}
for sn, (f, den) in SENS.items():
    for gn, g in GRPS.items():
        D = [r for r in C if g(r) and r["NCT"] in den]; Nn = [r for r in D if f(r)]
        assert all(r["NCT"] in den for r in C if g(r) and f(r))
        kk = sum(not hist[r["NCT"]]["removed"] for r in Nn)
        put(f"sens_{sn}_{gn}_N", len(D)); put(f"sens_{sn}_{gn}_n", len(Nn)); put(f"sens_{sn}_{gn}_kept", kk)
        for nm, v in zip(("pct", "lo", "hi"), wilson(len(Nn), len(D))): put(f"sens_{sn}_{gn}_{nm}", v)
        put(f"sens_{sn}_{gn}_kept_hi", wilson(kk, len(D))[2])
put("icctf_core_named_pre2012", sum(hist[r["NCT"]]["first"][1] < "2012-01-01" for r in cb))
put("icctf_core_started_pre2012_named_from2012", sum(r["Year"] <= 2011 and hist[r["NCT"]]["first"][1] >= "2012-01-01" for r in cb))
# ---- changed registrations: follow-through ----
CH = rd("data/adjudication/registration_change_followthrough.csv")
c_del = [r for r in CH if r["Change"].startswith("Deleted")]; c_aft = [r for r in CH if r["Change"] == "Added after primary completion"]
c_dur = [r for r in CH if r["Change"] == "Added later, before primary completion"]
assert len(c_del) + len(c_aft) + len(c_dur) == len(CH)
assert {r["NCT"] for r in c_del} == {r["NCT"] for r in C if hist[r["NCT"]]["removed"]}
assert {r["NCT"] for r in c_aft} == {r["NCT"] for r, h in late}
rep_ = lambda r: r["Cognition reported by randomized arm"].startswith("Yes"); done_ = lambda r: "(actual)" in r["Primary completion"]
put("chg_N", len(CH)); put("chg_deleted", len(c_del)); put("chg_added_after", len(c_aft)); put("chg_added_during", len(c_dur))
put("chg_deleted_completed", sum(done_(r) for r in c_del)); put("chg_deleted_completed_reported", sum(done_(r) and rep_(r) for r in c_del))
put("chg_added_after_reported", sum(rep_(r) for r in c_aft)); put("chg_added_during_completed", sum(done_(r) for r in c_dur))
dom0_ = lambda r: H[r["NCT"]]["First_version_with_cognitive_wording"] == "0"
put("chg_added_after_domain_v0", sum(dom0_(r) for r in c_aft)); put("chg_added_during_domain_v0", sum(dom0_(r) for r in c_dur))
PPC = rd("data/adjudication/posted_protocol_check.csv")
put("protocol_checked_n", len(PPC)); put("protocol_more_specific_n", sum(r["Protocol more specific than registry"] == "Yes" for r in PPC))
put("protocol_cognitive_n", sum(r["Cognitive instruments in protocol"] != "None" for r in PPC))
_pre_u = {r["NCT"] for r in C if hist[r["NCT"]]["reg"] in ("prospective", "uncertain")}
_sel = _pre_u | {r["NCT"] for r in rd("data/adjudication/registration_change_followthrough.csv")} | {r["NCT"] for r in UC}
_docs = {n for n in _sel if any(x.get("hasProtocol") or x.get("hasSap") for x in reg[n].get("documentSection", {}).get("largeDocumentModule", {}).get("largeDocs", []))}
assert _docs == {r["NCT"] for r in PPC}, (sorted(_docs), sorted(r["NCT"] for r in PPC))
put("protocol_search_N", len(_sel)); put("protocol_posted_N", len(_docs))
# ---- search 5 (completeness check) ----
S5 = os.path.join(P, "data/adjudication/search5_completeness_2026-12-01"); st5 = []; tot5 = None
for f in sorted(glob.glob(os.path.join(S5, "page_*.json"))):
    j = json.load(open(f)); tot5 = j.get("totalCount", tot5); st5 += j["studies"]
al = set(open(os.path.join(S5, "already_retrieved_searches1to4.txt")).read().split())
new5 = [x for x in st5 if x["protocolSection"]["identificationModule"]["nctId"] not in al]
p12 = [x for x in new5 if x["protocolSection"].get("designModule", {}).get("phases") == ["PHASE1", "PHASE2"]]
GL = re.compile(r"glioblastoma|\bGBM\b|high[- ]grade|grade (III|IV|3|4)\b|anaplastic|malignant glioma|astrocytoma|\bglioma|gliosarcoma|oligodendroglioma", re.I)
def men(x):
    p = x["protocolSection"]
    return bool(GL.search(" ".join([p["identificationModule"].get("briefTitle", ""), p["identificationModule"].get("officialTitle", ""),
        " ".join(p.get("conditionsModule", {}).get("conditions", []) + p.get("conditionsModule", {}).get("keywords", [])),
        p.get("descriptionModule", {}).get("briefSummary", ""), p.get("eligibilityModule", {}).get("eligibilityCriteria", "")])))
rest = [x for x in new5 if x not in p12]
SC5 = rd("data/adjudication/search5_completeness_2026-12-01/screening.csv")
assert {x["protocolSection"]["identificationModule"]["nctId"] for x in rest if men(x)} == {r["NCT"] for r in SC5}
put("s5_total", tot5); put("s5_new", len(new5)); put("s5_phase12", len(p12)); put("s5_no_glioma_term", sum(not men(x) for x in rest))
put("s5_screened", len(SC5)); put("s5_eligible", sum(r["Decision"] != "Excluded" for r in SC5))

# ---- print, and compare with the R number register when asked ----
for k_, v_ in OUT.items(): print(k_, "=", v_)
if "--compare" in sys.argv:
    R = {}
    for f in glob.glob(os.path.join(P, "output/numbers_*.csv")):
        for row in csv.DictReader(open(f)): R[row["key"]] = row["value"]
    bad = 0
    for k_, v_ in OUT.items():
        if k_ not in R: print("NOT IN R:", k_); bad += 1; continue
        rv = float(R[k_]); pv = float(v_)
        tol = 2e-3 * max(1, abs(pv)) if ("_OR" in k_ or "_lo" in k_ or "_hi" in k_ or k_.endswith("_p") or "chisq" in k_) else 1e-6 * max(1, abs(pv))
        if abs(rv - pv) > tol: print(f"MISMATCH {k_}: python {pv} vs R {rv}"); bad += 1
    print(f"\nCompared {len(OUT)} keys; {bad} mismatches or missing")
