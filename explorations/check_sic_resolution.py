import csv
from collections import defaultdict

crosswalk = defaultdict(list)
with open("data/raw/sic_to_naics2002_crosswalk.csv", encoding="utf-8") as f:
    for row in csv.DictReader(f):
        if row["naics6"] and row["naics6"].isdigit():
            crosswalk[row["sic"]].append(row["naics6"])

with open("data/raw/Authorizations_From_10_01_2006_Thru_6_30_2021.csv", encoding="utf-8", errors="replace") as f:
    rows = [r for r in csv.DictReader(f) if r["Decision"] == "Approved"]

sic_amt = defaultdict(float)
for r in rows:
    code = r["Primary Export Product NAICS/SIC code"].strip()
    if len(code) == 4 and code not in ("", "N/A"):
        amt = float(r["Approved/Declined Amount"]) if r["Approved/Declined Amount"].strip() else 0
        sic_amt[code] += amt

total_sic = sum(sic_amt.values())
unambiguous_amt, ambiguous_amt, missing_amt = 0, 0, 0

print("SIC code resolution at NAICS-4 level (top 20 by amount):")
for sic, amt in sorted(sic_amt.items(), key=lambda x: -x[1])[:20]:
    naics6_list = crosswalk.get(sic, [])
    naics4_set = set(n[:4] for n in naics6_list)
    if not naics6_list:
        status = "MISSING"
        missing_amt += amt
    elif len(naics4_set) == 1:
        status = "UNAMBIGUOUS -> " + list(naics4_set)[0]
        unambiguous_amt += amt
    else:
        status = "AMBIGUOUS (" + str(len(naics4_set)) + " NAICS-4: " + ", ".join(sorted(naics4_set)) + ")"
        ambiguous_amt += amt
    print(f"  SIC {sic}  {amt/1e6:8.0f}M  {status}")

# Count remaining
for sic, amt in sorted(sic_amt.items(), key=lambda x: -x[1])[20:]:
    naics6_list = crosswalk.get(sic, [])
    naics4_set = set(n[:4] for n in naics6_list)
    if not naics6_list:
        missing_amt += amt
    elif len(naics4_set) == 1:
        unambiguous_amt += amt
    else:
        ambiguous_amt += amt

print()
print(f"Unambiguous: {unambiguous_amt/1e9:.2f}B ({100*unambiguous_amt/total_sic:.0f}% of SIC total)")
print(f"Ambiguous:   {ambiguous_amt/1e9:.2f}B ({100*ambiguous_amt/total_sic:.0f}% of SIC total)")
print(f"Missing:     {missing_amt/1e9:.2f}B ({100*missing_amt/total_sic:.0f}% of SIC total)")
