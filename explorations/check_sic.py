import csv
from collections import defaultdict

with open("data/raw/Authorizations_From_10_01_2006_Thru_6_30_2021.csv", encoding="utf-8", errors="replace") as f:
    reader = csv.DictReader(f)
    rows = [r for r in reader if r["Decision"] == "Approved"]

sic_rows = [r for r in rows if len(r["Primary Export Product NAICS/SIC code"].strip()) == 4
            and r["Primary Export Product NAICS/SIC code"].strip() not in ("", "N/A")]

sic_by_code = defaultdict(float)
sic_count = defaultdict(int)
for r in sic_rows:
    code = r["Primary Export Product NAICS/SIC code"].strip()
    amt = float(r["Approved/Declined Amount"]) if r["Approved/Declined Amount"].strip() else 0
    sic_by_code[code] += amt
    sic_count[code] += 1

top = sorted(sic_by_code.items(), key=lambda x: -x[1])[:15]
desc = {
    "3812": "Defense Electronics", "3711": "Motor Vehicles",
    "3724": "Aircraft Engine Parts", "3728": "Aircraft Parts NEC",
    "3769": "Guided Missile Parts", "3761": "Guided Missiles",
    "3559": "Industrial Machinery NEC", "3531": "Construction Machinery",
    "3443": "Fabricated Plate Work", "5088": "Transportation Equip NEC",
    "3825": "Instruments for Measuring", "4911": "Electric Services",
    "3669": "Communications Equip NEC", "3699": "Electrical Equipment NEC",
}
total_sic = sum(sic_by_code.values())
print(f"Top SIC codes by authorized amount (total SIC: {total_sic/1e9:.2f}B USD):")
for code, amt in top:
    d = desc.get(code, "")
    pct = 100 * amt / total_sic
    print(f"  SIC {code}  {amt/1e6:8.0f}M  {sic_count[code]:4} deals  {pct:.1f}%  {d}")
