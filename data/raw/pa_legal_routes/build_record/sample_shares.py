"""Where do rate-raisers and route-eligible municipalities sit relative to the estimation sample?"""
import re
import pandas as pd

rp = pd.read_csv("../map/rate_panel.csv", dtype={"cousub_fips": str}).drop_duplicates(["cousub_fips", "year"]).sort_values(["cousub_fips", "year"])
tc = pd.read_csv("../map/town_cells.csv", dtype={"muni": str})
cell = dict(zip(tc.muni, tc.cell))


def key(s):
    s = s.upper().replace("-", " ").replace("SAINT ", "ST ").replace("MT. ", "MOUNT ").replace("MT ", "MOUNT ").replace("ST. ", "ST ")
    return re.sub(r"\s+(TWP|TOWNSHIP|BORO|BOROUGH|CITY|TOWN|MUNICIPALITY)\.?$", "", s).strip()


def typ(s):
    s = s.upper()
    return "TWP" if ("TOWNSHIP" in s or s.endswith("TWP")) else "CITY" if s.endswith("CITY") else "BORO" if "BORO" in s else "OTHER"


nm = rp[["cousub_fips", "municipality", "county"]].drop_duplicates("cousub_fips").copy()
nm["k"] = nm.municipality.map(key)
nm["t"] = nm.municipality.map(typ)
nm["samp"] = nm.cousub_fips.map(lambda f: "Treated" if cell.get(f, "x").startswith("Inc") else "Control" if cell.get(f) == "Control" else "Not in sample")

# 1. every municipality in the DCED panel: any rise in the municipal resident rate, 2002-2019
w = rp[rp.year.between(2001, 2019)].copy()
w["d"] = w.groupby("cousub_fips").resident_eit.diff()
up = w[(w.year >= 2002) & (w.d > 0.001)].groupby("cousub_fips").size()
dn = w[(w.year >= 2002) & (w.d < -0.001)].groupby("cousub_fips").size()
nm["raised"] = nm.cousub_fips.isin(up.index)
nm["cut"] = nm.cousub_fips.isin(dn.index)
print("DCED panel municipalities:", len(nm))
print(pd.crosstab(nm.raised, nm.samp, margins=True).to_string())
print("raised and also cut at some point:", (nm.raised & nm.cut).sum())
r = nm[nm.raised]
print("raisers not in sample, also cut:", (r[r.samp == "Not in sample"].cut).sum(), "of", (r.samp == "Not in sample").sum())
print("controls that show a raise:", r[r.samp == "Control"].municipality.tolist()[:20])

# 2. open-space EIT measures passed 2001-2018 (so the rate could move in 2002-2019)
os_ = pd.read_csv("open_space_referendums.csv")
e = os_[os_.mech.str.contains("ncome") & (os_.status == "Pass") & os_.year.between(2001, 2018)].copy()
e["k"] = e.juris.map(key); e["cty"] = e.county.str.upper()
m = e.merge(nm, left_on=["k", "cty"], right_on=["k", "county"], how="left")
m = m[(m.t == "TWP") | m.juris.str.contains("Borough|City") | m.samp.isna()]
first = m.sort_values("year").drop_duplicates(["k", "cty"])
print("\nmunicipalities with a passed open-space EIT vote 2001-2018:", len(first))
print(first.samp.fillna("no name match").value_counts().to_string())
print("in Control:", first[first.samp == "Control"][["juris", "cty", "date"]].to_string(index=False))
print("not in sample:", first[first.samp == "Not in sample"].juris.tolist())

# 3. home rule municipalities (2023 handbook) with a charter in force by 2019
h = pd.read_csv("pa_home_rule_charters_2023.csv"); h = h[(h.form == "Home Rule") & (h.effective_year <= 2019)].copy()
h["k"] = h.municipality.map(key); h["cty"] = h.county.str.upper(); h["t"] = h.municipality.map(typ)
mh = h.merge(nm, left_on=["k", "cty"], right_on=["k", "county"], how="left", suffixes=("", "_p"))
mh = mh[(mh.t == mh.t_p) | (mh.t == "OTHER") | mh.t_p.isna()].drop_duplicates(["municipality", "county"])
print("\nhome rule municipalities with a charter by 2019:", len(mh))
print(mh.samp.fillna("no name match").value_counts().to_string())
print("raised 2002-2019, by status:"); print(pd.crosstab(mh.samp.fillna("no match"), mh.raised.fillna(False)).to_string())
