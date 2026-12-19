import re, pandas as pd
rows=[]
for l in open("logjjl.txt"):
    m=re.match(r"\s*(\S.*?)\s{2,}(\S.*?)\s{2,}(\d{1,2}/\d{1,2}/\d{4})\s+(Income tax|Property tax|Bond|Income and property tax|[A-Za-z ,&/]+?)\s{2,}(\$[\d,]+|n/a)\s+(Pass|Fail)\s+(\d+)%",l)
    if m: rows.append(m.groups())
d=pd.DataFrame(rows,columns=["county","juris","date","mech","funds","status","yes"])
d["yes"]=d.yes.astype(int); d["year"]=d.date.str[-4:].astype(int)
d.to_csv("open_space_referendums.csv",index=False)
print(len(d)); print(d.mech.value_counts()); print(pd.crosstab(d.mech,d.status))
e=d[d.mech.str.contains("ncome")]
print("EIT measures:",len(e)," by yes-share band:"); print(pd.cut(e.yes,[0,40,45,50,55,60,100],right=False).value_counts().sort_index())
print("EIT 2002-2019:",len(e[e.year.between(2002,2019)]), " fails:",(e[e.year.between(2002,2019)].status=="Fail").sum())
tt=pd.read_csv("../map/treated_towns.csv",dtype=str) if False else None
rp=pd.read_csv("../map/rate_panel.csv",dtype={"cousub_fips":str}); tc=pd.read_csv("../map/town_cells.csv",dtype={"muni":str})
nm=rp[["cousub_fips","municipality","county"]].drop_duplicates()
t=tc[tc.cell!="Control"].merge(nm,left_on="muni",right_on="cousub_fips")
def key(s): return re.sub(r"\s+(TWP|TOWNSHIP|BORO|BOROUGH|CITY)$","",s.upper().replace("MT ","MOUNT ").replace("ST ","SAINT ")).strip()
e=e.assign(k=e.juris.map(key),cty=e.county.str.upper())
t["k"]=t.municipality.map(key)
m=t.merge(e,left_on=["k","county"],right_on=["k","cty"],how="left")
m["gap"]=m.year-m.event_year
pd.set_option("display.width",220,"display.max_rows",200)
print(m[["municipality","county_x","cell","event_year","date","mech","status","yes","gap"]].sort_values(["cell","municipality"]).to_string(index=False))
hit=m[m.gap.between(-2,0)].drop_duplicates("muni")
print("treated towns with a PASSED EIT open-space vote 0-2 yrs before event:",(hit.status=="Pass").sum(),"of",t.muni.nunique()); print(pd.crosstab(hit.cell,hit.status))
