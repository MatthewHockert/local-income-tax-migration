import re, pandas as pd
# --- home rule list from DCED handbook (March 2020), Section VIII
rows=[]
L=open("v6vyaj.txt").read().split("\n")
for l in L[6598:6760]:
    m=re.match(r"\s*(\S.*?)\s{2,}(\S.*?)\s{2,}(\d{4})\s*(.*?)\s*(Home Rule|Optional Plan|Optional 3rd Class City Charter)\s*$",l)
    if m: rows.append([m.group(1),m.group(2),int(m.group(3)),m.group(4).strip(),m.group(5)])
hr=pd.DataFrame(rows,columns=["municipality","county","effective_year","charter_citation","form"])
print(hr.form.value_counts()); hr=pd.read_csv("pa_home_rule_charters_2023.csv")
h=hr[hr.form=="Home Rule"].copy()
def key(s): return re.sub(r"\s+(TWP|TOWNSHIP|BORO|BOROUGH|CITY|TOWN|MUNICIPALITY)\.?$","",s.upper().replace("-"," ").replace("SAINT ","ST ").replace("MT ","MOUNT ").replace("MT. ","MOUNT ").replace("ST. ","ST ")).strip()
def typ(s):
    s=s.upper()
    return "TWP" if "TOWNSHIP" in s or s.endswith("TWP") else "CITY" if s.endswith("CITY") else "BORO" if "BORO" in s else "OTHER"
h["k"]=h.municipality.map(key); h["cty"]=h.county.str.upper(); h["t"]=h.municipality.map(typ)
# --- treated towns
rp=pd.read_csv("../map/rate_panel.csv",dtype={"cousub_fips":str}).drop_duplicates(["cousub_fips","year"])
tc=pd.read_csv("../map/town_cells.csv",dtype={"muni":str})
nm=rp[["cousub_fips","municipality","county"]].drop_duplicates("cousub_fips")
t=tc[tc.cell!="Control"].merge(nm,left_on="muni",right_on="cousub_fips").drop(columns="cousub_fips")
t["k"]=t.municipality.map(key); t["t"]=t.municipality.map(typ)
t=t.merge(h[["k","cty","t","effective_year"]].rename(columns={"effective_year":"home_rule_year"}),left_on=["k","county"],right_on=["k","cty"],how="left",suffixes=("","_h"))
t.loc[(t.t!=t.t_h)&t.t_h.notna()&(t.t_h!="OTHER"),"home_rule_year"]=None
t=t.sort_values("home_rule_year").drop_duplicates("muni",keep="first")
# --- open space
os_=pd.read_csv("open_space_referendums.csv"); e=os_[os_.mech.str.contains("ncome")&(os_.status=="Pass")].copy()
e["k"]=e.juris.map(key); e["cty"]=e.county.str.upper()
m=t.merge(e[["k","cty","date","year","yes"]],left_on=["k","county"],right_on=["k","cty"],how="left",suffixes=("","_os"))
m["gap"]=m.year-m.event_year
ok=m[m.gap.between(-2,0)].sort_values("gap").drop_duplicates("muni",keep="last")[["muni","date","yes"]].rename(columns={"date":"open_space_vote_date","yes":"open_space_yes_pct"})
t=t.merge(ok,on="muni",how="left")
r=rp.set_index(["cousub_fips","year"])
for c,n in [("resident_eit","muni"),("sd_eit","sd")]:
    t[n+"_rate_pre"]=[r.loc[(f,int(y)-1),c] for f,y in zip(t.muni,t.event_year)]
    t[n+"_rate_post"]=[r.loc[(f,int(y)),c] for f,y in zip(t.muni,t.event_year)]
distress={"HAZLETON CITY":("Act 205 pension levy","confirmed: 2018 Act 47 recovery plan"),"SHAMOKIN CITY":("Act 47","inferred: designated 2014, raise 2015"),
 "HARRISBURG CITY":("Act 47","inferred: designated 2010, raise 2013"),"ERIE CITY":("Act 205 pension levy","noted in project CLAUDE.md"),"YORK CITY":("Act 205 pension levy","guess: press report only")}
def route(x):
    if x.municipality in distress: return distress[x.municipality]
    if pd.notna(x.open_space_vote_date): return ("Open space referendum (Act 153)","verified: referendum table, name+county+timing")
    if pd.notna(x.home_rule_year): return ("Home rule","inferred: charter in force, ordinance not read")
    if x.sd_rate_pre==0 and x.muni_rate_post<=1.0: return ("Within Act 511 (school district levies no EIT)","inferred from rates")
    return ("Unknown","not checked")
t[["route","basis"]]=[route(x) for x in t.itertuples()]
# hand overrides from sources read on 2026-12-18
ov={"MILFORD TWP":("Open space referendum (Act 153)","verified: Milford Twp Ordinance 144 calls a 5/15/2007 referendum swapping 2 mills for a 0.25 EIT; LandVote lists the vote as a bond, 62 percent yes","5/15/2007",62),
    "LOWER ALLEN TWP":("Occupation-tax swap (Act 511 Ch. 4)","verified: PennLive 2012-11 and 2012-12, referendum Nov 2012, EIT 0.5 to 0.6",None,None)}
# register check, 2026-12-19 (build_record/register_check.py): a municipal occupation tax ends the year of the raise
for n_ in ["BANGOR BORO","ARMSTRONG TWP"]:
    ov[n_]=("Occupation-tax swap (Act 511 Ch. 4)","inferred from the DCED register: occupation tax the year before, none from the raise year; add-on itemized under Act 511 from 2016",None,None)
for n,(r_,b_,d_,y_) in ov.items():
    i=t.municipality==n; assert i.sum()==1
    t.loc[i,"route"]=r_; t.loc[i,"basis"]=b_
    if d_: t.loc[i,"open_space_vote_date"]=d_; t.loc[i,"open_space_yes_pct"]=y_
t.loc[t.municipality=="ERIE CITY","basis"]="inferred: city code imposes an Act 205 pension tax (search excerpt of ecode360.com/33835201); the 2003 levy itself not read"
t.loc[t.municipality=="YORK CITY","basis"]="inferred: city code has a separate pension special tax and 2020 council minutes discuss the Act 205 EIT; 2015 ordinance not read"
t.loc[t.municipality=="ST MARYS CITY","basis"]="doubtful: home rule charter in force, but the DCED handbook says the St. Marys charter keeps Act 511 limits on non-real-estate taxes"
out=t[["muni","municipality","county","cell","event_year","muni_rate_pre","muni_rate_post","sd_rate_pre","route","basis","open_space_vote_date","open_space_yes_pct","home_rule_year"]].sort_values(["route","cell","municipality"])
out.to_csv("treated_town_routes.csv",index=False)
pd.set_option("display.width",250,"display.max_rows",100)
print(pd.crosstab(out.route,out.cell,margins=True))
print(out[out.route.isin(["Home rule","Unknown","Within Act 511 (school district levies no EIT)"])][["municipality","county","cell","event_year","muni_rate_pre","muni_rate_post","sd_rate_pre","route","home_rule_year"]].to_string(index=False))
# --- duration: does the rate stay up after an open-space raise?
osr=out[out.route.str.startswith("Open")]
res=[]
for x in osr.itertuples():
    s=rp[(rp.cousub_fips==x.muni)&(rp.year>=x.event_year)].sort_values("year")
    fell=s[s.resident_eit<x.muni_rate_post-1e-6]
    res.append((x.municipality,int(x.event_year),x.muni_rate_post,s.resident_eit.iloc[-1],int(s.year.iloc[-1]),int(fell.year.iloc[0]) if len(fell) else None,s.resident_eit.max()))
d=pd.DataFrame(res,columns=["town","event","rate_post","rate_last","last_year","first_year_below","max_since"])
d["years_up"]=d.first_year_below-d.event; print(d[d.first_year_below.notna()].to_string(index=False)); print("mean years elevated:",d.years_up.mean()); print("never fell below post-event rate:",d.first_year_below.isna().sum(),"of",len(d))
