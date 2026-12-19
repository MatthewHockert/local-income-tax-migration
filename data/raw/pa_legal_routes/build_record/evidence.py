"""Per-town evidence for the route behind each treated raise, and whether it holds from t to t+5."""
import pandas as pd

rp = pd.read_csv("../map/rate_panel.csv", dtype={"cousub_fips": str}).drop_duplicates(["cousub_fips", "year"])
t = pd.read_csv("treated_town_routes.csv", dtype={"muni": str})
r = rp.set_index(["cousub_fips", "year"])

WECON = "https://library.weconservepa.org/library_items/2176/files/3033"
HR = "https://dced.pa.gov/download/home-rule-pa-pdf/?wpdmdl=57752"
A47 = "https://dced.pa.gov/local-government/act-47-financial-distress/"
act47 = {"SHAMOKIN CITY": (2014, 2024), "HARRISBURG CITY": (2010, None)}
REGISTER = "DCED tax register, itemized rows (data/raw/pa_eit_rate_panel.csv; build_record/register_check.py)"
check = pd.read_csv("treated_town_register_check.csv", dtype={"muni": str}).set_index("muni")

rows = []
for x in t.itertuples():
    ev = int(x.event_year)
    yrs = [y for y in range(ev, ev + 6) if (x.muni, y) in r.index]
    muni = [r.loc[(x.muni, y), "resident_eit"] for y in yrs]
    sd = [r.loc[(x.muni, y), "sd_eit"] for y in yrs]
    held = min(muni) >= x.muni_rate_post - 1e-6
    rate_path = f"{x.muni_rate_pre:g} to {x.muni_rate_post:g}; lowest {min(muni):g} over {yrs[0]}-{yrs[-1]}"
    route = x.route
    if route.startswith("Open space"):
        if x.municipality == "MILFORD TWP":
            proof = "Ordinance 144 (6 Feb 2007) calls a 15 May 2007 referendum for a 0.25 EIT for open space; township site shows 0.25 open-space EIT today"
            src = "https://milfordtownship.org/wp-content/uploads/2018/08/ord_144.pdf"
            grade = "A: document read"
        else:
            proof = f"Open-space EIT referendum passed {x.open_space_vote_date}, {int(x.open_space_yes_pct)} percent yes"
            src = WECON + " (Appendix 1)"
            grade = "B: listed in referendum table; raising ordinance not read"
        in_route = "yes: rate never falls below the post-event rate" if held else "NO: rate falls"
    elif route == "Home rule":
        proof = f"Home rule charter in effect since {int(x.home_rule_year)}"
        src = HR + " (Section VIII)"
        proof += f"; no other law itemized in the register; nonresident rate at most {check.loc[x.muni, 'nonresident_rate_max_t_to_t5']:g} from t to t+5"
        src += "; " + REGISTER
        grade = "B: on the home rule list and consistent with the register; raising ordinance not read"
        if x.municipality == "EASTON CITY":
            proof = f"Home rule charter in effect since {int(x.home_rule_year)}; the 2009 raise was to residents only; the levy reaches nonresidents from 2013 and the register itemizes it under Act 205 from 2016"
            grade = "B: home rule at the event; under Act 205 by t+4"
        if x.municipality == "ST MARYS CITY":
            grade = "C: on the list, but the handbook says the charter keeps Act 511 limits on non-real-estate taxes"
        in_route = "yes: charter predates t and no PA charter has been repealed" if x.home_rule_year <= ev else "NO"
    elif route == "Act 47":
        d0, d1 = act47[x.municipality]
        proof = f"Designated distressed {d0}" + (f", rescinded {d1}" if d1 else ", not rescinded")
        proof += f"; register itemizes {check.loc[x.muni, 'register_itemized_as']}"
        src = A47 + "; " + REGISTER
        grade = "B: itemized as Act 47 in the register; court order for the rate not read"
        in_route = "yes: designated before t and through t+5" if d0 <= ev and (d1 is None or d1 > ev + 5) else "NO"
    elif route.startswith("Act 205"):
        if x.municipality == "HAZLETON CITY":
            proof = "2018 Act 47 Recovery Plan: 0.85 resident EIT levied under Act 205 (Ordinance 86-28); Table 2-5 shows it 2013-2018"
            src = "https://mail.hazletoncity.org/images/Hazleton_Act_47_Recovery_Plan_-_Final_June_1_2018.pdf"
            proof += f"; register itemizes {check.loc[x.muni, 'register_itemized_as']}"
            grade = "A for 2013-2015, B for 2010-2012 (plan table starts 2013)"
            in_route = "yes for 2013-2015; 2010-2012 inferred from the rate"
        elif x.municipality == "ERIE CITY":
            proof = f"Register itemizes {check.loc[x.muni, 'register_itemized_as']}; city code imposes an Act 205 pension EIT (search excerpt); the 2003 ordinance not read"
            src = REGISTER + "; https://ecode360.com/33835201"
            grade = "B: itemized as Act 205 in the register; ordinance not read"
            in_route = "itemized from 2015; 2003-2008 inferred from the unchanged rate"
        else:
            proof = f"Register itemizes {check.loc[x.muni, 'register_itemized_as']}; Dec 2020 council minutes discuss the Act 205 EIT; the 2015 ordinance not read"
            src = REGISTER + "; https://www.yorkcity.org/wp-content/uploads/2021/01/12-29-20-Council-Minutes.pdf"
            grade = "B: itemized as Act 205 in the register; ordinance not read"
            in_route = "yes: itemized 2016-2020"
    elif route.startswith("Occupation") and x.municipality != "LOWER ALLEN TWP":
        c = check.loc[x.muni]
        proof = f"Register shows a municipal occupation tax of {c.occupation_tax_t_minus_1:g} mills in t-1 and none from t; the add-on is itemized as {c.register_itemized_as}"
        src = REGISTER
        grade = "B: follows from the register; referendum record not found"
        in_route = "yes: rate never falls below the post-event rate" if held else "NO"
    elif route.startswith("Occupation"):
        proof = "Voters approved replacing the occupation tax with a 0.1 EIT in Nov 2012; commissioners adopted it 26 Nov 2012"
        src = "https://www.pennlive.com/midstate/2012/12/in_lower_allen_township_taxes.html"
        grade = "A: press report of the vote and ordinance"
        in_route = "yes: rate never falls below the post-event rate" if held else "NO"
    elif route.startswith("Within"):
        ok = max(sd) == 0 and max(muni) <= 1.0 + 1e-6
        proof = f"School district EIT is {max(sd):g} in every year t to t+5; municipal rate at most {max(muni):g}"
        src = "DCED rate register (data/raw/pa_eit_rate_panel.csv)"
        grade = "B: follows from the rates; no document needed"
        in_route = "yes" if ok else "NO"
    else:
        proof = "Rate confirmed on the municipality's site; authority not found"
        src = "https://bangorborough.org/wp-content/uploads/2021/05/Rental-License-Form-2020.pdf" if "BANGOR" in x.municipality else "https://armstrongtwp.org/tax-information/"
        grade = "none"
        in_route = "n/a"
    rows.append([x.municipality.title(), x.county.title(), x.cell, ev, rate_path, "yes" if held else "NO", route, proof, in_route, grade, src])

out = pd.DataFrame(rows, columns=["municipality", "county", "cell", "event_year_t", "municipal_rate", "rate_held_t_to_t5", "route", "evidence", "in_route_t_to_t5", "grade", "source"])
order = {"Open": 0, "Home": 1, "Act 47": 2, "Act 205": 3, "Occup": 4, "Withi": 5, "Unkno": 6}
out["o"] = out.route.map(lambda s: next(v for k, v in order.items() if s.startswith(k)))
out = out.sort_values(["o", "cell", "municipality"]).drop(columns="o")
out.to_csv("treated_town_route_evidence.csv", index=False)

print("rate held t..t+5:", out.rate_held_t_to_t5.value_counts().to_dict())
print(out[out.rate_held_t_to_t5 == "NO"][["municipality", "event_year_t", "municipal_rate", "route"]].to_string(index=False))
out["g"] = out.grade.str[0]
print(pd.crosstab(out.route, out.g, margins=True).to_string())
print(out[~out.route.str.startswith("Open")][["municipality", "cell", "event_year_t", "municipal_rate", "route", "in_route_t_to_t5", "grade"]].to_string(index=False))

# readable version
with open("treated_town_route_evidence.md", "w") as f:
    f.write("# Evidence for the route behind each treated rate increase\n\nBuilt 2026-12-18 by `build_record/evidence.py`, updated 2026-12-19 with the register check (`build_record/register_check.py`). t is the event year. Rates are the municipal resident EIT rate from the DCED register.\n\n")
    f.write("Grades: A = the document that sets the tax was read. B = the town is on an official list, the state tax register itemizes the levy under that law, or the route follows from the rates. C = doubtful.\n\n")
    for route, g in out.groupby("route", sort=False):
        f.write(f"## {route} ({len(g)})\n\n| Municipality | County | Cell | t | Municipal rate | Evidence | In the route t to t+5 | Grade | Source |\n|---|---|---|---|---|---|---|---|---|\n")
        for x in g.itertuples():
            f.write(f"| {x.municipality} | {x.county} | {x.cell} | {x.event_year_t} | {x.municipal_rate} | {x.evidence} | {x.in_route_t_to_t5} | {x.grade} | {x.source} |\n")
        f.write("\n")
