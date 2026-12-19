"""Check each treated town's route against the DCED register itself.

Run from the project root. Reads data/raw/pa_eit_rate_panel.csv (the scraped register) and
treated_town_routes.csv, writes treated_town_register_check.csv. Three checks per town:
  1. the law the register itemizes its earned income tax under (the register splits the
     rate by act from 2015-16 on: Act 205, Act 47, Act 442 = open space, Act 511 add-on)
  2. the municipal occupation tax the year before and the year of the raise
  3. the highest nonresident rate from t to t+5 (home rule cannot go above 1 percent)
"""
import pandas as pd

folder = "data/raw/pa_legal_routes/"
register = pd.read_csv("data/raw/pa_eit_rate_panel.csv", dtype=str)
register["year"] = register.year.astype(int)
register["rate"] = pd.to_numeric(register.muni_eit_rate, errors="coerce")
routes = pd.read_csv(folder + "treated_town_routes.csv", dtype={"muni": str})

rows = []
for town in routes.itertuples():
    t = int(town.event_year)
    own = register[(register.municipality == town.municipality) & (register.county == town.county)]

    # 1. itemized resident rows with a positive municipal rate
    itemized = own[own.tax_name.str.match(r"Earned Income - Act \d+ - Resident") & (own.rate > 0)]
    acts = []
    for name, rows_act in itemized.groupby("tax_name"):
        act = name.split(" - ")[1]
        first = rows_act.sort_values("year").iloc[0]
        acts.append(f"{act}: {first.rate:g} from {first.year}")

    # 2. municipal occupation tax (mills or dollars), year before and year of the raise
    occupation = own[own.tax_name.str.startswith("Occupation (")].groupby("year").rate.max()
    occ_before, occ_at = occupation.get(t - 1, float("nan")), occupation.get(t, float("nan"))

    # 3. nonresident rate, t to t+5
    nonres = own[own.tax_name == "Earned Income - Nonresident (percent)"].set_index("year").rate
    nonres_max = nonres[(nonres.index >= t) & (nonres.index <= t + 5)].max()

    rows.append([town.muni, town.municipality, town.county, t, town.route, " | ".join(acts),
                 occ_before, 0 if pd.isna(occ_at) else occ_at, nonres_max])

out = pd.DataFrame(rows, columns=["muni", "municipality", "county", "event_year", "route",
                                  "register_itemized_as", "occupation_tax_t_minus_1",
                                  "occupation_tax_t", "nonresident_rate_max_t_to_t5"])
out.to_csv(folder + "treated_town_register_check.csv", index=False)
print(out.groupby("route").agg(towns=("muni", "size"),
                               itemized=("register_itemized_as", lambda s: (s != "").sum()),
                               occupation_tax_dropped=("occupation_tax_t_minus_1", lambda s: (s > 0).sum()),
                               nonres_above_1=("nonresident_rate_max_t_to_t5", lambda s: (s > 1).sum())).to_string())
