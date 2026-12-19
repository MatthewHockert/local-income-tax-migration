"""Decode the font-scrambled Section VIII list in the 2023 DCED handbook.

The list is a one-to-one character substitution. The key is learned from rows
that also appear in the 2020 edition (same name, county and year).
"""
import re
import pandas as pd

L = open("hr2023.txt").read().split("\n")
old = pd.read_csv("pa_home_rule_charters.csv")

# scrambled rows: name, county, 4-char year, optional citation, form
pat = re.compile(r"^\s*(\S+)\s{2,}(\S+)\s{2,}(\S{4})\s+(?:(\S+)\s{2,})?(\S+)\s*$")
start = [i for i, l in enumerate(L) if l.strip().startswith("!\"\"#&G09&+/?G'")][0]
raw = []
for l in L[start:]:
    m = pat.match(l)
    if m:
        raw.append(m.groups())
print("scrambled rows:", len(raw))

key = {"+": " "}
# seed from the first row, which is Allentown City / Lehigh / 1997 / Home Rule
for g, p in [(raw[0][0], "Allentown+City"), (raw[0][1], "Lehigh"), (raw[0][2], "1997"), (raw[0][4], "Home+Rule")]:
    assert len(g) == len(p), (g, p)
    for a, b in zip(g, p):
        key[a] = " " if b == "+" else b


def dec(s):
    return "".join(key.get(c, "?") for c in s)


def consistent(g, p):
    if len(g) != len(p):
        return False
    inv = {v: k for k, v in key.items()}
    for a, b in zip(g, p):
        if a in key and key[a] != b:
            return False
        if a not in key and b in inv:
            return False
    return True


targets = set()
for r in old.itertuples():
    targets.add(r.municipality)
    targets.add(r.county)
    targets.add(str(r.effective_year))
    targets.add(r.form)
    if isinstance(r.charter_citation, str):
        targets.add(r.charter_citation)

changed = True
while changed:
    changed = False
    for row in raw:
        for g in row:
            if not g or "?" not in dec(g):
                continue
            d = dec(g)
            cands = [p for p in targets if len(p) == len(g) and consistent(g, p)
                     and sum(x != "?" for x in d) >= 2]
            if len(cands) == 1:
                for a, b in zip(g, cands[0]):
                    if a not in key:
                        key[a] = b
                        changed = True

rows = [[dec(x) if x else "" for x in r] for r in raw]
d = pd.DataFrame(rows, columns=["municipality", "county", "effective_year", "charter_citation", "form"])
bad = d[d.apply(lambda r: "?" in "".join(r), axis=1)]
print("rows with undecoded characters:", len(bad))
print(bad.to_string(index=False))
d = d[d.form.isin(["Home Rule", "Optional Plan", "Optional 3rd Class City Charter"])]
d = d[d.municipality.str.contains("City|Borough|Township|Town|Municipality|Twp")]
d.to_csv("pa_home_rule_charters_2023.csv", index=False)
print(d.form.value_counts().to_string())
a = set(zip(old.municipality, old.county, old.form))
b = set(zip(d.municipality, d.county, d.form))
print("added in 2023:", sorted(b - a))
print("dropped vs 2020:", sorted(a - b))
m = old.merge(d, on=["municipality", "county", "form"], suffixes=("_2020", "_2023"))
m["effective_year_2023"] = m.effective_year_2023.astype(int)
print("year differs:", m[m.effective_year_2020 != m.effective_year_2023][["municipality", "effective_year_2020", "effective_year_2023"]].to_string(index=False))

# check: decode every line of the section and look for rows the pattern missed
full = [dec(l) for l in L[start - 12:]]
open("hr2023_section8_decoded.txt", "w").write("\n".join(full))
print([x.strip() for x in full if "haron" in x or "ermitage" in x])

# final table: parse the decoded lines, so odd spacing or case in the form column does not drop a row
rows = []
for x in full:
    x = x.replace("?", " ")
    m = re.match(r"^\s*(\S.*?)\s{2,}(\S.*?)\s{2,}(\d{4})\s*(.*?)\s*(Home\s+Rule|Optional\s+Plan|Optional\s+3rd\s+Class\s+City\s+Charter)\s*$", x, re.I)
    if m:
        form = re.sub(r"\s+", " ", m.group(5)).title().replace("3Rd", "3rd")
        rows.append([m.group(1), m.group(2), int(m.group(3)), m.group(4).strip(), form])
d = pd.DataFrame(rows, columns=["municipality", "county", "effective_year", "charter_citation", "form"])
d = d[d.municipality.str.contains("City|Borough|Township|Town|Municipality|Twp")]
d.to_csv("pa_home_rule_charters_2023.csv", index=False)
print("FINAL", len(d)); print(d.form.value_counts().to_string())
a = set(zip(old.municipality, old.county, old.form)); b = set(zip(d.municipality, d.county, d.form))
print("added in 2023:", sorted(b - a)); print("dropped vs 2020:", sorted(a - b))
