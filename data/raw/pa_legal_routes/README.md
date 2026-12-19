# Legal routes behind EIT rate increases

Built 2026-12-18. Which law let each treated municipality raise its resident EIT rate.

## Files

| File | What it is | Source |
|---|---|---|
| `open_space_referendums.csv` | Every local open-space referendum in PA, 1996 to 2026: county, municipality, date, finance mechanism, funds, pass/fail, percent yes. 165 of the report's 168 rows parsed. | Appendix 1 of WeConservePA, Local Municipal Open Space Referendums in Pennsylvania (2026), which draws on the Trust for Public Land LandVote database. https://library.weconservepa.org/library_items/2176/files/3033 |
| `pa_home_rule_charters.csv` | Municipalities with a home rule charter, optional plan or optional third-class-city charter, with the year it took effect. 82 home rule. | Section VIII of DCED, Home Rule in Pennsylvania, 12th ed., April 2023. https://dced.pa.gov/download/home-rule-pa-pdf/?wpdmdl=57752 |
| `treated_town_routes.csv` | The 51 treated municipalities in the headline sample with the route assigned to each raise and the basis for it. | Built from the two files above, the DCED rate panel, the headline sample and the sources named in the `basis` column. |
| `treated_town_route_evidence.md` and `.csv` | One row per treated municipality: the rate before and after, the lowest rate from t to t+5, the evidence for the route, whether the route holds from t to t+5, an evidence grade (A to D) and the source. | Built by `build_record/evidence.py` from `treated_town_routes.csv`, the DCED rate panel and the sources named in each row. |
| `treated_town_register_check.csv` | One row per treated municipality: the law the DCED register itemizes its earned income tax under, the municipal occupation tax the year before and the year of the raise, and the highest nonresident rate from t to t+5. | Built by `build_record/register_check.py` from `data/raw/pa_eit_rate_panel.csv` (the scraped DCED register). Runs from the project root. |
| `source_pdfs/` | The PDFs the tables were read from, plus the DCED Taxation Manual (11th ed., Nov. 2022), the Hazleton Act 47 Recovery Plan (June 2018) and Milford Township Ordinance 144 (Feb. 2007). | URLs above. Taxation Manual: https://www.lincolninst.edu/app/uploads/legacy-files/gwipp/upload/sources/Pennsylvania/2022/pa_2022_localgovservices_taxationmanual.pdf. Hazleton: https://mail.hazletoncity.org/images/Hazleton_Act_47_Recovery_Plan_-_Final_June_1_2018.pdf. Milford: https://milfordtownship.org/wp-content/uploads/2018/08/ord_144.pdf |
| `build_record/` | The scripts that produced the tables, the 2020 home rule list, and the decoded text of the 2023 list. | See below. |

## The 2023 home rule list is decoded

In the 2023 PDF the Section VIII table is stored in a scrambled font, so `pdftotext` returns substituted characters. `build_record/decode_hr2023.py` learns the one-to-one character key from rows that also appear in the 2020 edition and decodes the rest. All 102 rows decode with no unknown characters. Against the 2020 list the only differences are four charters added after March 2020 (Beaver Falls, Mahanoy City, New Castle, Towamencin) and Greenville's year (2020 in the 2023 edition, 2022 in the 2020 edition). Spot-check a few rows against the PDF before citing a year.

## How the route was assigned (`route` and `basis` columns)

Rules, applied in this order:

1. Distress. Hazleton is confirmed from its recovery plan (0.85 Act 205 levy; Act 47 levy from 2019). Shamokin and Harrisburg are assigned Act 47 because the raise came one to three years after designation. Erie and York are assigned Act 205 from search excerpts of their city codes. Their ordinances were not read.
2. Open space. A passed earned-income-tax referendum in the same municipality (name and county match) zero to two years before the event year.
3. Home rule. A home rule charter in force by the event year. This shows the authority existed, not that the ordinance used it. St. Marys is doubtful: the handbook says its charter keeps the Act 511 limits on non-real-estate taxes.
4. Within Act 511. The school district levied no EIT the year before and the municipal rate stayed at or under 1 percent.
5. Unknown otherwise.

Hand overrides, from sources read on 2026-12-18:

- Milford Twp (Bucks): open space. Ordinance 144 calls a 15 May 2007 referendum to replace a 2-mill open-space property tax with a 0.25 percent EIT. LandVote records that vote as a bond (62 percent yes), which is why rule 2 missed it.
- Lower Allen Twp: occupation-tax swap. Voters approved it in November 2012 and the commissioners raised the EIT from 0.5 to 0.6 percent. https://www.pennlive.com/midstate/2012/11/election_2012_results_lower_al_1.html and https://www.pennlive.com/midstate/2012/12/in_lower_allen_township_taxes.html

## Register check (2026-12-19)

From 2015-16 the DCED register splits each municipality's earned income tax by the law behind it (`tax_name`: Act 205, Act 47, Act 442 for open space, an Act 511 add-on). `build_record/register_check.py` reads those rows for the 51 towns. Statewide, 12 municipalities have an Act 205 resident levy and 15 an Act 47 one.

- Act 205 and Act 47: all five towns are itemized under the assigned law (Erie, York, Hazleton, Harrisburg, Shamokin).
- Open space: 25 of 27 have an Act 442 row equal to the raise. Charlestown and Elk are not itemized.
- Home rule: 10 of 11 have no other law itemized and a nonresident rate at or under 1 percent from t to t+5. Easton stays home rule for its 2009 raise, which was to residents only. Its levy reaches nonresidents from 2013 and is itemized under Act 205 from 2016.
- Bangor Borough (0.50 to 0.53 in 2004) and Armstrong Township, Indiana County (0.50 to 0.51 in 2004) are now occupation-tax swaps. Each had a municipal occupation tax the year before the raise and none from the raise year, and the register itemizes the add-on under Act 511, as it does for Lower Allen. This is inferred from the register. No referendum record was found.

The itemizing starts in 2015-16, so for earlier raises it shows the law behind the rate later on. The register has no home rule category.

Result: open space 27, home rule 11, Act 205 3, Act 47 2, occupation-tax swap 3, no exception needed 5.

This is a judgment-based classification. Rules 1, 3 and 4 are inferences unless the `basis` column says verified or confirmed.

## What is in git

The rest of `data/` is ignored. These files are force-added because they are hand-built and nothing regenerates them: this README, `treated_town_routes.csv`, `treated_town_register_check.csv`, the two evidence files, `pa_home_rule_charters.csv` and `build_record/`. Not in git: `source_pdfs/` (get them from the URLs above) and `open_space_referendums.csv` (a parsed copy of the WeConservePA appendix table; rebuild it with `build_record/parse_os.py` from that PDF).

## Replicability gap

The scripts in `build_record/` are a record, not a runnable step. They read PDF text extracted with `pdftotext -layout` and two exports of the headline sample (`town_cells.csv`, `rate_panel.csv`, written by `export_cells.R` from `build_headline_env()`), all in a session scratch folder. To make this reproducible, move the parse into `scripts/2_build_data/` and point it at `source_pdfs/`.
