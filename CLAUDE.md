# CLAUDE.md

Repo for the paper `manuscript/muni_tax_sorting.tex`. `README.md` has the run order, the script map and where each exhibit comes from. Read it before touching the pipeline.

## Model

Continuous stacked difference-in-differences at the municipality (Census county subdivision) level, PA, 2002 to 2019.

- Treatment: the muni resident EIT rate `dose_stack`, interacted with the binding cell (`treat_cell`: Inc-bind, Inc-becomes, Inc-nobind, reference NC). The SD resident rate enters the same way through `cell_sd` x `dose_sd`.
- A worker's bill is `max(muni resident + SD resident, work-side nonresident)`. A cell is assigned once per municipality, from the home stack versus the nonresident rate the year before and the year of the first rate change. Inc-nobind is the within-design placebo.
- Sample: towns whose cell (municipal or SD side) rests on a filled-in pre-2012 nonresident rate are dropped (117 towns, 26 municipal side).
- Fixed effects `stack_muni + stack_year[pre_level]` (`FE_STACK` in `config.R`): stack-year effects vary with the home stack the year before the event. Clustering `~muni`. Controls: `share_police`, `share_streets`, `share_debt_svc`, `share_intergov`, and the muni, SD and county effective property-tax rates.
- Pre-trends: realized-dose event study (each unit's cumulative change at +5 as a constant tag) plus the four-test battery in `3_robustness.R`.

Current headline, main model M (`data/results/headline_full_table.csv`), 2002 to 2019, log live-and-work per pp:
Inc-bind -0.499 (0.144), Inc-becomes -0.223 (0.055), Inc-nobind -0.098 (0.105). Pooled Inc -0.256 (0.053).
Inc-bind event study: post -0.487, pre -0.009, joint Wald p = 0.95, linear pre-slope p = 0.42. Every event study (cell, pooled, battery, figure) runs on the rows of its per-point model since 2026-12-19.
Act 32 split, Inc-bind: pre-2012 -0.537 (0.187), post -0.389 (0.120).
Robustness variants (`MODEL_VARIANT`, results in `data/results/variants/`): R1 filled rates kept, R2 no slopes, R3 balanced 2007-2014 cohorts. Inc-bind -0.394 / -0.418 / -0.558. `filled_noslopes` reproduces the earlier -0.307.
Run with `Rscript run_pipeline.R all` (5-core cap via `scripts/helpers/rpar.R`). dCDH (about 60 min) is not in `all`: run it with `Rscript run_pipeline.R dcdh`. Last run on M 2026-12-14.

## Open issues (not yet fixed)

- On the filled-rate sample without slopes the Inc-nobind placebo was significant (-0.232, 0.087); on M it is null (-0.098, p 0.35) but rests on 6 towns. Splitting live-and-work by LODES industry puts it on goods-producing job loss. Services alone gives Inc-bind -0.341 with a null placebo. Mechanism (residents moving vs. local jobs) is unresolved.
- The paper says Sun and Abraham (lines ~652 and ~931), but `sunab()` is not run anywhere.
- Erie's rate above the cap is an Act 205 pension surcharge, not an EIT increase. 16 Act 47 municipalities (Pittsburgh, Altoona, Johnstown, ...) are not in the estimation panel at all, so the Act 47 exclusion removes fewer cities than its list suggests.
- `1_build_panels.R` rewrites `data/raw/pa_eit_rate_panel.csv`, so raw is not strictly download-only.
- Specifications that differ from the headline (found in the 2026-10 code pass, not yet changed):
  - The decomposition Act 32 split has no SD co-treatment term. The pooled Act 32 split has one.
  - Fake timing: the decomposition placebo uses the realized dose, the pooled placebo uses the rate level.
  - Pre-trend battery: the decomposition version ignores the joint Wald and uses a regression pre-slope. The pooled version needs Wald p >= 0.10 and fits its slope by lm() on the lead estimates.
  - The EIT revenue section uses the dose as a change from the pre-event mean, not the level.
  - The averaged ATT SEs in `2_event_studies.R` treat event-time coefficients as independent.
- The legal routes behind the 51 treated increases (`data/raw/pa_legal_routes/`) are hand-classified and checked against the itemized rows of the DCED register (`build_record/register_check.py`). St. Marys is the one doubtful label. The route file, its evidence table and the build scripts are force-added to git (the rest of `data/` is ignored). The source PDFs and the open-space referendum table are not.

## Working rules

- Push scripts only. `data/`, `figures/`, `tables/` and PDFs stay out of git. One exception: the hand-classified files in `data/raw/pa_legal_routes/` (add new ones with `git add -f`).
- Never edit `manuscript/references.bib`. It is exported from Zotero. Hand over BibTeX instead.
- R: tidyverse, with data.table only for the large merges and the panel and stack builds. Comments: `# Section ----` headings plus a line or two, and one-line notes where a decision is made.
- Python: `~/packaging-test/pkg-test/bin/python`.
- New specs go into the existing script as a flagged section. Sections not in the paper are `PARKED` (flag FALSE), not deleted.
- Cell names: code and `data/results/` keep the short labels (Inc-bind, Inc-becomes, Inc-nobind). The paper, tables and figures print already binding, becomes binding and non-binding, through `CELL_NAMES` in `scripts/helpers/helpers.R`.
- Paper prose: no semicolons, no em dashes, no bold or italics for emphasis. Simple edits, no rewrites, never delete the author's comments.
- Check any number against `data/results/` before it goes into the paper.
