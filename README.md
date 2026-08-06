# pisa-analyses — reproduction repository

Canonical repository: https://github.com/latrodektus/PISA-5-country-analysis

Analysis code for **"Gendered digital life tracks the adolescent STEM-aspiration
gap but accounts for little of it: evidence from 51 economies and five national
panels."** Every estimate in the manuscript is produced by a script in `R/`,
written to a CSV collected under `outputs/`, and summarised in a readable
report. No microdata are distributed with, or written into, this repository.

## Design in one paragraph

Phase 1 (PISA 2022; 80 economies; 613,744 students) characterises the gendered
STEM-aspiration gap, re-tests the gender-equality paradox three ways, and tests
whether the gender segregation of digital life (gaming male-skewed, social media
female-skewed) tracks the gap — with a pre-specified robustness battery
(family-wise FDR, Spearman, GGGI+GDP partials, leave-one-out, log-OR gap metric).
Phase 2 fits one harmonised individual-level model (STEM aspiration ~ gaming ×
sex + social media × sex; narrow professional-STEM outcome, health separate) in
five national panels — Australia (LSAY), UK (MCS), Germany (NEPS), USA (HSLS:09),
Korea (KELS) — each under its producer-recommended survey design with BH-FDR
within technology families. The synthesis pools the harmonised full-sample and
low-SES models by two-stage fixed- AND random-effects meta-analysis
(DerSimonian–Laird) with Q, I² and τ for every term.

## Data access (required before running)

| Component | Data | Access route |
|---|---|---|
| Phase 1 | PISA 2022 student files | OECD website (public; step 01 downloads) |
| Australia | LSAY Y15 v9.0 | NCVER via ADA Dataverse (restricted) |
| UK | MCS Sweep 6 (SN 8156) + LFF (SN 8172) | UK Data Service, End-User Licence |
| Germany | NEPS SC4 Scientific Use File | LIfBi Data Use Agreement |
| USA | HSLS:09 public-use | NCES website (public) |
| Korea | KELS 2013 | NILE/KEDI research data service |

Place each dataset in its pipeline folder (`PISA-R/`, `MCS/`, `NEPS/`, `USA/`,
`KELS/`, `lsay_data/`) as documented in each folder's README; the Australian
processed files are built by the companion `lsay-stem-pipeline` repository.

## Deposited inputs

`inputs/gggi_2022_template.csv` holds the **WEF Global Gender Gap Index 2022**
score for each of the 80 PISA 2022 economies, used as a moderator in the
`phase1/14` meta-regression. 73 of the 80 are filled; the seven blanks
(Chinese Taipei, Croatia, Hong Kong SAR, Kosovo, Macao SAR, the Palestinian
Authority and Uzbekistan) are economies the WEF report does not cover, and they
drop from the meta-regression rather than being imputed.

**Source and attribution.** Scores are transcribed from Table 1.1 of the *Global
Gender Gap Report 2022* (World Economic Forum, Geneva, July 2022; ISBN-13
978-2-940631-36-0), available at
<https://www.weforum.org/publications/global-gender-gap-report-2022/>. The
report's Terms of use permit Data to be distributed or reproduced provided it
appears accurately and is attributed to the World Economic Forum, and that
attribution requirement travels with the Data to anyone who obtains it from
this repository. Selling the Data as part of a database or as a stand-alone
product requires prior permission from the WEF (CNES@weforum.org). The report
PDF itself is **not** redistributed here; only these values are, keyed to the
PISA economy list and our own ISO3 crosswalk.

**To reproduce.** Copy this file to `PISA-R/inputs/gggi_2022_template.csv`
before running. Script `phase1/15` reads it there, joins it to the World Bank
2022 figures it pulls from the WDI API, and writes
`PISA-R/inputs/country_covariates_2022.csv`, which carries `gggi_source` and
`gggi_year` provenance columns. If the file is absent, 15 writes a blank
template instead and 14 reports the moderators as missing rather than failing,
so check the preflight line in `outputs/run_log.md`.

## How this repository is used (private runs, public aggregates)

The workflow mirrors the companion `lsay-stem-pipeline` repository. The
maintainers run the pipeline **privately**, on machines holding the licensed
data; only **aggregate model outputs** (coefficients, rates, correlations,
pooled estimates — collected under `outputs/`) and the rendered
`analysis.html` are committed. **No microdata ever enter the repository**:
the collector copies only aggregate tables and additionally blocks any file
whose name suggests unit records, and `.gitignore` blocks every common
microdata format repo-wide as a second line of defence. Reviewers can render
or read `analysis.qmd` with no data access at all; researchers who obtain the
data through the custodians listed above can reproduce everything with
`run_all.R`.

## How to run (data holders only)

1. Open `run_all.R`, edit **one line**: `PROJECT_ROOT` = the directory containing
   the data-holding pipeline folders listed above plus `pooled_stem_levers/`.
   Optional: `RUN_STAGES` re-runs a subset (e.g. only `pooled`).
2. Set `DRY_RUN <- TRUE` and source it once. The preflight checks packages,
   data folders, every script path, and how many economies have a WEF gender-gap
   score entered. Fixing those now is cheaper than discovering them hours in.
3. Set `DRY_RUN <- FALSE` and `source("run_all.R")`. Stages run in dependency
   order (Phase 1 → five country cases → pooled synthesis → figures) and
   aggregate outputs are collected into `outputs/<stage>/`. **PISA 2022 is
   downloaded only if `PISA-R/pisa_data/` is absent or empty** (set
   `FORCE_PISA_DOWNLOAD <- TRUE` to re-pull).
4. Read the **Expected outputs** section at the end of `outputs/run_log.md`.
   Scripts are run inside `tryCatch`, so one failure does not abort the rest of
   the funnel — which means a run can finish looking healthy while a deliverable
   is missing. That section is the check.

Two ordering constraints are load-bearing and are encoded in `run_all.R`:
`phase1/15` builds the 2022 country covariates that `phase1/14` uses as
meta-regression moderators, so 15 runs first; and `phase1/16` reads 14's
`ind52_meta.csv` to build the unadjusted-versus-adjusted comparison.
5. `quarto render analysis.qmd` — the reviewer walkthrough, reading ONLY the
   collected aggregate CSVs.

Requirements: R ≥ 4.2 with `survey`, `EdSurvey`, `haven`, `dplyr`/`readr`,
`ggplot2` (figures); Quarto + `knitr` for the walkthrough.

## Statistical conventions

Design-correct inference everywhere: BRR-Fay (AUS; k=0.5, 80 replicates), Taylor
linearisation with strata/PSU (UK, DE), BRR 200 replicates (USA), school
clustering (Korea; no sampling weight is released in the public KELS file —
documented at the point of use). Plausible values pooled by Rubin's rules
(Phase 1). BH-FDR within pre-specified families; only q<.05 is called robust.
Meta-analysis: fixed-effect and DerSimonian–Laird random-effects, both reported;
where I² is material the RE estimate is quoted. The Korean outcome is classified
from free Korean occupation text via the editable lookup
`KELS/data/occupation_stem_map.csv`, externally validated against the Phase-1
Korean male rate (16.6% vs 16.4%).

## Script → manuscript map

| Component | Scripts | Manuscript |
|---|---|---|
| `R/phase1/00–12` | PISA pipeline: gaps, paradox tests, segregation correlations, moderation | Results §1–2; Tables 1–2 |
| `R/phase1/13_phase1_robustness.R` | FDR/Spearman/partials/LOO/log-OR battery | Table 2 robustness columns |
| `R/phase1/15_country_covariates_2022.R` | 2022-vintage country covariates: World Bank WDI via API, WEF GGGI 2022 from Table 1.1, explicit 80-row PISA→ISO3 crosswalk. **Runs before 14** | Methods; meta-regression moderators |
| `R/phase1/14_individual_level_ict_models.R` | **One instrument, 51 economies**: the harmonised individual-level model fitted separately in every economy that ran the optional ICT questionnaire; RE meta; g-computation gap decomposition; meta-regression on gaming prevalence and sex division | Results §3; Figures A–C |
| `R/phase1/16_ind52_achievement_sensitivity.R` | the same 51 economies adjusted for science achievement, plausible values pooled by Rubin's rules, unadjusted-vs-adjusted comparison | achievement sensitivity |
| `R/phase1/17_ind52_figures.R` | the four 51-economy figures, from aggregate CSVs only | Figures A–D |
| `R/australia/52→51→53` | narrow-ISCO recode; harmonised model (+social,+total); FDR | Tables 3–4 (AUS) |
| `R/uk/00–03` | MCS extract + models + diary robustness | Tables 3–4 (UK) |
| `R/uk/04_diary_selection.R` | diary-completion selection; within-subsample re-fit | affinity-vs-dose section |
| `R/germany/00–03`, `R/usa/00–03`, `R/korea/00–03` | NEPS / HSLS / KELS extracts + models | Tables 3–4 (DE, USA, KR) |
| `R/pooled/10–14` | harmonised low-SES models + extracts, per country | Table 5 (low-SES rows) |
| `R/pooled/20_pool.R` | k=5 two-stage pooling + design-light IPD | Table 5 |
| `R/pooled/30_fullsample_models_and_re_meta.R` | full-sample harmonised models; FE/RE meta with Q/I²/τ | Table 5; synthesis section |
| `R/pooled/31_meta_reml_hk_influence.R` | inference appropriate to k=5: REML τ², Hartung–Knapp intervals, prediction intervals, Q-profile bounds on τ² and I², leave-one-country-out influence, and the reported bounds on the gaming × sex interaction | Table 6; small-k inference |
| `R/pooled/40_gap_decomposition.R` | g-computation on the probability scale: the observed sex gap, the gap predicted when girls are given boys' digital-use distributions, and the share that closes | Table 7; the "accounts for little of it" claim |
| `R/pooled/41_required_slope_for_lever.R` | how strong gaming's slope among girls would have to be for closing the exposure gap to close 25% or 50% of the aspiration gap, against what is observed and its upper confidence limit | the magnitude test of the lever claim |
| `R/figures/90_manuscript_figures.R` | Figures 1–4, built from collected aggregate CSVs only (no data access needed) | all figures |

Companion results memos (`PHASE1_MEMO.md`, `PHASE2_CASE1–5`) are the locked
narrative record and live with the data folders.

## Data protection

All outputs are aggregate model estimates; `.gitignore` blocks every common
microdata format everywhere in the repo, whitelisting only `outputs/**/*.csv`.
Do not weaken these rules — several custodians prohibit any redistribution.

## Licence

Code: MIT. Data: under each custodian's access conditions; never redistributed.
