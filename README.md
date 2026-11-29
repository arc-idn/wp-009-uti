# Urinary Tract Infection in the JKN Claims Sample, 2015-2024

ARC Working Paper No. 9, version 1 (29 November 2026). ARC Research Center, Infectious Disease. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/9/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-009-uti/releases/tag/v1) (ARC-WP-009-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Urinary tract infection is common, and most episodes are treated outside hospital. Admission for the infection is therefore used as a marker of primary care performance. The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for primary care and hospital care. Little is known from JKN claims about the patients served by the scheme, the link between primary care and admission, the death ratio, hospital care costs and equality of use. The study described urinary tract infection and pyelonephritis in JKN claims from 2015 to 2024. Eight research questions covered patients served and admitted, patient characteristics, primary care, hospital care and referral, death, coexisting conditions, cost and equality of use.

<details><summary>Abstract</summary>

Background. Urinary tract infection is common, and most episodes are treated outside hospital. Admission for the infection is therefore used as a marker of primary care performance. The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for primary care and hospital care. Little is known from JKN claims about the patients served by the scheme, the link between primary care and admission, the death ratio, hospital care costs and equality of use. The study described urinary tract infection and pyelonephritis in JKN claims from 2015 to 2024. Eight research questions covered patients served and admitted, patient characteristics, primary care, hospital care and referral, death, coexisting conditions, cost and equality of use.

Methods. The study used the regular 1% household sample of the BPJS Kesehatan Sample Data, weighted to produce national projections. A patient is a person with at least one record coded ICD-10 N10-N13, N30 or N39 in hospital care or primary care. The cohort comprised 92,764 sample patients, including 55,661 with a hospital claim. The analysis described patients by year, diagnostic group, age, sex and province. Measures included primary care contacts and recorded primary care contact before admission, hospital care and referral, death in hospital and in the cohort, coexisting conditions, the verified amount of hospital claims (FKL48) and served rates by sex, membership segment and province. The analysis was descriptive, and the hypotheses stated in the framework were tested by description.

Findings. The weighted cohort comprised 7,508,906 patients from 2015 to 2024. The weighted number of patients served per year rose from 522,849 in 2015 to 984,385 in 2019, fell to 683,404 in 2021 and reached 1,460,275 in 2024. Weighted admissions rose from 224,014 to 522,064. Women made up 58.7% of patients, and the ratio of women to men was 2.0 to 1 at ages 18 to 44 years and below 1 at ages 65 years and over. Of the 30,418 sample patients admitted with a code, 92.7% had no recorded primary care contact for the infection before admission. Outpatient claims accounted for 70.0% of weighted hospital claims. The sample recorded 872 deaths in hospital among 36,927 inpatient episodes, or 2.36 per 100 episodes, with a ratio of 5.66 at ages 65 years and over. Hypertension (29.2%), stones (23.4%) and diabetes (16.3%) were the most frequent coexisting conditions among patients with a hospital claim. The verified amount of hospital claims was IDR 20,135 billion in 2015 to 2024 and IDR 3,716 billion in 2024, with inpatient claims accounting for 85.6% of the amount. The cumulative served rate was 39.0 per 1,000 members among formal-sector employees and 15.3 among members subsidised from the central budget. Across provinces, the cumulative served rate per 100,000 members ranged from 1,006 in Papua to 5,572 in DI Yogyakarta.

Interpretation. JKN claims describe a growing served burden of urinary tract infection codes, mostly among women of working age and older adults. The burden reaches hospital mostly without a recorded primary care contact for the infection, and the burden is served unevenly across membership segments and provinces. Claims capture patients with a recorded code, so weighted counts do not measure the incidence of urinary tract infection. The upper-tract and unspecified codes include obstruction and other disorders besides infection. The weighted member count exceeds the population of Indonesia, so served rates need checking before use in planning. Death in hospital is a lower bound, the served rate describes use and not need, and the amount covers whole claims that include procedures and dialysis. Separating infection from obstruction in the codes, linking claims to urine cultures and adding annual member counts by province would allow monitoring of admission, outcome and equity of access.

Keywords: urinary tract infection; pyelonephritis; national health insurance; claims data; primary care; hospital care; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_uti_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (14 scripts in R, with the style files of the render; 19 files in all). |
| `outputs/` | 3 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 51 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `lubridate`, `stringr`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/sql_engine/engine_uti.R`.
5. Render the paper from the `paper/` folder: `cd paper && quarto render report_uti_EN.qmd`. The header comment of `report_uti_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
6. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/9/ and update the suppression first.

## Pitfalls of the claims data, and checks before trusting a rerun

A rerun that misses one of these points gives plausible but different numbers, without an error:

1. The case definition reads the admission diagnosis (FKL15A), the primary diagnosis (FKL16), the other diagnosis
   fields (FKL17A, FKL18 and the secondary diagnoses, SDX) and, in primary care, FKP15. FKL15A is empty in 2015 and
   2016, when the diagnosis is held in FKL16, so a definition on FKL15A alone loses two years. FKL17A alone is almost
   always a follow-up code and does not define a case.
2. The INA-CBG case-mix code (FKL19A) is numeric before 2017 and a description from 2017. A procedure identified by
   its description (surgery, endoscopy, dialysis, transfusion) can be counted from 2017 only.
3. Counts read from the database as 64-bit integers (`bit64::integer64`) print as nonsense values unless `bit64` is
   loaded and the columns are converted before arithmetic.
4. The member key PSTV01 is text in the hospital claims and a number in the primary-care claims and the member file.
   Convert both sides to the same type in every join, or the join returns no rows.
5. The concentration index is computed on the original segment labels (PBI APBN, PBI APBD, PBPU (Mandiri), PPU,
   Bukan Pekerja); computing the index on translated labels drops segments and changes the value.
6. In `dplyr::summarise()`, a column that is reassigned is not the original column for the rest of the same call;
   compute a ratio before reassigning a count, or give the count a new name.
7. The sample has no hospital identifier (FKL03 is a date), and the referral link FKP02 is mostly empty.

Field codes used throughout: FKL10 1 outpatient, 2 inpatient; FKL14 = 3 death in hospital; FKL23 severity 2 mild,
3 moderate, 4 severe; FKL48 verified amount; PSTV15 weight; PSTV18 year of death.

Checks before trusting a rerun: the burden series covers 2015 to 2024; no case-fatality or rate table is all zero; the
concentration index does not change between language editions; weighted counts exceed sample counts and totals agree
across tables.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables in outputs/ (3)</summary>

- `outputs/tables/A_prev_year_total.csv`
- `outputs/tables/L0_cohort_flow.csv`
- `outputs/tables/L0_strata.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (51)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A_age_dist.csv`
- `tables/A_age_sex.csv`
- `tables/A_dx4.csv`
- `tables/A_geo_island.csv`
- `tables/A_geo_prov.csv`
- `tables/A_incidence.csv`
- `tables/A_inp_adm_year.csv`
- `tables/A_inp_pts_year.csv`
- `tables/A_prev_rate100k.csv`
- `tables/A_prev_year_grp.csv`
- `tables/A_sex_dist.csv`
- `tables/B_coverage.csv`
- `tables/B_fktp_before_inp.csv`
- `tables/B_fktp_dx.csv`
- `tables/B_fktp_year.csv`
- `tables/C_emergency_year.csv`
- `tables/C_los_class.csv`
- `tables/C_los_grp.csv`
- `tables/C_ownership.csv`
- `tables/C_recurrence.csv`
- `tables/C_setting.csv`
- `tables/C_util_year.csv`
- `tables/D_ref_gate_setting.csv`
- `tables/D_referral_geo.csv`
- `tables/D_referral_rate.csv`
- `tables/D_referrer_type.csv`
- `tables/E_mf_geo_prov.csv`
- `tables/E_service_deserts.csv`
- `tables/F_cfr_age.csv`
- `tables/F_cfr_grp.csv`
- `tables/F_mort_by_grp.csv`
- `tables/F_mort_year.csv`
- `tables/G_comorbid.csv`
- `tables/G_comorbid_count.csv`
- `tables/H_cbg_top.csv`
- `tables/H_cost_grp.csv`
- `tables/H_cost_setting.csv`
- `tables/H_cost_year.csv`
- `tables/H_pareto.csv`
- `tables/H_unit_cost_grp.csv`
- `tables/I_age_std_seg.csv`
- `tables/I_concentration_index.csv`
- `tables/I_prov_rate.csv`
- `tables/I_repr_index.csv`
- `tables/I_seg_rate.csv`
- `tables/I_ses_gradient_test.csv`
- `tables/I_sex_rate.csv`
- `tables/R1_comorbid_shares_revision.csv`
- `tables/Table1_characteristics.csv`
- `tables/Table1_n.csv`

</details>

## How to cite

ARC Research Center, Infectious Disease (2026). *Urinary Tract Infection in the JKN Claims Sample, 2015-2024* (ARC Working Paper No. 9, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/9/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
