# Chronic Ischaemic Heart Disease in National Health Insurance, 2017-2024

ARC Working Paper No. 16, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/16/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-016-ihd/releases/tag/v1) (ARC-WP-016-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Ischaemic heart disease is the largest single cause of cardiovascular death worldwide. In 2019, ischaemic heart disease accounted for 9.14 million of the 18.6 million cardiovascular deaths (Roth et al., 2020). Guidelines place long-term medical therapy and risk-factor control at the centre of chronic care (Knuuti et al., 2020). Little is known from JKN claims about how many patients with chronic ischaemic heart disease the scheme serves, where the patients are served, how the patients fare in hospital and what care costs. The study described patients with chronic ischaemic heart disease served by JKN in hospital from 2017 to 2024.

<details><summary>Abstract</summary>

Background. Ischaemic heart disease is the largest single cause of cardiovascular death worldwide. In 2019, ischaemic heart disease accounted for 9.14 million of the 18.6 million cardiovascular deaths (Roth et al., 2020). Guidelines place long-term medical therapy and risk-factor control at the centre of chronic care (Knuuti et al., 2020). Little is known from JKN claims about how many patients with chronic ischaemic heart disease the scheme serves, where the patients are served, how the patients fare in hospital and what care costs. The study described patients with chronic ischaemic heart disease served by JKN in hospital from 2017 to 2024.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, a one per cent sample of households. The sample included 41,959 patients with a hospital claim coded I20, I24 or I25, weighted to 3,674,838 patients in the national projection of JKN members. Annual measures included the number of patients served and the rate per 100,000 members. The analysis described setting, severity, length of stay and referral. Measures included case fatality, readmission, comorbidity, revascularisation recognised from the text of the package and the verified amount of claims. The analysis compared rates by membership segment, island and province, and compared patients served with heart disease reported in the 2018 community survey.

Findings. The weighted number of patients served rose from 516,471 in 2017 to 1,329,867 in 2024, and the rate per 100,000 members rose from 274.8 to 478.6. Of the patients, 35.3% were ever admitted, and outpatient claims accounted for 94.1% of weighted claims. Case fatality among inpatient episodes was 5.31% and rose from 3.48% below 40 years to 9.18% at 75 years or more. Hypertension was recorded for 68.7% of patients, heart failure for 51.3% and diabetes for 32.1%. Revascularisation was recorded in 10.0% of inpatient episodes. The share ranged from 11.6% outside the subsidised segments to 5.4% in the subsidised segments, and from 11.3% in Java to 2.6% in Maluku and Papua. The verified amount of hospital claims in 2024 was IDR 4.84 trillion. The highest 10% of patients carried 64.2% of the amount. Patients served in 2024 numbered 4.79 per 1,000 members, against 14.63 per 1,000 for heart disease reported in 2018.

Interpretation. JKN serves a growing number of patients with chronic ischaemic heart disease, mostly in hospital outpatient care. Claims show unequal access to revascularisation but cannot show whether patients receive secondary prevention drugs. The number of patients served is a lower bound for disease in the community. The crude rate by membership segment follows members’ age and does not show an inverse care law. The case rule, recognition of procedures from the text of the package and partial death records limit the estimates. Dispensing records, procedure codes and a death register would show whether care follows the guidelines.

Keywords: chronic ischaemic heart disease; coronary heart disease; national health insurance; claims data; revascularisation; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_ihd_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (18 scripts in R, with the style files of the render; 22 files in all). |
| `outputs/` | 6 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 173 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `forcats`, `ggplot2`, `gt`, `haven`, `jsonlite`, `knitr`, `patchwork`, `ragg`, `rmapshaper`, `scales`, `sf`, `stringr`, `svglite`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/engine_ihd.R`.
5. The render reads intermediate files written by the analysis steps (`hospital_claims.rds`, `ihd_jkn_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_ihd_EN.qmd`. The header comment of `report_ihd_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/16/ and update the suppression first.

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

<details><summary>Tables in outputs/ (6)</summary>

- `outputs/tables/A1_year_total.csv`
- `outputs/tables/Z2_rj_intensity.csv`
- `outputs/tables/framework_fig1.csv`
- `outputs/tables/A1_year_total.csv`
- `outputs/tables/Z2_rj_intensity.csv`
- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (173)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A1_year_type.csv`
- `tables/A2_prev_rate.csv`
- `tables/A2_prev_rate_tab.csv`
- `tables/A3_incidence.csv`
- `tables/A4_year_age.csv`
- `tables/A4_year_age_wide.csv`
- `tables/A5_age_sex.csv`
- `tables/A5_pyramid.csv`
- `tables/A6_sex.csv`
- `tables/A7_geo_island.csv`
- `tables/A7_geo_prov.csv`
- `tables/B1_fktp_year.csv`
- `tables/B1_fktp_year_tab.csv`
- `tables/B2_coverage.csv`
- `tables/C1_care_level.csv`
- `tables/C2_care_year.csv`
- `tables/C3_sev_age.csv`
- `tables/C3_sev_fkl23.csv`
- `tables/C4_los_band.csv`
- `tables/C4_los_type.csv`
- `tables/C4_los_year.csv`
- `tables/C5_kelas_rs.csv`
- `tables/C5_ownership.csv`
- `tables/C6_dx_top.csv`
- `tables/D1_referrer_type.csv`
- `tables/D2_referral_geo.csv`
- `tables/D2_referral_geo_tab.csv`
- `tables/D3_referral_rate.csv`
- `tables/E1_mf_geo.csv`
- `tables/E1_mf_geo_tab.csv`
- `tables/F0_cohort.csv`
- `tables/F0_ihd_context.csv`
- `tables/F0_ihd_context_tab.csv`
- `tables/F1_cfr_age.csv`
- `tables/F1_cfr_age_tab.csv`
- `tables/F1_cfr_sex.csv`
- `tables/F1_cfr_type.csv`
- `tables/F2_cfr_sev.csv`
- `tables/F3_mort30_age.csv`
- `tables/F3_mort30_age_tab.csv`
- `tables/F3_mort30_sex.csv`
- `tables/F4_cfr_year.csv`
- `tables/F5_mort_overall.csv`
- `tables/F5_readmit.csv`
- `tables/F5_readmit_tab.csv`
- `tables/G1_comorbid.csv`
- `tables/G2_comorbid_count.csv`
- `tables/G2_comorbid_count_tab.csv`
- `tables/H1_cost_year.csv`
- `tables/H1_cost_year_tab.csv`
- `tables/H2_cost_age.csv`
- `tables/H2_cost_age_tab.csv`
- `tables/H3_cost_island.csv`
- `tables/H3_cost_revasc.csv`
- `tables/H3_cost_setting.csv`
- `tables/H4_cbg_top.csv`
- `tables/H5_pareto.csv`
- `tables/H5_vhc.csv`
- `tables/H5_vhc_tab.csv`
- `tables/I1_equity_seg.csv`
- `tables/I1_equity_seg_tab.csv`
- `tables/I2_served_island.csv`
- `tables/I3_served_prov.csv`
- `tables/I4_kelas_pt.csv`
- `tables/I4_served_age.csv`
- `tables/I5_repr_sex.csv`
- `tables/L2_cumulative.csv`
- `tables/L5_served_rate_seg.csv`
- `tables/L6_conc_index.csv`
- `tables/S1_sens_pathway.csv`
- `tables/S1_sens_pathway_tab.csv`
- `tables/S2_cfr_pathway.csv`
- `tables/S2_cfr_pathway_tab.csv`
- `tables/T1_gap_natl.csv`
- `tables/T2_gap_prov.csv`
- `tables/T2_gap_prov_tab.csv`
- `tables/X0_revasc_overall.csv`
- `tables/X1_revasc_year.csv`
- `tables/X1_revasc_year_tab.csv`
- `tables/X2_revasc_age.csv`
- `tables/X3_revasc_island.csv`
- `tables/X3_revasc_seg.csv`
- `tables/X4_cfr_revasc.csv`
- `tables/X5_iccu.csv`
- `tables/X5_type_split.csv`
- `tables/Z1_cascade.csv`
- `tables/A1_year_type.csv`
- `tables/A2_prev_rate.csv`
- `tables/A2_prev_rate_tab.csv`
- `tables/A3_incidence.csv`
- `tables/A4_year_age.csv`
- `tables/A4_year_age_wide.csv`
- `tables/A5_age_sex.csv`
- `tables/A5_pyramid.csv`
- `tables/A6_sex.csv`
- `tables/A7_geo_island.csv`
- `tables/A7_geo_prov.csv`
- `tables/B1_fktp_year.csv`
- `tables/B1_fktp_year_tab.csv`
- `tables/B2_coverage.csv`
- `tables/C1_care_level.csv`
- `tables/C2_care_year.csv`
- `tables/C3_sev_age.csv`
- `tables/C3_sev_fkl23.csv`
- `tables/C4_los_band.csv`
- `tables/C4_los_type.csv`
- `tables/C4_los_year.csv`
- `tables/C5_kelas_rs.csv`
- `tables/C5_ownership.csv`
- `tables/C6_dx_top.csv`
- `tables/D1_referrer_type.csv`
- `tables/D2_referral_geo.csv`
- `tables/D2_referral_geo_tab.csv`
- `tables/D3_referral_rate.csv`
- `tables/E1_mf_geo.csv`
- `tables/E1_mf_geo_tab.csv`
- `tables/F0_cohort.csv`
- `tables/F0_ihd_context.csv`
- `tables/F0_ihd_context_tab.csv`
- `tables/F1_cfr_age.csv`
- `tables/F1_cfr_age_tab.csv`
- `tables/F1_cfr_sex.csv`
- `tables/F1_cfr_type.csv`
- `tables/F2_cfr_sev.csv`
- `tables/F3_mort30_age.csv`
- `tables/F3_mort30_age_tab.csv`
- `tables/F3_mort30_sex.csv`
- `tables/F4_cfr_year.csv`
- `tables/F5_mort_overall.csv`
- `tables/F5_readmit.csv`
- `tables/F5_readmit_tab.csv`
- `tables/G1_comorbid.csv`
- `tables/G2_comorbid_count.csv`
- `tables/G2_comorbid_count_tab.csv`
- `tables/H1_cost_year.csv`
- `tables/H1_cost_year_tab.csv`
- `tables/H2_cost_age.csv`
- `tables/H2_cost_age_tab.csv`
- `tables/H3_cost_island.csv`
- `tables/H3_cost_revasc.csv`
- `tables/H3_cost_setting.csv`
- `tables/H4_cbg_top.csv`
- `tables/H5_pareto.csv`
- `tables/H5_vhc.csv`
- `tables/H5_vhc_tab.csv`
- `tables/I1_equity_seg.csv`
- `tables/I1_equity_seg_tab.csv`
- `tables/I2_served_island.csv`
- `tables/I3_served_prov.csv`
- `tables/I4_kelas_pt.csv`
- `tables/I4_served_age.csv`
- `tables/I5_repr_sex.csv`
- `tables/L2_cumulative.csv`
- `tables/L5_served_rate_seg.csv`
- `tables/L6_conc_index.csv`
- `tables/S1_sens_pathway.csv`
- `tables/S1_sens_pathway_tab.csv`
- `tables/S2_cfr_pathway.csv`
- `tables/S2_cfr_pathway_tab.csv`
- `tables/T1_gap_natl.csv`
- `tables/T2_gap_prov.csv`
- `tables/T2_gap_prov_tab.csv`
- `tables/X0_revasc_overall.csv`
- `tables/X1_revasc_year.csv`
- `tables/X1_revasc_year_tab.csv`
- `tables/X2_revasc_age.csv`
- `tables/X3_revasc_island.csv`
- `tables/X3_revasc_seg.csv`
- `tables/X4_cfr_revasc.csv`
- `tables/X5_iccu.csv`
- `tables/X5_type_split.csv`
- `tables/Z1_cascade.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Chronic Ischaemic Heart Disease in National Health Insurance, 2017-2024* (ARC Working Paper No. 16, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/16/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
