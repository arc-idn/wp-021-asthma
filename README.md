# Asthma in Indonesia’s National Health Insurance, 2015-2024

ARC Working Paper No. 21, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/21/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-021-asthma/releases/tag/v1) (ARC-WP-021-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Guidelines recommend regular inhaled treatment for asthma, a chronic airway disease, and admission for asthma is used as a sign of weak primary care (Reddel et al., 2022; Rosano et al., 2013). Little is known from JKN claims about how many patients with asthma the scheme serves, where the patients receive care, how the patients fare in hospital and what the care costs. The study described patients with asthma served by JKN from 2015 to 2024 and compared patients served with asthma diagnosed in national surveys.

<details><summary>Abstract</summary>

Background. Guidelines recommend regular inhaled treatment for asthma, a chronic airway disease, and admission for asthma is used as a sign of weak primary care (Reddel et al., 2022; Rosano et al., 2013). Little is known from JKN claims about how many patients with asthma the scheme serves, where the patients receive care, how the patients fare in hospital and what the care costs. The study described patients with asthma served by JKN from 2015 to 2024 and compared patients served with asthma diagnosed in national surveys.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, a one per cent sample of households. The sample included 62,300 patients with a claim coded J45 or J46 in a first-level facility or a hospital, weighted to 5,216,618 patients in the national projection of JKN members. The analysis counted patients served annually and calculated the rate per 100,000 members. The analysis described age, sex, residence, level of care and referral. Measures included claims for lung-function tests and respiratory therapy, admissions, length of stay, return to hospital within 30 days, death in hospital, recorded comorbidity and the verified amount of hospital claims. The analysis compared rates by membership segment, island and province, and compared patients served with asthma diagnosed by a health worker in the 2018 and 2023 surveys.

Findings. The weighted number of patients served rose from 495,271 in 2015 to 1,209,379 in 2024. The rate per 100,000 members was 445.0 in 2018 and 435.2 in 2024. Children under 15 years accounted for 19.4% of patients, women for 53.9%, and patients aged 15 to 44 years for 38.0%. Of the patients, 45.5% appeared only in first-level facilities, and outpatient claims accounted for 88.4% of hospital claims. Weighted admissions rose from 80,187 in 2015 to 252,421 in 2024. The median stay was 3 days, and 3.7% of admissions were followed by another within 30 days. The case fatality in hospital was 1.68% overall and 4.49% at 65 years or more. Among patients, 2.0% had a lung-function test claim and 21.1% had a respiratory-therapy claim. Upper respiratory infection, hypertension and pneumonia were the most frequently recorded other diseases. The verified amount of hospital claims was IDR 6.79 trillion over the ten years. Inpatient claims accounted for 65.6% of the amount, and the highest 10% of patients accounted for 51.9%. The ten-year rate per 1,000 members was 24.9 in the wage-earner segment and 9.9 in the locally subsidised segment. The ten-year rate per 100,000 members was 765 in Maluku and Papua against 1,942 in Bali and Nusa Tenggara. Diagnosed asthma in the community was 1.65% in 2023, about 4.60 million people. Patients served in 2024 were 26% of the community estimate.

Interpretation. JKN serves a growing number of patients with asthma, mostly outside admission, but the claims show few lung-function tests and a rising number of admissions. The claims also show large differences by membership segment and region, and cannot show whether patients receive inhaled controller treatment. JKN serves far fewer patients than the number with asthma diagnosed in the community, and claims and surveys cannot be linked by person, so the difference is not a count of untreated people. The coding of every inpatient claim as an exacerbation, the package names that can be read only from 2017 and the partial record of deaths limit the figures. Records of drugs dispensed, lung-function test results and deaths would show whether care follows the guidelines.

Keywords: asthma; national health insurance; claims data; hospital admission; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_asthma_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (18 scripts in R, with the style files of the render; 22 files in all). |
| `outputs/` | 2 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 44 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `haven`, `jsonlite`, `knitr`, `lubridate`, `patchwork`, `ragg`, `rmapshaper`, `sf`, `svglite`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`.
5. The render reads intermediate files written by the analysis steps (`asthma_jkn_aggregates.rds`, `asthma_riskesdas.rds`, `published_community_metadata.rds`, `published_metadata.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_asthma_EN.qmd`. The header comment of `report_asthma_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/21/ and update the suppression first.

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

<details><summary>Tables in outputs/ (2)</summary>

- `outputs/tables/08_distribusi_seks.csv`
- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (44)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/01_cohort_flow.csv`
- `tables/02_diagnostic_strata.csv`
- `tables/03_prevalensi_terlayani_thn.csv`
- `tables/04_insidensi_terlayani.csv`
- `tables/05_geo_pulau.csv`
- `tables/06_geo_provinsi.csv`
- `tables/07_distribusi_usia.csv`
- `tables/09_spirometri_proxy.csv`
- `tables/10_nebulisasi_proxy.csv`
- `tables/11_admisi_eksaserbasi.csv`
- `tables/12_los_kelompok.csv`
- `tables/13_setting_rj_ri.csv`
- `tables/14_utilisasi_level.csv`
- `tables/15_kepemilikan_igd.csv`
- `tables/16_readmisi_30hr.csv`
- `tables/17_readmisi_overall.csv`
- `tables/18_cfr_usia.csv`
- `tables/19_cfr_tahun.csv`
- `tables/20_cfr_jenis_admisi.csv`
- `tables/21_komorbiditas.csv`
- `tables/22_multimorbiditas.csv`
- `tables/23_top_sdx.csv`
- `tables/24_rujukan_tahun.csv`
- `tables/25_geografi_rujukan.csv`
- `tables/26_biaya_tahun.csv`
- `tables/27_biaya_kategori.csv`
- `tables/28_cbg_top.csv`
- `tables/29_pareto_biaya.csv`
- `tables/30_ekuitas_segmen.csv`
- `tables/31_served_rate_pulau.csv`
- `tables/32_served_rate_provinsi.csv`
- `tables/33_indeks_representasi.csv`
- `tables/34_tabel1_karakteristik.csv`
- `tables/35_prev_komunitas_nasional.csv`
- `tables/36_prev_komunitas_usia.csv`
- `tables/37_prev_komunitas_provinsi.csv`
- `tables/38_prev_komunitas_urban.csv`
- `tables/39_snapshot_2024.csv`
- `tables/A2_coverage.csv`
- `tables/A4_comorbid_denominator.csv`
- `tables/A4_dx_field.csv`
- `tables/A4_fields_year.csv`
- `tables/A4_stable_cohort.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Asthma in Indonesia’s National Health Insurance, 2015-2024* (ARC Working Paper No. 21, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/21/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
