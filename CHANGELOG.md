# Changelog

## 1.3.2 (6 December 2026)

- The scenario that divides every amount by five is labelled "Five-year term for every agreement" and reported as a sensitivity analysis; the separate comparison table for that scenario is removed. Codebook descriptions and the workbook notes follow.
- `data/paper_numbers.csv`: the phrase for P22 follows the final article wording. No number changes.

## 1.3.1 (4 December 2026)

- `data/paper_numbers.csv`: the article phrases for P22, P42, P62, P63 and P66 follow the authors' final wording. No number changes.
- `CITATION.cff`: `cff-version` restored to 1.2.0 (the file format version), which release 1.3.0 had changed by mistake.

## 1.3.0 (4 December 2026)

- The article takes Dr Swahn's title, "Protecting global health security under US bilateral health agreements"; the README, citation file and workbooks follow it.
- Figure 1: debt distress returns to the graduated red scale, and high epidemic hazard is a thick teal border with a white halo so that it stands out against the red fills. The vertical axis is labelled "Preparedness score" (the legend defines it as the SPAR 2025 score), the reference line "Preparedness average (63)" and the shaded area "Pledge share ≥10%, below-average preparedness". An asterisk marks the four countries with Ebola cases in 2026: DR Congo and Uganda (WHO emergency declaration, 17 May 2026) and Kenya and Nigeria (imported cases).
- eFigure 2 (Global Health Security Index and Africa Health Security Index) now shows the same epidemic hazard border, asterisks and bold names for the ten countries, and is taller so that labels do not overlap.
- `results/tables/Figure1_data.csv`: the column `pheic_2026` is renamed `ebola_cases_2026` and now flags all four countries.
- `data/paper_numbers.csv` follows the revised wording (P22, P62). No estimate or number in the article changes.

## 1.2.0 (3 December 2026)

- Figure 1: debt distress is now a graduated blue scale (low to in debt distress) and high epidemic hazard a red border, so that hazard stands out; the shaded area has a short bold label and the SPAR average label is bold; an asterisk marks the Democratic Republic of the Congo and Uganda, named in WHO's Ebola emergency declaration of 17 May 2026. eFigure 2 uses the same colours and shading.
- The INFORM extract adds the vulnerability and lack of coping capacity dimensions (`inform_vulnerability`, `inform_lack_coping`); eTable 13 lists all three dimensions and the overall score for the 34 countries. The classification still uses the epidemic-specific hazard and exposure score only.
- No estimate or number in the article changes.

## 1.1.0 (3 December 2026)

Accompanies the revised article ("BMJ_Analysis_manuscript Swahn edits Dec 3_MM").

- Adds epidemic hazard from the INFORM Epidemic Risk Index 2020, version 0.4.1 (European Commission Joint Research Centre). `1_build_dataset.R` reads the workbook from `data/raw/inform/`, keeps the hazard-and-exposure dimension and its four components, and flags countries in the highest global quartile (6.2 or more across 191 countries; 7.65 or more for zoonoses across the 147 countries scored).
- Figure 1 outlines the signatories with high epidemic hazard. Seven of the ten countries with large commitments and below-average preparedness are outlined; six are in the highest quartile for zoonoses.
- Figure 1 is redrawn for clarity: the debt distress rating is a graduated scale from low to in debt distress, countries not rated are grey triangles, high epidemic hazard is a coloured border, markers have a minimum size so that small programmes stay legible, ticks read as percentages and the SPAR average line is heavier. Footnote symbols and the currency arrows are removed; the article text carries those facts. eFigure 2 uses the same encoding.
- The overall INFORM epidemic risk score is reported for reference in eTable 13 and `results.json` but is not used to classify countries, because its lack-of-coping-capacity dimension includes the SPAR average.
- New eTable 13 (`results/tables/eTable_inform_epidemic_hazard.csv`) lists the INFORM scores for the 34 countries.
- `data/paper_numbers.csv` adds six computed numbers and one published figure (Koua et al 2023) and drops the Figure 1 legend entry for the currency arrows, which the figure no longer shows; the run now checks 62 computed numbers. Phrases follow the revised wording and reference numbers.
- The codebook, sources register and raw-file list include the INFORM variables and file.
- No earlier estimate changes: every key in `results/results.json` from v1.0.0 has the same value.

## 1.0.0 (24 November 2026)

First public release, accompanying the article submitted to The BMJ (Analysis): "Fixed spending targets and outbreak preparedness in US bilateral health agreements".

- One script (`run_all.R`) reproduces every estimate, table and figure from the analysis-ready data in `data/analysis/`; `--rebuild-data` first rebuilds that data from the original downloads.
- `data/paper_numbers.csv` lists each number in the article with the result it comes from; the run checks all 57 computed numbers.
- Figure 1 marks Kenya and Nigeria, which reported imported Ebola cases in October 2026.
- Results are identical to the authors' internal version 5.0.0 (23 November 2026).
