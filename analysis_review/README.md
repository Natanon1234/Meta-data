# EUS-CDS versus ERCP before PD — full-text verified update

This review update replaces the earlier provisional correction set. It uses the full texts supplied for Janet (2023) and Belfil (2026), Chen's full text and supplementary tables supplied in the conversation, and the accessible Fritzsche (2025) full text.

## Files

- `newdata_corrected.csv` — 88-row corrected extraction with outcome labels, analysis-set flags, source locations, verification status and DOI URLs.
- `meta_analysis_corrections.csv` — 51-entry correction log linked to the original Excel row/ES numbers where applicable.
- `model_summary.csv` — primary full-text-verified DerSimonian–Laird estimates.
- `model_summary_ITT_sensitivity.csv` — Janet Table 6 ITT sensitivity estimates.
- `outcome_conclusions.csv` — concise outcome interpretations.
- `abstract_revised_underlined.md` — minimal-change abstract with revised text underlined.
- `data_quality_and_methods.txt` — study population, endpoint and methods notes.
- `plot_all_outcomes_corrected.R` — R script to regenerate primary models, Janet ITT sensitivity models and forest plots.

## Analysis population

Primary postoperative comparisons use actual treatment received: Janet Table 7 PP (all-LAMS 44; all-stent 112), Belfil Table 3 full as-treated cohort (32; 78), and Fritzsche propensity-matched cohort (42; 126). This sums to 434 study-arm observations (118 EUS-CDS; 316 ERCP). Possible patient overlap between Janet and Belfil cannot be excluded because both include a Clermont-Ferrand centre and overlapping recruitment years; 434 should not be claimed as a confirmed unique-patient count.

Chen randomized 73 versus 71, but only 6 versus 4 underwent PD. Chen is not included in postoperative PD outcomes; its drainage outcomes are analysed separately. Supplementary Table 4 surgical continuous outcomes are retained as very small-N sensitivity data with PD n=6/4 inferred.

## Key corrections

- Strict CR-POPF is a two-study grade B/C analysis; Janet's pancreatic fistula is ungraded.
- Broad fistula is shown separately as an exploratory three-study analysis.
- Janet Table 7 actual-treatment outcomes are primary; Table 6 first-intent outcomes are sensitivity only.
- Belfil Table 3 postoperative outcomes use the full as-treated cohort (32/78), not the PSM subset (24/44). The matched outcome counts are not tabulated there.
- Belfil R0 denominators (31/74) and procedural technical-success denominators (34/89) are inferred from reported percentages.
- Janet Table 7 EUS mortality n=43 is inferred from 4 (9.3%); the group header says44 and the narrative says9.9%. This remains flagged.
- Janet Table 4 endoscopic complication percentage 40.0% is inconsistent with 39/128; the count/arm denominator gives 30.5%, matching the abstract/results.
- Stent obstruction and migration are separate source outcomes and are not combined into a patient-level dysfunction estimate.

## Main pooled results

- CR-POPF B/C: RR0.85 (95% CI0.50–1.44), I²0%, 2 studies.
- Broad reported fistula (exploratory): RR0.87 (0.59–1.28), I²0%, 3 studies.
- Major morbidity: RR0.93 (0.40–2.15), I²70.2%, 2 studies.
- Any postoperative morbidity: RR0.93 (0.82–1.05), I²39.1%, 3 studies.
- Reported postoperative mortality: RR1.77 (0.67–4.67), I²0%, 3 studies; follow-up windows differ.
- R0 resection: RR1.02 (0.89–1.17), I²0%, 2 studies.
- Drainage technical success: RR1.16 (1.09–1.23), I²0%, 3 studies.
- Drainage clinical success: RR1.08 (0.94–1.23), I²63.2%, 3 studies.

## Reproducibility

The Excel `Stats formulas` sheet links the study-level input counts directly to `Corrected extraction` and calculates log-RR, variance, fixed-effect weights, Q, DL tau-squared, random-effects weights, pooled RR and 95% CI. A separate ITT sensitivity block is also included.

The R script is prepared to regenerate the tables and forest plots with `metafor` using DL random effects. It has not been run in this environment because `Rscript` is unavailable; existing figures are therefore not represented as updated.