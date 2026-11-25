# EUS-CDS versus ERCP before PD — full-text verified update

This review update replaces the earlier provisional correction set. Janet (2023) and Belfil (2026) full texts were checked against the original tables and flow diagrams; Chen (2023) full text and supplementary tables were supplied in the conversation; Fritzsche (2025) full text was also checked.

## Files
- `newdata_corrected.csv` — corrected extraction with source locations, analysis-set flags and verification status.
- `meta_analysis_corrections.csv` — row-by-row corrections linked to original Excel rows/ES numbers.
- `model_summary.csv` — primary full-text-verified pooled outcomes only.
- `model_summary_ITT_sensitivity.csv` — Janet Table 6 ITT sensitivity for broad fistula and any morbidity.
- `outcome_conclusions.csv` — concise outcome interpretations.
- `abstract_revised_underlined.md` — minimally revised abstract with changes underlined.
- `data_quality_and_methods.txt` — source, denominator and pooling decisions.
- `plot_all_outcomes_corrected.R` — R script to regenerate five primary models, two Janet ITT sensitivity models and forest plots.

## Analysis population
Primary postoperative comparisons use Janet Table 7 PP (all-LAMS 44; all-stent 112), Belfil Table 3 full as-treated cohort (32;78), and Fritzsche propensity-matched cohort (42;126). This sums to 434 study-arm observations (118 EUS-CDS;316 ERCP). Possible patient overlap between Janet and Belfil cannot be excluded; 434 is not a confirmed unique-patient count.

Chen randomized 73 vs71 participants, but only 6 vs4 underwent PD. Chen is not included in postoperative PD outcomes. Its drainage and one-year stent outcomes remain descriptive and are not pooled with cohort drainage endpoints.

## Primary pooled results
- Strict grade B/C CR-POPF: RR0.85 (95% CI0.50–1.44), 2 studies.
- Exploratory broad reported fistula including ungraded Janet events: RR0.87 (0.59–1.28), 3 studies; not CR-POPF.
- Major morbidity: RR0.93 (0.40–2.15), 2 studies.
- Any postoperative morbidity: RR0.93 (0.82–1.05), 3 studies.
- R0 resection: RR1.02 (0.89–1.17), 2 studies.

Postoperative mortality was not pooled because time windows differ. Technical/clinical drainage success was not pooled because definitions and analysis denominators/populations differ. Stent obstruction and migration remain separate. Infection/collection and other secondary surgical outcomes were not pooled because definitions, grades or summary formats differ.

## Reproducibility
The Excel `Stats formulas` sheet links calculations to the corrected extraction. It shows the pooled endpoints and labels non-comparable outcomes as not pooled. The R script uses `metafor` and DerSimonian–Laird random effects. R was not available in the current environment, so forest plots have not been regenerated.