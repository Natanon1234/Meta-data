# EUS-CDS vs ERCP before pancreaticoduodenectomy

Run from the repository root:

```r
install.packages(c("metafor", "estmeansd"))
Rscript --vanilla newdata_analysis/plot_all_outcomes.R
```

The script reads `newdata.csv` and produces individual outcome forests, two two-panel summary figures, model tables, continuous-data conversion audits and methods notes.

## Analysis

- Each outcome has its own random-effects model; unlike outcomes are not combined.
- Binary outcomes use risk ratios; a 0.5 continuity correction is used only for zero cells.
- Continuous outcomes use mean differences in native units. Median/IQR conversions use the QE method from `estmeansd`; the Fritzsche bootstrap CI-to-SD conversion is approximate.
- Models use `rma(yi, vi, data=...)`: default REML and normal-based inference, without Hartung–Knapp adjustment.
- Summary Figure 1 shows POPF, major and any postoperative complications, mortality, biliary leak, delayed gastric emptying, hemorrhage and intra-abdominal infection/abscess. Figure 2 shows clinical and technical success, R0 resection, operative time and postoperative stay. Every diamond is an outcome-specific estimate.
- The continuous summary uses separate Hedges g models for operative time and postoperative stay. `continuous_sensitivity_excluding_Chen.csv` repeats their MD and Hedges g models without Chen because the RCT reports only 6/73 and 4/71 pancreaticoduodenectomies while Supplementary Table 4 labels the surgery outcomes with n=73/71.
- Broad POPF includes Janet 2023 although its grade was not stated; strict grade B/C sensitivity excludes Janet.
- Chen's full-ITT stent-dysfunction counts are shown descriptively but excluded from the PD-only dysfunction pool. Drainage AE and pancreatitis may include repeat events and are not pooled as patient-level risks.
- Several study-specific denominators are outcome-specific or inferred from published percentages. Their provenance is recorded in each CSV row and in `data_quality_and_methods.txt`.

## Data provenance

`data_change_log.csv` retains the cumulative, source-annotated change history. `original_to_current_data_diff.csv` is an exact comparison of the first committed CSV with the current file, listing every changed field, added row and removed row. `Source_outcome` retains the source endpoint wording alongside the harmonized analysis label.

The original file contained 65 rows; the final extract contains 67 unique study-outcome rows. Two duplicate Fritzsche records were removed: a second copy of the surgical-site-infection counts and a second copy of intraoperative blood loss. Four distinct endpoints were added: Chen technical success; Janet time to surgery without neoadjuvant therapy; Janet time to surgery after neoadjuvant therapy; and Janet gastric fistula.

## Outputs

- `figures/exploratory/All_Exploratory_Outcomes.pdf`: all individual forests; individual PNGs are also saved.
- `figures/summary/Summary_Figure_1_Postoperative` and `Summary_Figure_2_Procedural`: PDF, 400-dpi PNG and TIFF.
- `model_summary.csv`, `outcome_conclusions.csv`, `continuous_sensitivity_excluding_Chen.csv`.
- `continuous_analysis_data.csv`, `conversion_audit.csv`, `data_quality_and_methods.txt`, `data_change_log.csv`, `original_to_current_data_diff.csv`.

All comparisons are crude arm-level estimates across observational studies and one small randomized trial. Definitions, populations, follow-up and treatment pathways differ. Confidence intervals can be optimistic with only two to four studies. Non-significance is not evidence of equivalence or non-inferiority.
