# EUS-CDS vs ERCP before PD — full-text-verified review

The original 16-column extraction structure is retained. The curated CSV contains the study–outcome rows used in the analyses, with source wording, analysis-set tags, verification status, source locations and notes retained. Outcomes are pooled by clinical generalization where appropriate; strict and exploratory definitions are kept separate.

## Files
- \`newdata_corrected.csv\` — curated 73-row extraction, retaining the original 16-column layout.
- \`meta_analysis_corrections.csv\` — row-level corrections linked to original Excel rows and ES numbers.
- \`model_summary.csv\` — pooled binary models, component outcomes and ITT sensitivity analyses.
- \`continuous_summary.csv\` — continuous-outcome estimates and conversion notes.
- \`outcome_conclusions.csv\` — endpoint interpretation and pooling notes.
- \`abstract_revised_underlined.md\` — revised abstract; changed text is underlined.
- \`data_quality_and_methods.txt\` — source, denominator and analysis decisions.
- \`plot_all_outcomes_corrected.R\` — R/metafor script for reproducible model summaries and forest plots.

## Cohorts and analysis populations
Primary postoperative data use Janet Table 7 per-protocol/actual-treatment groups (all-LAMS 44; all-stent 112), Belfil Table 3 full as-treated cohort (EUS-CD 32; ERCP 78), and Fritzsche's propensity-matched cohort (42;126). This sums to 434 study-arm observations (118 EUS-CDS;316 ERCP). It is not a confirmed unique-patient count because possible overlap between the French cohorts cannot be excluded.

Janet Table 6 first-intent ITT data are retained as sensitivity analyses. Chen randomized 73 vs71 participants, but only 6 vs4 underwent PD; it is excluded from postoperative PD totals. Chen's drainage outcomes contribute to the drainage-success models, while its PD operative time and postoperative stay are sensitivity-only.

## Pooling decisions
- Strict CR-POPF uses grade B/C data from Belfil and Fritzsche (2 studies). Janet's fistula grade was not reported.
- A separate exploratory three-study pancreatic-fistula analysis includes Janet's ungraded events; it must not be described as strict CR-POPF.
- Major and minor morbidity are separate grade-based outcomes; any postoperative morbidity is generalized across studies.
- Biliary leak/fistula, postoperative haemorrhage/bleeding, delayed gastric emptying, intra-abdominal abscess/collection, chyle leak/ascites and digestive/gastric fistula are generalized outcomes. Source-specific wording and grades remain in the extraction.
- Fritzsche surgical-site infection (SSI) is not pooled with intra-abdominal abscess/collection.
- Stent obstruction and migration are reported separately. The combined stent-dysfunction estimate sums the two components and assumes no patient overlap; interpret cautiously.
- Readmission windows and mortality follow-up windows differ across studies. The pooled estimates are descriptive generalized comparisons, not equivalent fixed-time risks.
- Continuous medians/IQRs are converted approximately to means/SDs. Continuous pooled results are exploratory.

## Key estimates
- Strict CR-POPF: RR 0.85 (95% CI 0.50–1.44), 2 studies.
- Broad reported pancreatic fistula: RR 0.87 (0.59–1.28), 3 studies; exploratory, not CR-POPF.
- Major morbidity: RR 0.93 (0.40–2.15), 2 studies.
- Any postoperative morbidity: RR 0.93 (0.82–1.05), 3 studies.
- Reported postoperative mortality: RR 1.77 (0.67–4.67), 3 studies; follow-up windows differ.
- Intra-abdominal abscess/collection: RR 0.65 (0.39–1.07), 2 studies.
- Stent-dysfunction composite: RR 0.17 (0.03–0.87), 2 studies; constructed from obstruction plus migration with no overlap assumed.
- Drainage technical success: RR 1.14 (1.07–1.22), 3 studies; denominator/attempt definitions differ.
- Drainage clinical success: RR 1.08 (0.94–1.23), 3 studies; definitions differ.

## Reproducibility
The Excel \`Stats formulas\` sheet calculates the reported pooled estimates from linked extraction rows. The R script uses inverse-variance log risk ratios and DerSimonian–Laird random effects (metafor), with zero-cell correction where required. The script has been prepared but was not run here because Rscript is unavailable. The supplied PNG forest plots were generated from the workbook's recalculated estimates.
