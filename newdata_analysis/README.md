# New-data outcome forests and abstract summaries

## Run

From the repository root:

```r
install.packages(c("metafor", "estmeansd"))
Rscript --vanilla newdata_analysis/plot_all_outcomes.R
```

The script reads the corrected root file `newdata.csv`. It creates one exploratory forest plot per harmonised outcome (single-study outcomes are plotted without a pooled diamond), a multi-page PDF containing all outcome plots, two two-panel abstract summary figures, converted continuous data, model summaries and a conversion audit.

## Data types and conversions

- `counts`: risk ratios are recalculated from event counts and arm denominators. A 0.5 continuity correction is applied only to studies with a zero cell.
- `mean+sd`: reported means and SDs are used as entered.
- `med-iqr`: median, Q1, Q3 and sample size are converted to estimated mean/SD using the Quantile Estimation (QE) method in `estmeansd` (McGrath et al., 2020). The same method is applied to each arm and is seeded deterministically.
- `mean+ci`: the Fritzsche 95% bootstrap CI is converted approximately to SD using the normal 1.96 critical value. The resulting SD is an approximation, not a directly reported SD.

The conversion output is saved to `continuous_analysis_data.csv`; the arm-by-arm audit is `conversion_audit.csv`. Chen's postoperative length-of-stay control SD is 9.3 as supplied. Fritzsche postoperative length of stay uses n=42/126 as confirmed for this extraction. The source extract remains the record of reported values.

## Outcome decisions

- The broad POPF analysis includes Janet 2023 as requested, although the source does not state the grade. The strict grade B/C sensitivity analysis excludes Janet and is saved separately.
- The Chen 2023 stent-dysfunction row is from a 1-year, resectable-only subset (31/25). It is shown in the exploratory plot but excluded from the pooled stent-dysfunction estimate, which uses the other two cohorts.
- Drainage AE and drainage pancreatitis may be event counts rather than numbers of patients with at least one event. These are plotted as study-level event-count ratios per participant, without pooled estimates; they are not mixed with the binary risk-ratio models.
- Fritzsche blood loss and intra-abdominal infection/abscess duplicates were removed. Similar outcome labels and spelling variants were harmonised while retaining the original label in `Source_outcome`.
- Postoperative mortality combines different or incompletely stated follow-up windows. Readmission is 30-day in Fritzsche and 90-day in Belfil. Bile leak and hemorrhage severity definitions differ.

## Abstract summary figures

1. `Summary_Figure_1_Postoperative`: two separate forest panels for core and additional postoperative outcomes. All outcomes are adverse; RR < 1 favours EUS-CDS.
2. `Summary_Figure_2_Procedural`: a success-outcome panel (RR > 1 favours EUS-CDS) and a continuous-outcome panel using Hedges g / SMD (negative values indicate lower values with EUS-CDS). The continuous endpoints are not pooled with each other; each has its own diamond and model.

Each diamond is an outcome-specific REML random-effects estimate with Hartung–Knapp inference. The summary figures do not calculate an overall effect across outcomes. Exact confidence intervals, p-values and heterogeneity statistics are retained in `model_summary.csv`.

## Interpretation

All binary effects are crude observational comparisons. Outcomes may overlap in the same participants; do not add event counts across outcome rows. Follow-up, outcome definitions and analysis populations vary. Continuous estimates rely partly on conversions from medians/IQRs and one CI-to-SD conversion. Two- or three-study pools are imprecise; single-study outcomes are descriptive only. Non-significance does not demonstrate equivalence or non-inferiority.

A cautious conclusion should be based on the final `model_summary.csv`, not on point estimates alone.


### Chen 2023 operative-time denominator clarification

The operative-time outcome uses the sample sizes reported for that outcome in Supplementary Table 4: EUS-CDS n=73 and ERCP n=71. These are retained in the source CSV and included in the pooled mean-difference and standardised mean-difference analyses. The alternative n=6/4 values inferred from surgery counts are not used for this outcome.


All pooled diamonds use `addpoly(..., efac = 0.55, cex = 0.82)`, matching the height and visual weight of the earlier project forest-plot template.
