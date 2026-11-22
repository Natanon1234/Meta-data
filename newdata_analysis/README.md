# Whipple outcomes: EUS-CDS versus ERCP

Run from the repository root:

```r
install.packages(c("metafor", "estmeansd"))
Rscript --vanilla newdata_analysis/plot_all_outcomes.R
```

The script reads `newdata.csv`, creates one exploratory forest per labelled outcome, and exports two two-panel abstract figures, converted continuous data, a conversion audit and a pooled model table.

## Analysis

- Each outcome is analysed separately. No model combines different endpoints.
- Binary outcomes use risk ratios from event counts and arm denominators; a 0.5 continuity correction is used only for zero cells.
- Continuous exploratory plots show mean differences in native units. Reported means/SDs are retained; medians/IQRs use the QE conversion in `estmeansd`; Fritzsche's mean 95% bootstrap CI is converted approximately to an SD.
- Summary continuous outcomes use separate Hedges g models so different units can be displayed on one axis. These remain separate endpoint-specific pools.
- Summary diamonds are shown when at least two study contributions can reasonably be compared. Single-study outcomes remain in exploratory forests only. Drainage AE and drainage pancreatitis may contain repeat events, so they are descriptive and not pooled as patient-level risks.
- Models follow the supplied BCG template exactly at the model step: `rma(yi, vi, data=...)` (REML, default normal-based inference; no Hartung-Knapp override). This avoids the extremely wide small-k Hartung-Knapp intervals in the earlier draft, but the normal-based intervals can be optimistic with only two to four studies.
- Broad POPF includes Janet 2023 as requested, although the grade is not stated. A strict grade B/C sensitivity excludes Janet.
- Chen's 1-year resectable-only stent-dysfunction subgroup is shown in the exploratory plot and excluded from the pooled dysfunction estimate.
- Chen operative time and postoperative length of stay use n=73/71; Chen postoperative LOS ERCP SD=9.3. Fritzsche postoperative LOS uses n=42/126. Belfil continuous-outcome Ns were not reported separately; arm Ns 32/78 are assumed. Janet postoperative LOS uses n=28/128 as entered in `newdata.csv`.

## Abstract figures

1. `Summary_Figure_1_Postoperative`: core and additional Whipple adverse outcomes, including drainage-related stent dysfunction in a separately titled subgroup. All RR outcomes in this figure are adverse; left favours EUS-CDS and right favours ERCP (control).
2. `Summary_Figure_2_Procedural`: clinical/technical success and R0 resection in the first panel (left favours ERCP; right favours EUS-CDS), and four continuous perioperative/process outcomes in the second panel.

The BCG-style forest layout, study rows, shading, RR reference values, and pooled diamond proportions are retained. The only added RR direction labels are placed below the two ends of the plotted axis.

## Outputs

- `figures/exploratory/All_Exploratory_Outcomes.pdf`: all outcome-specific forests in one PDF, plus individual PNGs.
- `figures/summary/Summary_Figure_1_Postoperative` and `Summary_Figure_2_Procedural`: PDF, 400-dpi PNG and TIFF.
- `model_summary.csv`: pooled estimates, confidence intervals, p-values and heterogeneity.
- `continuous_analysis_data.csv` and `conversion_audit.csv`: arm-level converted data and conversion decisions.
- `data_quality_and_methods.txt`: key assumptions and limitations.

All effects are unadjusted arm-level comparisons from a small evidence base. Study design, rescue treatment, analysis population, endpoint definitions and follow-up vary. Some continuous SDs and sample sizes are estimated/assumed. Non-significance does not establish equivalence or non-inferiority.
