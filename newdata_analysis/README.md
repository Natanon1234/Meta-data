# Whipple outcomes: EUS-CDS versus ERCP

Run from the repository root:

```r
install.packages(c("metafor", "estmeansd"))
Rscript --vanilla newdata_analysis/plot_all_outcomes.R
```

The script reads `newdata.csv`, creates one exploratory forest per labelled outcome, and exports two two-panel abstract figures. It also writes the continuous-data conversion audit, pooled model table and concise methods/data-quality notes.

## Analysis

- Every outcome is modelled separately; unlike outcomes are never combined.
- Binary endpoints use risk ratios calculated from events and arm denominators. A 0.5 correction is used only when a study has a zero cell.
- Continuous endpoints use mean differences in the exploratory plots. Reported means/SDs are retained; median/IQR data are converted with the QE method in `estmeansd`; Fritzsche's mean 95% bootstrap CI is converted approximately to an SD.
- Summary panels show a separate pooled diamond only where at least two study contributions are sufficiently comparable. Continuous summary outcomes use separate Hedges g models so different units can share a panel; each row remains its own outcome-specific model.
- Models deliberately follow the supplied BCG template: `rma(yi, vi, data=...)`, without a Hartung–Knapp override. This is REML with the default normal-based inference. With few studies, this can be optimistic; treat the results as exploratory and report the small evidence base.
- Broad POPF includes Janet 2023 as requested, although grade is not stated. The strict grade B/C sensitivity excludes Janet.
- Chen's 1-year resectable-only stent-dysfunction subgroup is displayed separately and excluded from the pooled dysfunction estimate. Drainage AE and pancreatitis may count repeat events, so they are shown descriptively and not pooled as patient-level risks.
- Chen operative time and postoperative LOS retain n=73/71; Chen postoperative LOS ERCP SD is 9.3. Fritzsche postoperative LOS retains n=42/126. Janet postoperative LOS uses n=28/128 as entered in `newdata.csv`.

## Outputs

- `figures/exploratory/All_Exploratory_Outcomes.pdf`: all outcome-specific plots in one PDF, plus individual PNGs.
- `figures/summary/Summary_Figure_1_Postoperative`: core and additional post-Whipple outcomes.
- `figures/summary/Summary_Figure_2_Procedural`: endoscopic/surgical success and stent outcomes, plus continuous perioperative outcomes.
- `model_summary.csv`: pooled estimates, confidence intervals, p-values and heterogeneity.
- `continuous_analysis_data.csv` and `conversion_audit.csv`: converted arm data and the conversion method for each arm.
- `data_quality_and_methods.txt`: key decisions and caveats.

All binary comparisons are crude. Definitions, follow-up and analysis populations vary across cohorts; non-significance is not evidence of equivalence or non-inferiority. Single-study outcomes remain exploratory and do not receive pooled diamonds.
