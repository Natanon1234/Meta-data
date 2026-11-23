# Whipple outcomes: EUS-CDS versus ERCP

Run from the repository root:

```r
install.packages(c("metafor", "estmeansd"))
Rscript --vanilla newdata_analysis/plot_all_outcomes.R
```

The script reads `newdata.csv`, creates one exploratory forest per outcome and two two-panel summary figures. Continuous conversions, model estimates, outcome-by-outcome interpretations and data-quality notes are exported alongside the figures.

## Forest-plot style

The individual exploratory plots reproduce the supplied BCG template: `forest(res, atransf=exp, at=log(c(0.05,0.25,1,4)), xlim=c(-16,6), ilab=..., ilab.lab=..., ilab.xpos=..., cex=0.75, header="Author(s) and Year", mlab="", shade=TRUE)`. Their study-arm data tables and heterogeneity annotations retain the example's layout. The two combined summary figures (graphical abstracts) omit numeric arm-data columns to simplify the display and widen the forest area; they retain study names, coloured study estimates and confidence intervals, one separate pooled diamond per endpoint, and the right-hand estimate/95% CI. Distinct colours identify each endpoint's study rows and its separate pooled diamond in the combined figures. The only additions to the RR axis are the two "Favours ..." labels beneath its left and right endpoints.

## Analysis

- Each endpoint has its own model; unlike outcomes are not pooled together.
- Binary outcomes use risk ratios calculated from event counts and arm denominators. A 0.5 continuity correction is applied only to zero cells.
- Continuous exploratory analyses report mean differences in native units. Reported mean/SD values are retained; medians/IQRs are converted using the QE method in `estmeansd`; Fritzsche's mean 95% bootstrap CI is converted approximately to an SD.
- The graphical-abstract summaries focus on key outcomes. The postoperative figure includes POPF, major complications, any postoperative complication, mortality, biliary leak, delayed gastric emptying, postoperative hemorrhage, and intra-abdominal infection/abscess. The procedural figure includes clinical success, technical success, R0 resection, operative time, and postoperative length of stay. Each endpoint retains its own model and pooled diamond; unlike outcomes are never combined into one estimate. Less central outcomes remain in the full exploratory collection.
- Summary-figure spacing is tuned separately for the upper and lower panels: reduced header whitespace, extra room beneath the final pooled estimate/heterogeneity line, and consistent space for axis and favour labels. The postoperative figure is taller to accommodate the wider set of important endpoints without crowding.
- The continuous summary displays separate Hedges g models for operative time and postoperative length of stay on a common standardised axis. This does not pool the two outcomes with one another.
- Models use the supplied call `rma(yi, vi, data=...)`: default REML and normal-based inference, without a Hartung-Knapp override. These intervals can be optimistic when only two to four studies contribute.
- Broad POPF includes Janet 2023 at the user's request even though its grade was not stated; strict B/C sensitivity excludes Janet.
- Chen's 1-year resectable-only stent-dysfunction subgroup is shown in its exploratory forest but excluded from that pooled estimate.
- Drainage AE and pancreatitis may contain repeat events. They are displayed descriptively and not pooled as patient-level risks.
- Chen operative time and postoperative LOS use n=73/71; Chen postoperative LOS ERCP SD=9.3. Fritzsche postoperative LOS uses n=42/126. Belfil continuous-outcome Ns are not separately reported, so arm Ns 32/78 are assumed. Janet postoperative LOS uses n=28/128 as entered in `newdata.csv`.

## Outputs

- `figures/exploratory/All_Exploratory_Outcomes.pdf`: all outcome-specific forests; individual PNGs are also exported.
- `figures/summary/Summary_Figure_1_Postoperative`: PDF, 400-dpi PNG and TIFF; eight key postoperative outcomes including mortality and important specific complications.
- `figures/summary/Summary_Figure_2_Procedural`: PDF, 400-dpi PNG and TIFF; clinical/technical success, R0 resection, operative time and postoperative length of stay.
- `model_summary.csv`: estimates, confidence intervals, p-values and heterogeneity.
- `outcome_conclusions.csv`: a plain-language conclusion for every variable.
- `continuous_analysis_data.csv` and `conversion_audit.csv`: converted arm values and conversion decisions.
- `data_quality_and_methods.txt`: analysis assumptions and limitations.

All binary estimates are crude observational arm-level comparisons. Study populations, outcome definitions, follow-up and treatment pathways vary. Small study counts and estimated/assumed continuous values limit certainty. Non-significance does not establish equivalence or non-inferiority.
