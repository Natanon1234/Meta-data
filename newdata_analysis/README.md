# Whipple outcomes: EUS-CDS versus ERCP

Run from the repository root:

```r
install.packages(c("metafor", "estmeansd"))
Rscript --vanilla newdata_analysis/plot_all_outcomes.R
```

The script reads `newdata.csv` and creates one exploratory forest plot per endpoint plus two two-panel summary figures. It exports model estimates, outcome-level conclusions, continuous-data conversions, and a methods/caveats file.

## Plot layout

Exploratory forests follow the supplied BCG template. `metafor::forest()` places the study-label and `ilab.lab` headers using its native `header`, `top`, and `ilab.lab` arguments. Arm-group labels retain the BCG row coordinate (`k + 2.8`). The summary figures omit numeric arm-data columns but preserve study labels, outcome-specific colours, individual pooled diamonds, confidence intervals, and the right-hand estimate column.

## Analysis

- Each endpoint is modelled separately. Different clinical outcomes are never combined into one pooled estimate.
- Binary endpoints use risk ratios from event counts and denominators, with a 0.5 continuity correction only for zero cells. The model call is `rma(yi, vi, data=...)` (default REML and normal-based inference; no Hartung–Knapp adjustment).
- Continuous endpoints are analysed as mean differences in native units. Reported mean/SD values are retained; medians/IQRs use the QE conversion in `estmeansd`; the Fritzsche mean and 95% bootstrap CI are converted approximately to an SD. The continuous summary displays separate Hedges g models for operative time and postoperative length of stay on a common axis.
- The postoperative summary shows POPF, major complications, any postoperative complication, mortality, biliary leak, delayed gastric emptying, postoperative hemorrhage, and intra-abdominal infection/abscess. The procedural summary shows clinical success, technical success, R0 resection, operative time, and postoperative length of stay. Less central endpoints remain in the exploratory collection.
- Broad POPF includes Janet 2023 although its grade was not stated; the strict grade B/C sensitivity analysis excludes Janet.
- Chen operative time and postoperative LOS retain the Supplementary Table 4 headings n=73/71, although the main trial reports PD in only 6/73 vs 4/71. These values are therefore not clearly surgery-only; interpret cautiously. The supplied postoperative-LOS ERCP SD of 9.3 is retained.
- Chen 1-year stent dysfunction is corrected to the full ITT count (7/73 vs 7/71). Because the trial includes patients who did not undergo PD, it is shown separately and excluded from the PD-only pooled dysfunction estimate.
- Fritzsche postoperative LOS uses outcome-specific n=40/121; time to surgery without neoadjuvant therapy uses n=32/70; R0 denominators 38/118 are inferred from the reported percentages. Surgical site infection is kept separate from intra-abdominal infection/abscess.
- Janet clinical success uses n=28/114 and technical success n=28/127 (denominators implied by reported percentages). Postoperative LOS uses n=28/128, mortality n=27/128, and delayed gastric emptying n=27/127. Time to start neoadjuvant treatment (n=5/31), surgery without neoadjuvant treatment (n=23/97), and surgery after neoadjuvant treatment (n=5/31) are distinct intervals. Biliary and gastric fistulas are recorded separately.
- Belfil continuous-outcome denominators are not separately reported; arm Ns 32/78 are assumed.
- Drainage AE and drainage pancreatitis may include repeat events; they are descriptive only and are not pooled as patient-level risks.

All binary estimates are crude arm-level comparisons. Study populations, definitions, follow-up, and treatment pathways differ. A confidence interval crossing the null does not demonstrate equivalence or non-inferiority.

## Outputs

- `figures/exploratory/All_Exploratory_Outcomes.pdf` and individual exploratory PNGs.
- `figures/summary/Summary_Figure_1_Postoperative`: PDF, 400-dpi PNG, and TIFF.
- `figures/summary/Summary_Figure_2_Procedural`: PDF, 400-dpi PNG, and TIFF.
- `model_summary.csv`, `outcome_conclusions.csv`, `continuous_analysis_data.csv`, `conversion_audit.csv`, and `data_quality_and_methods.txt`.
- `data_change_log.csv`: cumulative row-level record of changes to the original extracted CSV, including old/new values and source rationale.
