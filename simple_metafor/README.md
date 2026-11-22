# Simple metafor analysis (two outcome files)

This folder provides a deliberately small alternative to the full analysis pipeline.

## Files

- `major_outcomes.csv`: strict protocol-primary outcomes plus clearly labelled sensitivity analyses.
- `secondary_outcomes.csv`: protocol secondary, broader secondary, and exploratory outcomes in one long-format file.
- `plot_outcomes.R`: reads the two CSVs and creates one multi-page forest-plot PDF for each file.

There are exactly **two outcome data CSVs** in this folder. The R script keeps each clinical outcome as its own analysis; it does not combine different complications into one composite.

## Run

Install `metafor` once, then run from this folder:

```r
install.packages("metafor")
Rscript --vanilla plot_outcomes.R
```

The script writes:

- `figures/major_outcomes_forest.pdf`
- `figures/secondary_outcomes_forest.pdf`

Binary endpoints are recalculated from events and totals as risk ratios (RR). Continuous endpoints are recalculated from mean, SD and n as mean differences (MD). Random-effects models use REML with Hartung-Knapp confidence intervals when at least two independent studies are available. A single-study endpoint is shown without a pooled diamond/model.

## Important interpretation rules

- Strict primary CR-POPF requires confirmed ISGPS/ISGPF grade B/C.
- Strict major morbidity requires Clavien-Dindo grade III or higher.
- Primary postoperative mortality is restricted to the explicit 90-day window. In-hospital mortality is shown only in a separately labelled mixed-follow-up sensitivity analysis.
- Broader POPF, biliary leak/fistula, delayed gastric emptying, bleeding/PPH, chyle leak/ascites and any-complication analyses are explicitly labelled as broadened/mixed-definition sensitivities.
- Stent obstruction and stent migration remain separate outcomes; they are not added because patient-level overlap is unknown.
- Some denominators and continuous means/SDs are derived or converted from the published summaries. See the `notes` and `source_reference` columns before treating any estimate as final.
- Only the PD surgical population is used here. Indirect whole-RCT cohorts, unmatched sensitivity rows duplicating the same study, and arms below the protocol minimum of five participants are not added to these main analysis files.
