# Simple two-file metafor analysis

This is the simplified analysis route for the EUS-CDS versus ERCP review.

## Files

- `major_outcomes.csv` — primary postoperative outcomes and clearly labelled sensitivity analyses.
- `secondary_outcomes.csv` — secondary surgical, perioperative and exploratory outcomes.
- `plot_outcomes.R` — one small `metafor` script that reads both CSV files and makes forest plots.

These are the only two outcome-data CSVs in this folder. Data are long format: one row per independent study contribution to one outcome. Do not add matched and unmatched cohorts from the same study to the same model.

## Run

Install `metafor` once, then run this script from the folder:

```r
install.packages("metafor")
Rscript --vanilla plot_outcomes.R
```

The script creates:

- `figures/major_outcomes_forest.pdf` and `figures/secondary_outcomes_forest.pdf` (one outcome per page);
- a PNG for each outcome page in the same `figures/` folder.

Binary outcomes are recalculated from event counts and totals as risk ratios (RR). Continuous outcomes are recalculated from mean, SD and n as mean differences (MD). Random-effects models use REML with Hartung-Knapp confidence intervals when at least two independent studies are available. Single-study outcomes are plotted individually without a pooled estimate.

## Pooling choices and caveats

### Major outcomes

- **Strict CR-POPF:** confirmed ISGPS/ISGPF grade B/C only.
- **Major morbidity:** Clavien-Dindo grade III or higher.
- **Broad POPF sensitivity:** all reported pancreatic fistula grades. One cohort does not state the grade, so this is not the strict CR-POPF endpoint.
- **All-cause postoperative mortality:** all extractable postoperative deaths are pooled in one analysis, regardless of reported window. Fritzsche reports in-hospital mortality; Janet and Belfil report 90-day mortality. The estimate is therefore a **mixed-follow-up all-mortality sensitivity analysis**, not a standardized 30- or 90-day mortality estimate.

### Secondary outcomes

The definitions are broadened where clinically reasonable and the pooling differences are recorded in the `pooling_caveat` column, repeated on the forest plots:

- biliary leak/fistula;
- delayed gastric emptying;
- postoperative bleeding/PPH;
- chyle leak/chylous ascites;
- any postoperative complication;
- intra-abdominal infection/abscess/collection;
- reoperation/revision surgery.

Continuous outcomes retain common units: operative time (minutes), blood loss (mL), and length of stay (days). Means/SDs are converted or estimated from published medians/IQRs or confidence intervals where necessary.

Stent obstruction and migration remain separate because the same patient may experience both; adding them could double-count events. They should not be merged unless a source reports a patient-level de-duplicated stent-dysfunction composite.

## Data quality

The CSV columns `follow_up`, `pooling_caveat` and `notes` document follow-up differences, definition differences, conversions, and assumptions. Review these before interpreting or publishing any pooled estimate. Indirect whole-randomized-cohort evidence and duplicate sensitivity cohorts are not included in these two analysis files.
