# Simple two-file metafor analysis

This folder is the simplified, source-level analysis route for the EUS-CDS versus ERCP review. It contains exactly two outcome data CSV files plus one base-R plotting script.

## Run

From the repository root:

\`\`\`r
install.packages("metafor")
Rscript --vanilla simple_metafor/plot_outcomes.R
\`\`\`

The workflow is also run automatically by GitHub Actions. The successful final R rendering is linked from the repository's Actions tab.

## Figures

The plotting script creates three large, publication-style figures in simple_metafor/figures/:

1. **Figure 1 — Key binary outcomes:** one long, grouped forest plot containing nine separate outcome blocks: strict CR-POPF grade B/C, major morbidity (Clavien–Dindo III+), all-reported postoperative mortality (mixed-follow-up sensitivity), any postoperative complication, biliary leak/fistula, delayed gastric emptying, bleeding/PPH, reoperation/revision, and R0 resection.
2. **Supplementary Figure S1 — Additional binary outcomes:** one long, grouped RR forest for broad all-grade POPF, chyle leak/ascites, intra-abdominal collection/abscess, stent obstruction, stent migration, preoperative cholangitis/infection, and post-drainage pancreatitis.
3. **Supplementary Figure S2 — Continuous outcomes:** four separate native-unit mean-difference panels for operative time (minutes), blood loss (mL), hospital length of stay (days), and time from drainage to surgery (days).

Each figure is exported as vector PDF, high-resolution PNG, and LZW-compressed TIFF.

## New abstract / short-presentation figure

The script now also creates **Figure_Abstract_Key_results** as a concise, four-outcome version of the main forest plot:

- Clinically relevant POPF (grade B/C).
- Major morbidity (Clavien–Dindo III+).
- All-cause postoperative mortality (mixed follow-up).
- Any postoperative complication.

This version removes event/no-event tables, heterogeneity statistics, cohort dataset labels, and long pooling caveats from the figure. It keeps the study name, individual RR and 95% CI, one small outcome-coloured pooled diamond per endpoint, and the pooled p-value/significance notation. The full methods, heterogeneity values, datasets, and outcome caveats remain in the sidecar model-summary text file.


The abstract figure prints pooled lower confidence limits below 0.005 as "<0.005" rather than rounding them to 0.00. Confidence limits extending beyond the plotted RR axis are shown numerically in the right-hand column, with a note in the figure footer.

The four colours use a restrained, high-contrast palette. Study estimates are shown in a consistent dark neutral colour; outcome colours are reserved for the left-hand labels and pooled diamonds. The diamond size is reduced for presentation readability.

Output: Figure_Abstract_Key_results.pdf/.png/.tiff.

## How to read Figure 1 and Supplementary Figure S1

Each coloured block is a **separate endpoint-specific meta-analysis**. The colour identifies the endpoint's left-side section marker, study estimates and pooled diamond. Each block gives its own pooled estimate, 95% confidence interval, treatment-effect p-value, Q, degrees of freedom, heterogeneity p-value, I-squared and tau-squared.

The shared log-RR axis is only a display convenience. **There is no overall pooled effect across the different outcomes.** Different rows are not a single composite endpoint, and outcomes may overlap within the same patients. Counts must not be added across blocks.

The binary analysis follows the standard metafor sequence:

\`\`\`r
dat <- escalc(measure = "RR",
              ai = events_eus, bi = no_eus,
              ci = events_ercp, di = no_ercp,
              data = dat)
res <- rma(yi, vi, data = dat, method = "REML", test = "knha")
forest(yi_all, vi = vi_all, ...)
addpoly(res, ...)
\`\`\`

Each outcome is fitted separately using REML random-effects estimation and Hartung–Knapp inference. Double-zero and double-all-event comparisons are omitted from informative binary RR synthesis; zero cells in single-zero-arm tables use a 0.5 continuity correction.

## Significance stars

Stars refer only to the two-sided **pooled treatment-effect p-value** for that outcome:

- * p < 0.05
- ** p < 0.01
- *** p < 0.001
- ns p >= 0.05

The heterogeneity Q-test p-value is shown separately and never determines the star. The final model-summary text files record exact effect estimates, confidence intervals, effect p-values, Q, df, p(Q), I-squared, tau-squared, cohort datasets and pooling caveats.

In the final rendered data, all nine key binary outcomes are ns; the supplementary intra-abdominal collection/abscess analysis has a nominal * (RR 0.65, 95% CI 0.53–0.78, p=0.022). This p-value is unadjusted for multiple outcome testing. The result is a secondary, broad collection/abscess definition from two observational cohorts and should not be over-interpreted as confirmatory evidence.

## Direction of effect

For adverse events, RR < 1 is to the left of the null and favours EUS-CDS; RR > 1 favours ERCP. R0 resection is a success outcome, so its direction is reversed: RR > 1 favours EUS-CDS.

For the continuous panels, negative mean differences (EUS-CDS minus ERCP) favour EUS-CDS for lower-is-better endpoints; positive differences favour ERCP.

## Academic interpretation and limitations

- **Observational, crude contrasts:** risk ratios are recalculated from extracted 2×2 counts. These are crude associations, not adjusted causal effects. The contributing cohorts are not identical analysis populations: Fritzsche is propensity-score matched, Janet is per-protocol/as-treated, and Belfil is an unmatched as-treated cohort. The cohort/dataset for every contributing record is captured in the model-summary sidecars.
- **Small evidence base:** the key binary endpoints have only two or three independent cohorts. The confidence intervals are therefore wide, and prediction intervals are not presented. A non-significant p-value is not evidence of equivalence.
- **Mixed-follow-up mortality:** the all-cause postoperative mortality sensitivity block deliberately combines Fritzsche's in-hospital mortality with Janet's and Belfil's 90-day mortality. It is not a uniform 30-day or 90-day mortality estimate.
- **Clinical-definition differences:** some secondary pools intentionally broaden labels across related source definitions. The exact differences in grade, severity, follow-up, and ascertainment are retained in the CSV pooling_caveat field and the model-summary sidecars.
- **R0 denominators:** denominators for R0 resection are derived from source percentages/non-missing cases and should be verified against source tables before publication.
- **Continuous-data conversions:** some continuous means/SDs are estimated or converted from median/IQR or CI reports; some outcome-specific sample sizes are assumed or derived. See each source record's notes.
- **Marked continuous heterogeneity:** the operative-time, blood-loss and length-of-stay models have high I-squared and very wide Hartung–Knapp intervals. Their pooled mean differences should be considered exploratory and interpreted cautiously.
- **Overlapping outcomes:** complications can occur in the same patients; the separate outcome blocks are not additive.
- **Stent events:** obstruction and migration are kept separate because the same patient may experience both. They must not be summed into an assumed dysfunction composite.

## Input files

- major_outcomes.csv: primary outcomes and clearly labelled sensitivity outcomes.
- secondary_outcomes.csv: secondary postoperative, intraoperative and exploratory preoperative outcomes.

Each row is one study contribution to one endpoint. Do not add matched and unmatched sensitivity cohorts from the same study as if they were independent observations.
