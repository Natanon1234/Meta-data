# Simple two-file metafor analysis

This is the minimal, source-level analysis route for the EUS-CDS versus ERCP review.

## Inputs

- \`major_outcomes.csv\` — main postoperative outcomes plus the broad POPF sensitivity.
- \`secondary_outcomes.csv\` — harmonised secondary surgical, perioperative and exploratory outcomes.
- \`plot_outcomes.R\` — base-R \`metafor\` code that creates exactly two composite figures.

## Run locally

From the repository root:

\`\`\`r
install.packages("metafor")
Rscript --vanilla simple_metafor/plot_outcomes.R
\`\`\`

Or in RStudio, set the working directory to the repository root and run the script.

## Plotting method

The script deliberately follows the supplied BCG example rather than using ggplot:

1. \`escalc(measure = "RR", ...)\` calculates log risk ratios and sampling variances from the event/no-event counts.
2. \`rma(yi, vi, data = dat, method = "REML", test = "knha")\` fits a random-effects model.
3. \`forest()\` draws study estimates, 95% CIs, treatment event/no-event columns, and the pooled diamond.
4. \`text()\` annotates Q, df, p, I-squared and tau-squared.
5. Direction labels (Favours EUS-CDS / Favours ERCP) appear directly below each effect axis.

Continuous outcomes are treated in the same style using \`escalc(measure = "MD")\`.

## Outputs: exactly two combined figures

The script generates these figures in \`simple_metafor/figures/\`:

- \`Figure_1_Main_outcomes.pdf/.png/.tiff\` — four panels: strict CR-POPF, major morbidity, all-reported postoperative mortality, and broad POPF sensitivity.
- \`Figure_2_Secondary_outcomes.pdf/.png/.tiff\` — one panel for each harmonised secondary outcome, arranged in two columns.

PDFs are vector graphics. Main PNG/TIFF outputs are high resolution; the tall secondary PDF is the preferred scalable publication/supplement file.

## Pooling and interpretation notes

- **Mortality is one outcome only:** all available postoperative mortality records are pooled together once, irrespective of whether the source reported in-hospital or 90-day mortality. Fritzsche reports in-hospital death; Janet and Belfil report 90-day death. This is explicitly a mixed-follow-up analysis, not a uniform 30-/90-day endpoint.
- **Strict CR-POPF** remains grade B/C only. The broader POPF sensitivity includes the Janet record where the grade was not stated.
- **Major morbidity** remains Clavien-Dindo grade III or higher. Belfil's primary numerator adds grade V deaths to its grade III-IV events; the extracted grade III-IV-only sensitivity remains available in the source data.
- Secondary pools broaden synonymous or closely related terms (for example biliary leak/fistula; bleeding/PPH; chyle leak/chylous ascites). The exact definition differences are described per outcome in the \`pooling_caveat\` column and printed under the relevant forest panel.
- Any postoperative complication combines Clavien-Dindo I-V complication counts but follow-up differs between cohorts (up to 30 versus 90 days).
- Stent obstruction and migration remain separate because the same patient may experience both; adding them could double-count people.
- Continuous summaries are converted to means/SDs when reported as medians/IQRs or mean/CI. Some outcome-specific denominators are assumed or derived; see \`notes\`.
- Each study contributes at most once to an outcome. Matched and unmatched sensitivity cohorts from the same study are not entered together.

The GitHub Actions workflow \`.github/workflows/simple-metafor-figures.yml\` runs this script under R 4.5.2 and uploads the resulting publication figures as an artifact.
