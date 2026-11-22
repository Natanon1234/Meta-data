# Simple two-file metafor analysis

This minimal route uses the two outcome CSVs and a base-R metafor script.

## Run

From the repository root:

\`\`\`r
install.packages("metafor")
Rscript --vanilla simple_metafor/plot_outcomes.R
\`\`\`

## Exact forest-plot structure

Each binary outcome uses the same code sequence and forest layout as the supplied BCG example:

1. escalc(measure = "RR", ai, bi, ci, di, data = dat, slab = ...)
2. rma(yi, vi, data = dat)
3. forest(res, atransf = exp, at = log(c(0.05, 0.25, 1, 4)), xlim = c(-16, 6), ilab = cbind(...), ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75, header = "Author(s) and Year", mlab = "", shade = TRUE)
4. text() adds the EUS-CDS and ERCP group headers above the event/no-event columns.
5. text() adds the exact Q, df, p, I-squared and tau-squared heterogeneity line.

The only changes are the study-data variable names and arm labels (EUS-CDS and ERCP). Continuous outcomes use the same escalc() / rma() / forest() / text() structure with mean difference and mean/SD/n columns, rather than treating continuous outcomes as risk ratios.

Each panel also prints favour-direction labels directly below its effect axis and a concise pooling note.

## Output

Exactly two combined figures are produced in simple_metafor/figures/:

- Figure_1_Main_outcomes.pdf/.png/.tiff — four panels in a 2 x 2 layout.
- Figure_2_Secondary_outcomes.pdf/.png/.tiff — sixteen panels in a 2 x 8 layout.

PDF output is vector-based. PNG and LZW-compressed TIFF versions are high resolution.

## Interpretation

- All-cause postoperative mortality pools all reported postoperative deaths in one mixed-follow-up analysis: Fritzsche is in-hospital; Janet and Belfil are 90-day.
- Strict CR-POPF is grade B/C only; broad POPF is a separately labelled sensitivity analysis.
- Major morbidity is Clavien-Dindo grade III or higher.
- Secondary outcomes are broadened only where clinically reasonable. Differences in follow-up, severity grading, definitions and conversions are documented in pooling_caveat and source notes.
- Stent obstruction and migration stay separate because patient-level overlap is unknown.
- One independent study cohort contributes once to each outcome; duplicate matched/unmatched sensitivity cohorts are not included together.
