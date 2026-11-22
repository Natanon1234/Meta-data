# Simple two-file metafor analysis

This minimal route uses two outcome CSV files and a base-R metafor script.

## Run

From the repository root:

\`\`\`r
install.packages("metafor")
Rscript --vanilla simple_metafor/plot_outcomes.R
\`\`\`

## Exact forest-plot structure

Every binary endpoint follows the supplied BCG example structure:

1. escalc(measure = "RR", ai, bi, ci, di, data = dat, slab = ...)
2. rma(yi, vi, data = dat)
3. forest(res, atransf = exp, at = log(c(0.05, 0.25, 1, 4)), xlim = c(-16, 6), ilab = cbind(...), ilab.xpos = c(-9.5, -8, -6, -4.5), cex = 0.75, header = "Author(s) and Year", mlab = "", shade = TRUE)
4. text() adds EUS-CDS and ERCP group headings above the event/no-event columns.
5. text() adds Q, df, p, I-squared and tau-squared.

The same forest()/text() layout is used for continuous outcomes, with mean difference and mean/SD/n columns.

## Figure selection

The main combined figures contain only the key clinical conclusions:

- **Figure 1 — Main outcomes (3 panels):** strict CR-POPF grade B/C; major morbidity (Clavien-Dindo III+); all-cause postoperative mortality using all reported follow-up.
- **Figure 2 — Key secondary outcomes (6 panels):** any postoperative complication; biliary leak/fistula; delayed gastric emptying; postoperative bleeding/PPH; reoperation/revision; R0 resection.

The remaining outcomes are not discarded. They are shown in **Supplementary Figure S1 (11 panels)**, including broad all-grade POPF sensitivity, chyle leak/ascites, intra-abdominal collection/abscess, operative time, blood loss, length of stay, stent obstruction/migration, cholangitis, post-drainage pancreatitis and time from drainage to surgery.

Every panel has the outcome's definition and pooling caveat, and the effect direction is marked below the axis as Favours EUS-CDS / Favours ERCP. Higher-better outcomes (R0) reverse those labels appropriately.

## Output

The script creates three combined figures in simple_metafor/figures/, each as vector PDF, high-resolution PNG and LZW-compressed TIFF:

- Figure_1_Main_outcomes.pdf/.png/.tiff
- Figure_2_Key_secondary_outcomes.pdf/.png/.tiff
- Figure_S1_Supplementary_outcomes.pdf/.png/.tiff

## Interpretation

- All-cause postoperative mortality pools all reported postoperative deaths in one mixed-follow-up analysis: Fritzsche is in-hospital; Janet and Belfil are 90-day. It is not a uniform 90-day estimate.
- Strict CR-POPF includes confirmed grade B/C only. Broad all-grade POPF is moved to Supplementary Figure S1.
- Major morbidity is Clavien-Dindo grade III or higher.
- Secondary definitions may differ in grading, follow-up or event wording; the differences are printed below each relevant plot and stored in pooling_caveat.
- Stent obstruction and migration remain separate because the same patient may experience both.
- Each study contributes once to each pooled endpoint. Do not combine matched and unmatched sensitivity cohorts from the same study in a single model.
- Continuous means/SDs are converted or approximated from published median/IQR or confidence intervals where necessary; inspect source notes before publication.
