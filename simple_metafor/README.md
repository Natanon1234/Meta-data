# Simple metafor forest-plot workflow

This folder contains two source-level outcome files and one base-R metafor script.

## Run

From the repository root:

\`\`\`r
install.packages("metafor")
Rscript --vanilla simple_metafor/plot_outcomes.R
\`\`\`

## Main key-outcome figure: one long, grouped forest plot

Figure_1_Key_binary_outcomes combines 3 primary/important outcomes and 6 key secondary outcomes in one long RR forest diagram:

- Strict CR-POPF (ISGPS/ISGPF grade B/C).
- Major morbidity (Clavien-Dindo grade III+).
- All-cause postoperative mortality, all reported follow-up (mixed-window sensitivity).
- Any postoperative complication (all grades; mixed follow-up).
- Biliary leak/fistula.
- Delayed gastric emptying.
- Postoperative bleeding/PPH.
- Reoperation/revision surgery.
- R0 resection.

Each outcome is a separate, colour-coded block. A vertical colour marker and label appear on the left; study names and EUS-CDS/ERCP event/no-event counts are placed in columns; coloured study estimates appear on a common log-RR axis; and each outcome has its own coloured pooled diamond and separate model. There is no pooled estimate across unlike outcomes. The plot is a grouped presentation of separate meta-analyses, not a composite outcome.

The R0 panel is a success endpoint and therefore reverses the direction: RR > 1 favours EUS-CDS for R0, whereas RR < 1 favours EUS-CDS for adverse outcomes.

## Significance stars

Stars are assigned only to the pooled treatment-effect p-value for each outcome:

- * p < 0.05
- ** p < 0.01
- *** p < 0.001
- ns p >= 0.05

Stars are not based on the heterogeneity Q-test p-value. The model-summary text file beside each plot records the exact RR, 95% CI, treatment-effect p-value, Q, df, heterogeneity p-value, I-squared and tau-squared. If none of the pooled outcome effects meet p < 0.05, the plot correctly displays ns rather than adding a star.

## Statistical approach and safeguards

Binary outcomes are recalculated from event/no-event counts using escalc(measure="RR"). Each endpoint is then fitted separately using a random-effects model with REML estimation and Hartung-Knapp inference.

The common display scale is only for comparing the position and uncertainty of the separate RR estimates. It does not make unlike clinical outcomes one estimand. Outcomes may overlap at patient level and must not be added or interpreted as one pooled composite.

Only two or three cohorts contribute to each key binary endpoint. These are small evidence bases; prediction intervals are therefore not displayed. Individual study estimates use their study-level 95% confidence intervals, while pooled diamonds use the Hartung-Knapp confidence interval.

The mortality block intentionally combines the extractable all-cause postoperative death counts from different follow-up windows: Fritzsche in-hospital and Janet/Belfil 90-day. It is labelled a mixed-follow-up sensitivity estimate and must not be interpreted as a standardized 30- or 90-day mortality estimate.

## Supplementary figures

- Figure_S1_Supplementary_binary_outcomes is a second long RR forest for broad all-grade POPF, chyle leak/ascites, intra-abdominal collection/abscess, stent obstruction, stent migration, preoperative cholangitis/infection, and post-drainage pancreatitis.
- Figure_S2_Continuous_outcomes presents operative time (minutes), blood loss (mL), hospital length of stay (days), and time from drainage to surgery (days) as separate panels. Each outcome retains its own native mean-difference scale. They are not placed on one common axis because the units differ.

Stent obstruction and migration remain separate because the same patient may experience both. Continuous summaries include mean/SD conversions or sample-size assumptions described in the source CSV notes.

## Output

The script creates PDF (vector), PNG and LZW-compressed TIFF exports in simple_metafor/figures/:

- Figure_1_Key_binary_outcomes.pdf/.png/.tiff
- Figure_S1_Supplementary_binary_outcomes.pdf/.png/.tiff
- Figure_S2_Continuous_outcomes.pdf/.png/.tiff

It also writes outcome-specific model-summary text files and figure_run_notes.txt for auditability.
