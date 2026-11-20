# Analysis code guide

## Canonical entry point

\`Tai_Analyze.R\` is the **single supported executable analysis script** for the EUS-CDS versus ERCP systematic review and meta-analysis. It runs directly from \`maindata.csv\`; it does not source or execute separate Claude/Gemini scripts. The former duplicate scripts have been removed from the repository.

Historical Claude and Gemini tables/figures are retained as optional, audit-only inputs when present. Their aggregate estimates are never used as observations in the current models. The pipeline still runs when those historical result folders are absent.

## Run

From the repository root:

\`\`\`sh
Rscript --vanilla Tai_Analyze.R
\`\`\`

The workflow installs/checks the R packages it needs (\`meta\`, \`metafor\`, \`dplyr\`, \`ggplot2\`, and \`openxlsx\`). CI uses the same entry point and runs the protocol invariants, data reconciliation, figure checks, and workbook checks.

## Pipeline map

| Section | Responsibility |
|---|---|
| 01–05 | Dependencies, configuration, paths, input contract, raw data ingestion |
| 06–08 | Endpoint ontology, eligibility, comparability and provenance audits |
| 09–10 | Study-level RR/MD/SMD/HR effects, random-effects models, exclusions and cross-checks |
| 11 | Protocol POOL/SENS, exploratory, strict sensitivity and broadened POPF lanes |
| 12–13 | Outcome-specific supplementary forests, combined domain figures, primary-outcomes figure and outcome coverage |
| 14–15 | Influence/sensitivity, publication-bias eligibility, protocol templates and narrative evidence |
| 16–19 | Optional historical result archive, source-attributed study profiles and side-by-side legacy comparisons |
| 20 | Master workbook, run summary and final exports |

## Prespecified synthesis safeguards

- The two primary postoperative endpoints remain separate: clinically relevant postoperative pancreatic fistula (ISGPS/ISGPF grade B/C) and major morbidity (Clavien–Dindo grade III or higher).
- 30-day and 90-day mortality are not combined with each other or with in-hospital mortality.
- Randomized and observational study designs, exact endpoint definitions, protocol categories and POOL/SENS roles remain separate.
- A cohort cannot contribute more than once to an exact pooled stratum. Where duplicated cohort rows are found, that stratum is not pooled rather than treating them as independent.
- Broad POPF is a separately labelled mixed-grading sensitivity analysis and never substitutes for confirmed grade B/C CR-POPF.
- Missing, not reported and zero values remain distinct. Double-zero and double-all-event binary tables are not used to estimate an RR.
- Current estimates are recalculated from source-level extraction rows only; historical aggregate estimates are never re-entered into meta-analysis.

## Pooling-quality audit

The generated `008_Protocol Audit/13_pooling_quality_audit.csv` records the independent-study count, duplicate-row status, derived-value count, median-conversion count, comparability cautions, REML tau-squared, I², heterogeneity p-value, and a small-evidence interpretation warning for every fitted pooled model. This is the quickest table to review before interpreting pooled estimates.

## Figure outputs

All figures are exported as vector PDF and 300-dpi PNG. The combined protocol-primary postoperative figure (\`Fig2_primary_outcomes_combined\`) additionally has a 600-dpi LZW-compressed TIFF for journal submission. It combines the endpoint panels visually but does **not** combine different clinical outcomes statistically. Detailed endpoint-specific and domain-level figures remain available in the supplementary output folders.

## Output directory

The script writes to \`analyze_NK V1.4.0/\`, including:

- \`002_Study Level Output/\`: descriptive characteristics and individual effect-size tables.
- \`003_Forrest Plot/\`: outcome-specific protocol-lane figures and outcome-coverage figure.
- \`004_Pooled Plot/\`: combined domain plots, broadened POPF sensitivity and the combined primary-outcomes figure.
- \`006_Summary/\`: pooled model results, primary summary, run summary and figure index.
- \`008_Protocol Audit/\`: extraction-level eligibility/pooling audit, model plan, sensitivity checks, methods notes and runtime invariants.
- \`009_Previous AI Analyses/\`: optional historical result artefacts and audit crosswalks; executable legacy R scripts are excluded.
- \`all_tables.xlsx\`: consolidated analysis workbook.

The generated output folder is versioned so a new run does not overwrite the previous V1.3.0 results.
