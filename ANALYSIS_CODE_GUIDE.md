# Analysis code guide

## Canonical entry point

Tai_Analyze.R is the **single supported executable analysis script** for the EUS-CDS versus ERCP systematic review and meta-analysis. It is an orchestration layer: it fixes the project root, verifies the numbered R modules, and sources them in a documented order.

The substantive analysis is now organized under R/ so that a reviewer can inspect one scientific responsibility at a time without searching through a monolithic script. The refactor preserves the original analysis depth and execution order.

Historical Claude and Gemini result tables/figures are retained as optional, audit-only inputs when present. Their aggregate estimates are never used as observations in the current models. Executable legacy R source is deliberately excluded.

## Run

From the repository root:

```sh
Rscript --vanilla Tai_Analyze.R
```

The workflow installs/checks the R packages it needs (meta, metafor, dplyr, ggplot2, and openxlsx). CI uses the same entry point.

## Module map

| Module | Responsibility |
|---|---|
| R/01_setup.R | Dependencies, version, paths, plotting/report helpers |
| R/02_input_and_harmonization.R | Input contract, parsing, median/IQR conversion and endpoint ontology |
| R/03_eligibility_and_audit.R | Eligibility, mortality windows, comparability and source-level pooling audit |
| R/04_effects_and_models.R | RR/MD/SMD/HR effect sizes, REML random-effects models and cross-checks |
| R/05_protocol_and_sensitivity.R | POOL/SENS, strict, no-derived, no-median, exploratory and broadened POPF lanes |
| R/06_figures.R | Input summaries, grouped pooled forests, individual-evidence composites and primary manuscript figure |
| R/07_reporting_and_historical_archive.R | Descriptive outputs, narrative evidence and historical result archive |
| R/08_legacy_comparison_and_export.R | Audit-only legacy standardisation and master workbook assembly |
| R/09_quality_gate.R | Final scientific/reproducibility checks; does not change estimates |

The modules are intentionally sequential: later modules consume objects created by earlier modules. They should not be executed independently.

## Prespecified synthesis safeguards

- The primary postoperative endpoints remain separate: clinically significant POPF (ISGPS/ISGPF grade B/C), major morbidity (Clavien-Dindo grade III or higher), and postoperative mortality.
- Primary mortality synthesis retains 30-day and 90-day windows as separate strata and excludes in-hospital/unspecified windows. A separate, explicitly labelled all-reported-mortality sensitivity combines the extractable in-hospital, unspecified and 90-day cohorts; it must not be interpreted as a uniform 90-day endpoint.
- Randomized and observational study designs, exact endpoint definitions, protocol categories and POOL/SENS roles remain separate.
- A study contributes at most once to an exact pooled outcome-definition-design stratum. Duplicate study rows are logged and not treated as independent observations.
- Broad POPF is a separately labelled sensitivity analysis and never substitutes for confirmed grade B/C CR-POPF.
- Missing, not reported and zero values remain distinct.
- Double-zero and double-all-event binary tables are excluded from informative RR synthesis.
- Current estimates are recalculated from source-level extraction records only; historical aggregate estimates are comparison material.

## Statistical model

Binary outcomes use risk ratios; continuous outcomes use mean differences or Hedges' g as specified; time-to-event outcomes use hazard ratios.

Primary pooled models use generic inverse-variance random effects with REML estimation of tau-squared and Hartung-Knapp confidence intervals. `meta::metagen()` and `metafor::rma.uni()` receive the same canonical study-level TE/SE inputs and use matching ad-hoc Hartung-Knapp safeguards; their estimates and limits are compared in the exported cross-check. DerSimonian-Laird remains a secondary estimator/check.

Prediction intervals are withheld below three independent studies. Fewer than three studies is explicitly flagged as a very small evidence base; fewer than five is flagged as small evidence.

## Quality-control outputs

Before a run is considered publication-ready, the final quality gate checks:

1. required analysis objects exist;
2. primary CR-POPF and major-morbidity definitions remain strict;
3. primary mortality windows are 30 or 90 days;
4. primary pooled strata do not contain repeated study contributions;
5. no primary pooled model has fewer than two independent studies;
6. the meta-package REML/Hartung-Knapp result agrees with the metafor cross-check within the predefined numerical tolerance;
7. the combined primary figure exists as PNG, vector PDF and 600-dpi TIFF;
8. the master workbook exists;
9. executable legacy R source is absent from the historical archive;
10. the analysis version is the expected current version.

The gate writes 008_Protocol Audit/99_quality_gate.csv and 99_quality_gate.txt. A technical validation PASS is reported separately from publication submission readiness. Incomplete two-reviewer RoB/GRADE judgements, assumed outcome-specific sample sizes and denominators inferred from rounded percentages are REVIEW items, not imputed or reported as confirmed.

## Protocol-focused outputs

The `010_Protocol Outcomes/` folder separates protocol-primary, secondary postoperative and exploratory preoperative outcomes. Binary endpoints are exported as events and no-events for both arms (a 2 × 2 table), then pooled as risk ratios only within the declared outcome construct. Continuous outcomes retain means, SDs and arm denominators and are pooled as mean differences only when units match. The status table records why outcomes with overlapping event components, missing counts, or incompatible definitions remain unpooled.

The primary package contains strict CR-POPF (confirmed grade B/C), Clavien-Dindo III+ major morbidity, qualifying 30/90-day mortality where available, a broad mixed-grade POPF sensitivity, and an all-reported mortality sensitivity with mixed follow-up clearly labelled. CR-POPF and Clavien-Dindo III+ are not added into one composite: the same patient may contribute to both, and the extraction does not provide de-duplicated patient-level counts.

The secondary postoperative package includes overall complications, biliary leak/fistula, delayed gastric emptying, postoperative bleeding/PPH, chyle leak/ascites, intra-abdominal abscess/collection, reoperation/revision, R0 resection, operation time, blood loss and hospital length of stay. Broadly labelled pools retain grade, definition, follow-up or summary-statistic differences as cautions rather than treating them as strict ISGPS/ISGLS grade B/C outcomes. Hospital length of stay is exploratory because of mean/CI versus median/IQR conversions and assumed outcome-specific Ns where these are not reported.

A separate exploratory preoperative package pools drainage-related adverse events, cholangitis/sepsis and post-drainage pancreatitis, each as its own endpoint. These are not combined with postoperative morbidity.

## Figure outputs

The primary figure includes protocol-primary postoperative endpoints with fitted multi-study estimates only. Single-study endpoints are moved to the individual-study evidence output.

Focused protocol forest figures place source data in a compact table on the left (study, EUS-CDS events/total and ERCP events/total, or continuous mean/SD with n), with study estimates, the pooled estimate and 95% CI to the right. Each panel labels which treatment is favoured on each side of the RR/MD axis below the scale. Squares mark individual studies, filled diamonds span pooled 95% CIs, and dashed lines mark no effect. Titles and footnotes are kept short.

Pooled domain figures retain separate endpoint facets and show filled diamonds spanning each fitted pooled 95% CI. RR panels explicitly label the LEFT and RIGHT of RR = 1 for each outcome (including the reversal for success/R0 outcomes); continuous panels label negative/positive MD directions and the clinical meaning of lower values. Single-study and otherwise unpooled estimates are consolidated into domain-level figures in the individual-study folder, avoiding one-outcome forest duplication.

Input summaries include study design/year, maximum reported arm denominators by dataset, extraction-record roles and outcome coverage. Arm denominators are not added across overlapping cohorts.

Funnel plots are generated for fitted pooled strata with at least two studies. For k < 10 they are labelled visual-only; formal asymmetry tests are performed only with at least 10 independent studies.

Figures are exported as vector PDF and 300-dpi PNG. The main combined figure additionally receives a 600-dpi LZW TIFF.

## Output directory

The script writes to analyze_NK V1.4.0/, including:

- 002_Study Level Output/ — descriptive characteristics, input-summary graphs, effect sizes and grouped single-study/unpooled evidence forests.
- 003_Forrest Plot/ — outcome-coverage figure.
- 010_Protocol Outcomes/ — protocol-priority primary/secondary outcome data, 2 × 2 event/no-event conversion, focused pooled results, availability/pooling decisions and primary/secondary forests with full CI diamonds.
- 004_Pooled Plot/ — compact pooled-domain forests, broadened POPF sensitivity and the primary manuscript figure; diamonds appear only for fitted models.
- 005_Publication Bias/ — funnel plots and formal-diagnostic eligibility/results; plots with fewer than 10 studies are visual-only.
- 006_Summary/ — pooled results, primary summary, run summary and figure index.
- 008_Protocol Audit/ — source-level pooling audit, model plan, sensitivity checks, methods notes, cross-checks, RoB/GRADE templates, and technical/publication-readiness reports including 98_publication_readiness_status.csv.
- 009_Previous AI Analyses/ — optional historical result artefacts and audit crosswalks; executable legacy R source is excluded.
- all_tables.xlsx — consolidated workbook.

The output directory is versioned so a new run does not overwrite the previous validated package.
