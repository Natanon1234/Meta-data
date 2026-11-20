# EUS-CDS versus ERCP meta-analysis

This repository contains the source extraction data, the **single canonical analysis program**, protocol audit outputs, and publication figures for the systematic review and meta-analysis comparing EUS-guided choledochoduodenostomy (EUS-CDS) with ERCP.

## Start here

1. Read `ANALYSIS_CODE_GUIDE.md` for the analysis architecture and statistical safeguards.
2. Read `docs/STATISTICAL_METHODS.md` for the implemented methods and interpretation rules.
3. Inspect `maindata.csv`, the source-level extraction table used by the pipeline.
4. Run the analysis with:

```bash
Rscript --vanilla Tai_Analyze.R
```

The script writes a versioned output directory (`analyze_NK V1.4.0/`) and is the only supported executable analysis pipeline.

## Repository structure

| Path | Purpose |
|---|---|
| `Tai_Analyze.R` | Canonical end-to-end analysis: input validation → endpoint harmonization → eligibility → effect sizes → pooling → sensitivity analyses → figures → workbook → QA. |
| `maindata.csv` | Source-level extraction data; each `ES_number` is a unique extraction record. |
| `ANALYSIS_CODE_GUIDE.md` | Detailed code map and operating instructions. |
| `docs/STATISTICAL_METHODS.md` | Publication-facing statistical methods and interpretation rules. |
| `.github/workflows/` | Continuous validation of the canonical analysis pipeline. |
| `analyze_NK V1.4.0/` | Current generated, versioned analysis package and audit trail. |
| `analyze_NK V1.3.0/` | Previous validated output package retained for reproducibility. |

## What is pooled

The pipeline does **not** pool outcomes merely because they have similar names. A pooled stratum requires compatible:

- canonical outcome;
- explicit endpoint definition;
- data type/effect measure;
- protocol category;
- study design;
- mortality window where applicable;
- independent study contribution.

Repeated extraction rows from the same study within an exact pooling stratum are not treated as independent observations.

The primary postoperative endpoints are kept separate: clinically significant POPF (ISGPS/ISGPF grade B/C); major morbidity (Clavien-Dindo grade III or higher); and postoperative mortality, with 30-day and 90-day windows kept separate.

Indirect randomized-cohort evidence is not substituted for the protocol-defined resected pancreatoduodenectomy population.

## Statistical model

Binary outcomes are synthesized as risk ratios; continuous outcomes use mean differences or Hedges' g where specified; time-to-event outcomes use hazard ratios.

Primary pooled models use inverse-variance random effects with REML estimation of between-study variance and Hartung-Knapp confidence intervals. DerSimonian-Laird is retained as a secondary estimator/check. A `metafor::rma.uni()` REML/Hartung-Knapp cross-check is exported for pooled groups.

Prediction intervals are not reported for fewer than three independent studies. Primary pools with fewer than three studies receive an explicit small-evidence warning rather than being presented as robust evidence.

## Missing data and conversions

Missing, not reported, zero, and inapplicable values are retained as distinct states.

Binary outcomes use a 0.5 continuity correction only where needed for zero cells; double-zero and double-all-event tables are not treated as informative pooled comparisons.

Median/IQR and median/range continuous summaries are converted only when the required inputs are present and the conversion is explicitly flagged. A no-median-conversion sensitivity analysis is generated.

## Figures

The publication figure strategy is:

- Figure 1: outcome coverage by study.
- Figure 2: combined protocol-primary postoperative outcomes, with endpoint/design strata kept visually separate.
- Supplementary figures: detailed endpoint-specific forests, domain composites, sensitivity analyses, exploratory outcomes, and indirect evidence.

Figures are exported as vector PDF and 300-dpi PNG. The main combined primary-outcomes figure also receives a 600-dpi LZW TIFF suitable for journal submission.

## Scientific safeguards

The pipeline fails closed when a grade-unspecified POPF enters the strict grade B/C primary pool; an unconfirmed Clavien-Dindo threshold enters the major-morbidity primary pool; a mortality outcome without a prespecified 30- or 90-day window enters the primary mortality pool; duplicate study rows would otherwise be treated as independent pooled observations; required input columns or unique extraction IDs are missing; or a required publication figure is absent or invalid.

The generated `008_Protocol Audit/` directory contains the extraction-level pooling audit, model plan, source-effect cross-check, sensitivity feasibility, data-validation checks, runtime invariants, and pooling-quality audit.

## Legacy Claude/Gemini analyses

The Claude and Gemini analyses are **historical audit material**, not parallel executable pipelines. Their result tables and figures can be retained for comparison, but their R source is excluded from the current executable workflow. Historical aggregate estimates are never re-entered as observations in the current meta-analysis.

## Reproducibility

The analysis is deterministic given `maindata.csv` and the package environment. CI runs the same `Tai_Analyze.R` entry point and validates the protocol invariants, output structure, workbook, and publication figure exports.

For manuscript preparation, use the generated current-version tables and figures rather than manually editing legacy outputs.
