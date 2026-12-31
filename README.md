# EUS-CDS versus ERCP meta-analysis

Reproducible systematic review and meta-analysis of comparative outcomes for **EUS-guided choledochoduodenostomy (EUS-CDS) versus ERCP**.

The repository is designed for two audiences:

- **analysts/reviewers** who need to audit the statistical decisions and source-level pooling;
- **manuscript authors** who need stable, publication-ready tables and figures.

## Start here

1. Read [ANALYSIS_CODE_GUIDE.md](ANALYSIS_CODE_GUIDE.md) for the complete execution map.
2. Read [docs/STATISTICAL_METHODS.md](docs/STATISTICAL_METHODS.md) for the implemented statistical methods.
3. Read [R/README.md](R/README.md) for the code architecture.
4. Inspect [maindata.csv](maindata.csv), the source-level extraction table.
5. Run the canonical program:

```bash
Rscript --vanilla Tai_Analyze.R
```

The program writes a versioned `analyze_NK V1.4.0/` output package.

## The important design decision

There is **one analysis program**.

`Tai_Analyze.R` is the only supported executable entry point. The substantive code is split into numbered modules under `R/` so the program is easier to understand and review. The modularization does not remove analytical depth; it separates the existing workflow into logical scientific stages.

Claude and Gemini analyses are retained only as historical audit material. Their aggregate estimates are never inserted into the current study-level models, and their executable R scripts are not part of the current pipeline.

## Repository structure

| Path | Purpose |
|---|---|
| `Tai_Analyze.R` | Canonical orchestration entry point. |
| `R/01_setup.R` | Dependencies, configuration, paths and shared helpers. |
| `R/02_input_and_harmonization.R` | Source-data validation, parsing and endpoint harmonization. |
| `R/03_eligibility_and_audit.R` | Eligibility, comparability and pooling audit. |
| `R/04_effects_and_models.R` | Study effects, random-effects models and independent cross-checks. |
| `R/05_protocol_and_sensitivity.R` | Protocol, sensitivity, exploratory and broadened POPF lanes. |
| `R/06_figures.R` | Input summaries, grouped pooled forests, individual-evidence forests and publication figures. |
| `R/07_reporting_and_historical_archive.R` | Descriptive reporting and historical result archive. |
| `R/08_legacy_comparison_and_export.R` | Audit-only legacy comparison and workbook assembly. |
| `R/09_quality_gate.R` | Final publication-readiness checks. |
| `maindata.csv` | Source-level extraction data. |
| `docs/STATISTICAL_METHODS.md` | Statistical methods and interpretation rules. |
| `ANALYSIS_CODE_GUIDE.md` | Detailed code map and operating instructions. |
| `analyze_NK V1.4.0/` | Current generated analysis package. |
| `analyze_NK V1.3.0/` | Previous validated output package. |
| `.github/workflows/` | Continuous validation of the canonical pipeline. |

## What is pooled

The pipeline does not pool outcomes merely because they have similar names. An informative pooled stratum requires compatible:

- canonical outcome;
- explicit endpoint definition;
- effect measure/data type;
- protocol category;
- study design;
- mortality window where applicable;
- independent study contribution.

Repeated extraction rows from the same study within an exact pooling stratum are not treated as independent observations.

The primary postoperative outcomes remain separate:

1. clinically significant POPF — confirmed ISGPS/ISGPF grade B/C;
2. major morbidity — confirmed Clavien-Dindo grade III or higher;
3. postoperative mortality — 30-day or 90-day where available, with the follow-up window retained.

A separate **all-reported postoperative mortality sensitivity** uses the three extractable surgical cohorts (in-hospital, unspecified, and 90-day follow-up). It is explicitly a mixed-follow-up sensitivity estimate, not a protocol-compliant 90-day estimate. Broad POPF is also reported separately, with grade-unspecified evidence never relabelled as strict CR-POPF.

Tyberg 2023 contributes 13 chart-review extraction records, but its procedure-specific subgroup denominators (EUS-CDS n=17; ERCP n=31) are not independently confirmed by the published abstract or a cohort-flow document stored with the extraction. All Tyberg rows relying on those denominators are therefore retained as sensitivity/descriptive evidence and excluded from strict primary POOL models pending verification. The separate broad reported-POPF sensitivity may include the Tyberg POPF record as a sensitivity-only input alongside Belfil 2026, Fritzsche 2025 and Janet 2023; it is explicitly labelled as broad/mixed evidence and must not be described as the strict primary grade-B/C estimate.

Indirect randomized-cohort evidence is not substituted for the protocol-defined resected pancreatoduodenectomy population.

## Statistical model

Binary outcomes are converted to a common study-level 2 × 2 format (event/no event in each arm) and synthesized as risk ratios when the outcome definition is sufficiently compatible. Continuous outcomes use mean differences for common units and Hedges' g only where standardized measurement is needed. Different clinical endpoints remain separate forest panels and separate models.

Primary pooled models use generic inverse-variance random effects with REML estimation of tau-squared and Hartung-Knapp confidence intervals. Both `meta::metagen()` and the `metafor::rma.uni()` cross-check consume the same canonical study-level effect estimates and variances; both use the ad-hoc Hartung-Knapp safeguard. This makes the cross-package check a comparison of the same inputs and inferential adjustment. DerSimonian-Laird is retained as a secondary estimator/check.

Prediction intervals are not reported for fewer than three independent studies. Primary pools with fewer than three studies receive an explicit sparse-evidence warning rather than being presented as robust comparative evidence.

## Data and missingness

Missing, not reported, zero, and inapplicable values remain distinct.

Binary outcomes exclude double-zero and double-all-event tables from informative RR synthesis. A 0.5 continuity correction is used only where required for zero cells.

Continuous median/IQR or median/range summaries are converted only when required inputs are present and the conversion is explicitly flagged. A no-median-conversion sensitivity lane is retained.

## Scientific safeguards

The pipeline fails closed when:

- a grade-unspecified POPF enters the strict grade B/C primary pool;
- an unconfirmed Clavien-Dindo threshold enters the primary major-morbidity pool;
- a mortality outcome outside the prespecified 30- or 90-day windows enters primary pooling;
- duplicate study rows would otherwise be treated as independent observations;
- required source columns or unique extraction IDs are missing;
- the combined publication figure is missing;
- the final quality gate detects a hard publication-readiness failure.

The generated `008_Protocol Audit/` directory contains the source-record pooling audit, model plan, sensitivity feasibility, cross-checks, methods notes, runtime invariants and final quality gate.

## Publication figures

The compact overview figure is:

`004_Pooled Plot/Fig2_primary_outcomes_combined`

The protocol-priority evidence package is stored in:

`010_Protocol Outcomes/`

It contains the source-level event/no-event 2 × 2 tables, continuous study data, the focused pooled-results table, an outcome-availability/pooling-decision inventory, and separate primary, secondary postoperative and exploratory preoperative forest figures. The focused figures display the full pooled 95% CI as a filled diamond; study-level estimates remain squares.

It combines protocol-primary postoperative endpoints with fitted multi-study estimates while keeping their clinical definitions and study-design strata separate. Different clinical outcomes are **not** statistically combined. CR-POPF and Clavien-Dindo III+ remain separate outcomes because patient-level overlap may exist; their event counts are not added together. A separate exploratory preoperative lane covers drainage-related adverse events, cholangitis/sepsis and post-drainage pancreatitis. Single-study endpoints are moved to individual-study evidence figures.

Pooled domain forests retain separate endpoint facets and exact pooling strata. The focused forest figures draw the complete pooled 95% CI as a filled diamond rather than a small centre marker over a confidence-interval bar. Diamonds appear only when a compatible random-effects model was fitted. Each binary-outcome panel labels the LEFT and RIGHT of RR = 1 separately; adverse-event and success endpoints explicitly reverse direction. Continuous panels label negative/positive mean differences and what lower values mean.

Single-study and otherwise unpooled estimates are consolidated into domain-level figures in the individual-study output rather than shown as one-outcome forests. Input-summary graphs show study design/year, maximum reported arm denominators by dataset, and extraction-record roles. The outcome-coverage figure summarises study-by-outcome availability. Denominators are not summed across overlapping cohorts.

Funnel plots are generated for fitted pooled strata with at least two studies. When k < 10, each plot is labelled visual-only: funnel shape cannot reliably assess publication bias at this study count. Formal asymmetry tests remain restricted to k >= 10.

The main figure is exported as:

- 300-dpi PNG;
- vector PDF;
- 600-dpi LZW-compressed TIFF.

Grouped pooled and individual-evidence forests, sensitivity composites, and funnel plots are exported as supplementary figures.

## Quality gate

The final module writes:

`008_Protocol Audit/99_quality_gate.csv`

and

`008_Protocol Audit/99_quality_gate.txt`

The gate checks the key scientific invariants, the independent REML/Hartung-Knapp cross-check, publication figure exports, workbook creation, legacy-source exclusion and analysis version.

A hard technical failure stops the run. Technical validation is reported separately from publication readiness. The run flags incomplete two-reviewer risk-of-bias assessments, incomplete GRADE judgements, assumed continuous-outcome denominators, and the Fritzsche R0 denominators inferred from rounded percentages in `98_publication_readiness_status.csv`; these must be resolved before manuscript submission. The GRADE and RoB sheets in the master workbook mirror the audit templates. A technical pipeline PASS does not mean the review is publication-ready.

## Latest protocol-focused analysis update (20 November 2026)

The current pipeline separates strict protocol-primary endpoints, broad postoperative sensitivities and exploratory preoperative outcomes. Binary endpoints are exported as study-level 2×2 event/no-event tables; continuous endpoints retain arm-specific means, standard deviations and sample sizes. Focused forest plots display source data in a left-hand table and label the treatment favoured on each side of the effect axis. Filled CI diamonds span each fitted pooled 95% confidence interval. Mixed-follow-up mortality and mixed-definition complication pools remain sensitivity-only.

## Reproducibility

The analysis is deterministic given `maindata.csv` and the package environment. CI executes the same `Tai_Analyze.R` entry point.

For manuscript preparation, use the current-version generated tables and figures rather than manually editing historical outputs.


## Tyberg 2023 procedure-specific cohorts (29 December 2026)

A user-supplied chart-review extraction from Tyberg et al. (2023; doi:10.1097/MCG.0000000000001795) reports EUS-CDS n=17 and ERCP n=31. These are treated as the complete procedure-specific treatment cohorts under the documented working assumption; the previously stated claim that seven ERCP patients with an aborted Whipple were excluded has been removed because it is not supported by the supplied extraction instructions. Source-level cohort flow and denominators still require verification before manuscript submission. Strict Clavien-Dindo III+ morbidity and ISGPS grade B/C CR-POPF contribute to the primary evidence lane, with Tyberg retained in its observational design stratum rather than combined with randomized trials. The mixed-technique parent EUS-BD cohort remains NODATA for these EUS-CDS-specific outcomes to avoid double-counting. Mixed-window mortality, double-zero outcomes, unspecified overall-complication follow-up, and median/IQR conversions retain their stated limitations. See section 14 of `docs/STATISTICAL_METHODS.md`.
