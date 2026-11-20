# R module architecture

Tai_Analyze.R is intentionally small: it validates the module set, fixes the project root, and sources the numbered analysis stages in order.

The analysis itself is split into modules so a reviewer can inspect one scientific responsibility at a time without losing the depth of the original end-to-end workflow.

| Module | Scientific responsibility | Main outputs/objects |
|---|---|---|
| R/01_setup.R | Dependencies, versioning, paths, plotting/report helpers | runtime setup and shared helpers |
| R/02_input_and_harmonization.R | Input contract, parsing, median/IQR conversion, endpoint ontology | cleaned dat and endpoint definitions |
| R/03_eligibility_and_audit.R | Eligibility, mortality windows, comparability, provenance and pooling audit | pool_data, sens_data, audit tables |
| R/04_effects_and_models.R | Study-level effects and random-effects meta-analysis | effect_rows, model_results_df, cross-checks |
| R/05_protocol_and_sensitivity.R | Prespecified, sensitivity, exploratory and broadened POPF lanes | protocol/sensitivity model inputs |
| R/06_figures.R | Forest plots and publication figures | individual, composite and primary figures |
| R/07_reporting_and_historical_archive.R | Descriptive synthesis, narrative outputs and historical artefact archive | reporting tables, legacy inventory |
| R/08_legacy_comparison_and_export.R | Audit-only legacy result standardisation and workbook assembly | comparison tables, all_tables.xlsx |
| R/09_quality_gate.R | Final scientific/reproducibility checks; does not change estimates | 99_quality_gate.csv/.txt |

## Reading order for scientific review

For a first review, read:

1. R/02_input_and_harmonization.R — what each extracted record means.
2. R/03_eligibility_and_audit.R — what is allowed into each synthesis lane.
3. R/04_effects_and_models.R — how effect sizes and pooled estimates are calculated.
4. R/05_protocol_and_sensitivity.R — which analyses are primary versus sensitivity/exploratory.
5. R/06_figures.R — how results are presented without combining incompatible endpoints.
6. R/09_quality_gate.R — what must be true before a run is considered publication-ready.

The remaining modules are reporting and reproducibility infrastructure.

## Design rule

The modules share the same analysis environment because later stages intentionally consume objects created by earlier stages. Do not turn individual modules into independent scripts or duplicate shared objects between them. The canonical execution order is the one encoded in Tai_Analyze.R.

This structure simplifies navigation without simplifying the statistical analysis itself.
