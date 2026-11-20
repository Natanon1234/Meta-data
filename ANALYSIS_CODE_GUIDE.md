# Analysis code guide

## Purpose

`Tai_Analyze.R` runs the reproducible EUS-CDS versus ERCP meta-analysis from the source-level extraction in `maindata.csv`. It is organized as a linear analysis pipeline: validate inputs, map endpoint definitions, calculate study effects, assign analysis lanes, pool compatible cohorts, and export auditable tables and figures.

## Execution flow

| Section in `Tai_Analyze.R` | Responsibility |
|---|---|
| 01–04 | Dependencies, configuration, paths, output helpers |
| 05 | Input contract, raw CSV ingestion, parsing helpers |
| 06 | Clinical endpoint aliases and definition labels |
| 07–08 | Eligibility rules, source provenance, descriptive and input audits |
| 09 | Study-level RR, MD, SMD and HR calculation |
| 10 | Random-effects model engine, model plans and exclusion tracing |
| 11 | Protocol-primary, sensitivity, exploratory and broadened POPF lanes |
| 12–13 | Outcome-specific and combined clinical-domain forest plots |
| 14–15 | Additional analyses, protocol templates and narrative evidence |
| 16–19 | Historical Claude/Gemini import, descriptive integration, provenance crosswalks and standardized legacy comparisons |
| 20 | Master workbook assembly and final export |

## Pooling design

Each extracted record retains its source study, dataset/cohort label, endpoint definition, role and provenance. Models are stratified by endpoint definition, study design and protocol category. A cohort cannot contribute twice to the same exact pooled group.

The strict clinically significant POPF endpoint is ISGPS/ISGPF grade B/C. The separate `BROAD_POPF` sensitivity pools all reported postoperative pancreatic-fistula events in the comparative resected-pancreatoduodenectomy cohorts. In that broad sensitivity, two cohorts explicitly report grade B/C and Janet 2023 cites ISGPS but does not state the grade. The broad result is therefore a mixed-grading sensitivity analysis, **not** a replacement for the strict grade B/C primary result.

Other explicit grade-B/C labels can be grouped when the source endpoint and event definition agree. A matching phrase alone is not enough: differing grades, time windows, surgical populations, cohort definitions or clinical constructs remain separated or are shown only as a labelled sensitivity.

Claude/Gemini aggregate meta-analysis estimates are standardized for side-by-side comparison only. They are never re-entered as study rows, because doing so would double-count the original cohorts. Their underlying source tables, workbooks, figures and scripts are archived verbatim.

## Descriptive data integration

The release provides:
- The current extraction's study- and dataset-level descriptive tables.
- Claude's study overview and clinical modifiers (including rescue EUS-CDS, complication/mortality windows and fistula-grade reporting).
- Gemini's study inventory (including study design, stent type, protocol status and extraction-role counts) and study-level outcome-metric profile.
- A source-prefixed integrated study-characteristics table. Values remain separately attributed to Current, Claude or Gemini so disagreements are visible rather than silently reconciled.

Arm denominators shown in descriptive summaries are outcome-level values or maximum observed values. They are not summed across outcomes or overlapping matched, unmatched, ITT and as-treated cohorts.

## Output layout

`analyze_NK V1.3.0/` contains numbered folders:
- `001_Input Analyze`: input dictionary, missingness, validation and endpoint inventory.
- `002_Study Level Output`: individual effects, study overview, dataset descriptives and integrated Claude/Gemini profiles.
- `003_Forrest Plot` and `004_Pooled Plot`: outcome-specific and clinical-domain composite figures (PNG and PDF).
- `005_Publication Bias`: eligible small-study/publication-bias diagnostics.
- `006_Summary`: pooled model tables, all-lane harmonized results and figure index.
- `007_Additional`: sensitivity, cross-check and supplementary analyses.
- `008_Protocol Audit`: record-level eligibility, pooling trace, harmonization crosswalk and protocol templates.
- `009_Previous AI Analyses`: verbatim Claude/Gemini archives and standardized legacy/current comparisons.

The master workbook `all_tables.xlsx` contains current tables plus separately named Claude/Gemini source tables. Forest plots use shorter titles, compact lane labels and concise axes. Definition/design strata appear once as panel headers rather than being repeated beside every study. Individual studies use squares; pooled estimates use filled diamonds spanning the pooled 95% CI. Shared captions retain the no-effect reference and the direction-of-effect guidance for RR, HR and continuous outcomes; the coverage plot also states that POOL and SENS records are not combined.

## Code simplification and figure conventions

The legacy CSV loader caches each file so descriptive summaries and workbook sheets reuse the same import. Blank-cell normalisation happens on a copy, preserving the imported table used in the workbook. Legacy outcome names and definition scopes are canonicalized once per result row and reused in output fields and comparability notes. A shared forest-diamond helper, axis-label function and caption helpers keep individual and composite forest plots consistent. The code changes remove repeated reads and repeated calculations without changing input records, model strata or pooled model settings.

## Reproducibility and checks

Run the script from the repository root:

```bash
Rscript --vanilla Tai_Analyze.R
```

The GitHub Actions workflow parses the script, executes the full analysis, checks source-record counts and primary pooling definitions, validates the broadened POPF sensitivity and integrated descriptive tables, verifies that legacy source tables are in the master workbook, and checks every PNG/PDF and workbook sheet before output commit.
