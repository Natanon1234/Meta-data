# Statistical correction review — EUS-CDS versus ERCP before PD

This is a review branch containing the corrected extraction, explicit correction log, and minimally revised abstract. It does not replace the original workbook or the current main-branch files.

## Main decisions

- The three cohort denominators currently extracted sum to 434 study-arm records (102 EUS-CDS and 332 ERCP), not 578. This is not yet a confirmed unique-patient count because potential overlap between the two French cohorts has not been excluded.
- Chen et al. randomized 73 versus 71 participants, but only 6 versus 4 underwent PD. The randomized trial population is not added to the postoperative PD denominator. Chen contributes to drainage outcomes; its ITT stent-dysfunction result is descriptive and not PD-only.
- The three-study pancreatic-fistula estimate includes Janet's ungraded fistula events. It must not be described as a three-study CR-POPF estimate. The strict grade B/C estimate includes two studies and remains provisional pending confirmation of Belfil's detailed table.
- Major morbidity is available from two studies, not three.
- Fritzsche's 7/42 versus 6/126 event is surgical-site infection (SSI), not intra-abdominal infection. A duplicate SSI record and duplicate blood-loss record have been removed from the corrected extraction.
- Janet reports intra-abdominal collection, not confirmed infection/abscess. These endpoints are kept separate.
- Janet's 13.5 versus 27 day interval is time from drainage to neoadjuvant therapy, not time to surgery.
- Outcome-specific denominators are used where supported or inferred from published percentages; inferred values are explicitly flagged.
- Belfil's abstract confirms cohort sizes of 32 and 78 and states that postoperative outcomes were compared after propensity matching. The detailed outcome table is not available in the accessible source. Its extracted event counts therefore remain provisional.

## Files in this review folder

- newdata_corrected.csv — corrected extraction, analysis-set flag, verification status and source URL.
- meta_analysis_corrections.csv — row-by-row changes with original Excel row, exact proposed correction, reason, source and confidence.
- abstract_revised_underlined.md — minimal-change abstract with changes underlined. The downloadable Word version is supplied separately in this chat.
- data_quality_and_methods.txt — denominator, endpoint, methods and limitation notes.
- model_summary.csv and outcome_conclusions.csv — current model estimates and interpretations.
- plot_all_outcomes_corrected.R — updated analysis script; it reads this folder's corrected CSV and excludes Chen's non-PD continuous data.
- When the R script is run, it creates continuous_analysis_data.csv, conversion_audit.csv, and continuous_excluded_from_PD_models.csv inside this folder. These distinguish the retained continuous analyses, conversion assumptions, and excluded Chen PD-denominator data.

## Caution with current estimates

The current R model uses inverse-variance risk ratios and REML random effects with normal-based confidence intervals, without Hartung–Knapp adjustment. The Excel review workbook independently calculates DerSimonian–Laird estimates using visible formulas, so small model differences are expected. With only two or three studies, confidence intervals are uncertain.

Belfil's detailed matched-table event counts and the possible overlap between Janet and Belfil remain unresolved. The abstract is therefore a working draft, not a final submission-ready claim.

## Running the analysis

Install the R packages metafor and estmeansd, then run the corrected script from the repository root:

Rscript --vanilla analysis_review/plot_all_outcomes_corrected.R

The script generates updated analysis tables and figures inside analysis_review. Forest plots were not regenerated in the current environment; existing plots must not be treated as corrected results until this script is run successfully.
