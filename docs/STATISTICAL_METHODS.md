# Statistical methods and interpretation

## 1. Analysis principle

The analysis is organized around the protocol-defined comparison rather than around statistically convenient outcomes. The unit of synthesis is an independent study contribution within an exact outcome-definition-design stratum.

## 2. Endpoint harmonization

The primary postoperative endpoints are clinically significant postoperative pancreatic fistula (CR-POPF), confirmed ISGPS/ISGPF grade B/C; major morbidity, confirmed Clavien-Dindo grade III or higher; and postoperative mortality. Primary mortality retains 30-day and 90-day windows as separate strata; in-hospital and unspecified windows are not inserted into that protocol-compatible pool. Grade-uncertain POPF and unconfirmed morbidity thresholds remain outside strict primary pools. A separately labelled broad POPF sensitivity may retain grade-uncertain evidence.

A separate all-reported postoperative mortality sensitivity includes the extractable in-hospital, unspecified and 90-day records. Because follow-up windows differ, it is interpreted only as a mixed-follow-up sensitivity, not as a 30-day or 90-day mortality estimate.

## 3. Effect measures

Binary outcomes use risk ratios (RR), expressed as EUS-CDS relative to ERCP. Continuous outcomes use mean difference when directly comparable and Hedges' g when a standardized mean difference is specified. Time-to-event outcomes use hazard ratios on the log scale.

## 4. Study-level calculations

Binary effects are calculated from extracted event counts and denominators. The focused protocol output exports event and no-event cells for each arm in a 2 × 2 format, making the risk-ratio estimand explicit. A continuity correction of 0.5 is applied only where required for zero cells. Double-zero and double-all-event comparisons are not treated as informative pooled binary comparisons. Continuous effects use extracted means/SDs or explicitly flagged Wan et al. conversions for median/IQR or median/range summaries.

## 5. Primary meta-analysis

Primary pooled models use generic inverse-variance random effects with REML estimation of tau-squared and Hartung-Knapp confidence intervals. Canonical study-level effects and variances are calculated once and passed unchanged to both `meta::metagen()` and `metafor::rma.uni()`. Both packages use the ad-hoc Hartung-Knapp safeguard, so the cross-check compares the same study-level inputs and inferential adjustment. DerSimonian-Laird is retained as a secondary estimator/check.

The pooled estimate is not allowed to combine different clinical endpoints, endpoint definitions, protocol categories, randomized and observational designs, mortality windows, or repeated rows from the same study.

## 6. Small evidence bases

A pooled estimate may be calculated with at least two independent studies that satisfy the exact pooling rules, but fewer than three studies are explicitly flagged as a very small evidence base. Prediction intervals are withheld below three independent studies. Such estimates should be interpreted as summaries of sparse available evidence rather than robust comparative-effectiveness evidence.

## 7. Heterogeneity

The output reports tau-squared, I², Cochran's Q and its p-value. These statistics describe heterogeneity after clinical/methodological compatibility has been established; they are not used as a mechanical rule for deciding whether different clinical endpoints may be pooled.

## 8. Sensitivity analyses

Separate lanes are retained for protocol sensitivity cohorts, no-derived-value sensitivity, strict sensitivity excluding comparability cautions, no-median-conversion sensitivity, broadened POPF sensitivity, all-reported mixed-follow-up mortality sensitivity, focused secondary-outcome harmonisation, exploratory outcomes outside the amended protocol, and indirect evidence. Leave-one-out analysis is generated for primary groups with at least three independent studies.

## 9. Publication bias and small-study effects

Funnel plots are generated for fitted pooled strata with at least two independent studies so study-effect distributions can be inspected. For pools with fewer than 10 studies, each plot is explicitly labelled visual-only: its shape is not a reliable assessment of publication bias or small-study effects. Formal asymmetry tests (Egger, and Harbord/Peters where appropriate for binary outcomes) remain restricted to pools with at least 10 independent studies. Trim-and-fill is treated only as a conditional sensitivity diagnostic after a qualifying asymmetry signal, not as an automatic correction.

## 10. Interpretation hierarchy

Interpret results in this order: protocol-defined endpoint and population; number and design of independent studies; direction and magnitude; confidence interval and prediction interval when available; heterogeneity; sensitivity analyses; risk of bias and indirectness; clinical applicability. Statistical significance does not override endpoint mismatch, serious bias, indirect population, or an extremely small evidence base.

## 11. Risk of bias and GRADE

The repository contains structured risk-of-bias and GRADE templates. These are not inferred from the extraction table when required domain-level information is absent. An incomplete assessment remains an explicit manuscript task rather than being silently classified as low risk. Technical pipeline validation is not equivalent to publication readiness: two independent reviewer judgements, consensus and source quotations/pages are required for RoB; GRADE requires domain-level judgements and reviewer consensus. The Fritzsche R0 resection denominators are inferred from rounded percentages, and some Belfil continuous-outcome arm sample sizes are assumed because outcome-specific n was not printed; these remain source-verification tasks.

## 12. Protocol-focused outcome harmonisation

The focused package in `010_Protocol Outcomes/` converts binary study results to events and non-events in both arms and pools them as risk ratios only when the endpoint, population and event construct are sufficiently comparable. Clinical outcomes are never combined with each other to create a larger sample.

The strict primary outcomes remain separate: CR-POPF requires confirmed ISGPS/ISGPF grade B/C; major morbidity requires Clavien-Dindo grade III or higher; and mortality retains the prespecified 30-/90-day windows. A separately labelled broad POPF sensitivity may include four observational cohorts (Belfil 2026, Fritzsche 2025, Janet 2023 and Tyberg 2023); Janet's grade-uncertain fistula record remains outside the strict grade-B/C lane. Tyberg's chart-review subgroup counts (EUS-CDS n=17; ERCP n=31) are not independently verified by the published abstract, which reports the overall mixed EUS-BD and ERCP cohorts, and the cohort-flow document is not stored with the extraction. All Tyberg outcome rows using these provisional denominators are held outside primary POOL models; the compatible POPF row is retained only as an explicitly labelled sensitivity input. Do not promote these data to primary status until cohort flow and endpoint denominators are source-verified. A separate all-reported mortality sensitivity retains in-hospital, unspecified and 90-day follow-up but is not interpreted as a uniform time-window endpoint.

Secondary postoperative synthesis includes broad, explicitly labelled pools for overall complications, biliary leak/fistula, delayed gastric emptying, postoperative bleeding/PPH, chyle leak/ascites, intra-abdominal abscess/collection, reoperation/revision, R0 resection, operative time, blood loss and hospital length of stay where source data permit. Janet 2023's broader postoperative bleeding label is retained only in the broad bleeding/PPH sensitivity. Hospital length of stay is exploratory because reporting differs (mean/CI versus median/IQR) and outcome-specific arm sample sizes are assumed where not printed.

Preoperative drainage outcomes are kept in a distinct exploratory lane: overall drainage-related adverse events, cholangitis/sepsis, and post-drainage pancreatitis are analysed separately. They are not pooled with postoperative outcomes or with each other.

Clavien-Dindo III+ morbidity and CR-POPF are displayed as separate outcomes, not added together. CR-POPF may itself contribute to the Clavien-Dindo morbidity count, and the source data do not provide patient-level de-duplicated composite counts. Combining them would risk double-counting and would change the estimand.

Continuous outcomes are kept in their original units and pooled as mean differences only when units match. Filled diamonds span the fitted pooled 95% confidence intervals. The protocol-focused forest figures use a compact source-data table on the left (study, EUS-CDS n/N or mean/SD, ERCP n/N or mean/SD), study and pooled estimates, and short outcome-specific direction labels below the effect axis. Adverse outcomes and success outcomes (such as R0 resection) use the correct, reversed favour directions.


Preoperative recurrent biliary obstruction is not treated as a single composite when its components are reported separately. Stent obstruction and stent migration are retained as distinct endpoints unless the source provides a patient-level de-duplicated composite. In the Janet 2023 and Belfil 2026 tables, obstruction and migration are separate rows; adding them could double-count patients. The currently analyzable stent-obstruction pool uses obstruction events only. Janet migration denominators cannot be uniquely recovered from the rounded percentages and are retained descriptively; Belfil migration is a single-study descriptive result.

## 13. Reproducibility

All current estimates are recalculated from `maindata.csv`. Historical Claude/Gemini aggregate estimates are comparison material only and are never entered into current statistical models as study-level observations.


For preoperative stent dysfunction, stent obstruction and stent migration are analysed as separate outcomes when source tables report separate rows. They are not summed into a composite unless a patient-level de-duplicated count is supplied. Janet 2023 migration denominators use the corresponding table-level available-case denominators (ITT 126; per-protocol 110) and are flagged as derived. Belfil 2026 reports migration as 2/78. The per-protocol Janet and unmatched Belfil data form the main two-study migration comparison; Janet ITT is sensitivity.


Source-specific outcome denominators must supersede cohort arm sizes when a table footnote identifies missing outcome data. In particular, Fritzsche 2025 hospital LOS uses n=40 EUS-CDS and n=121 ERCP in the matched cohort and n=40 EUS-CDS and n=863 ERCP in the unmatched cohort. Janet 2023 postoperative death is assigned to the 90-day postoperative window based on the Methods definition (post-PD complications through day 90 and postoperative morbidity before discharge or within 90 days); the PP mortality text/table percentage mismatch remains a data-quality note.


## Supplementary robustness and absolute-effects outputs (21 November 2026)

The pipeline now exports four supplementary tables inspired by the supplied Claude analysis:

- **Estimator and confidence-interval comparison**: REML with the primary modified/ad hoc Hartung–Knapp interval, REML with unmodified Hartung–Knapp, REML with Wald intervals, DerSimonian–Laird with modified Hartung–Knapp intervals, and common-effect inverse-variance estimates. All methods reuse the same study-level effect sizes and variances within each outcome stratum. The registered REML + modified Hartung–Knapp result remains primary.
- **Absolute-effects Summary-of-Findings table**: converts pooled RR to illustrative events per 1,000 using the crude aggregate ERCP risk in included cohorts. This is an unadjusted baseline, not a standardized estimate. GRADE certainty remains unassessed until independent reviewers complete the protocol assessment.
- **Exploratory risk-difference sensitivity**: additive-scale pooled risk differences are reported separately from the protocol primary RR.
- **Exploratory optimal information size**: estimates the sample needed to detect a 25% relative risk reduction with 80% power and two-sided alpha 0.05 at crude ERCP risk. This is a planning diagnostic only, not specified in V1.0.1 and not a formal GRADE OIS judgement.

The SMD forest approach in the supplied Claude script was not adopted for operative time, blood loss or length of stay because these outcomes are measured in common units and remain pooled as mean differences (MD). Automatic package installation and output-directory deletion were also not adopted; the repository's controlled GitHub Actions pipeline remains the execution environment.


The protocol outcome availability table now reports the two-cohort 90-day mortality pool. Preoperative stent obstruction and stent migration are displayed as separate pooled components (two studies each); the combined recurrent biliary obstruction/stent dysfunction composite remains unpooled because patient-level overlap is unknown.


## 14. Tyberg 2023 procedure-specific cohorts

The Tyberg et al. multicentre comparative study (Journal of Clinical Gastroenterology 2023;57:962–966; doi:10.1097/MCG.0000000000001795) is represented by a user-supplied chart-review extraction of malignant biliary obstruction patients treated with EUS-CDS (n=17) or ERCP (n=31). For the current analysis, these denominators are treated as the complete procedure-specific treatment cohorts, as specified in the extraction instructions. The extraction does not provide a complete source-level screening/attrition diagram, so the cohort flow and denominators must still be verified against the source records before manuscript submission. The data are observational and are therefore kept in a separate study-design stratum from randomized trials; they are not combined with RCT evidence.

The strict Clavien-Dindo grade III+ major-morbidity record (ES 126) and ISGPS grade B/C CR-POPF record (ES 129) are eligible for the protocol-primary evidence lane. Together with the compatible earlier observational cohorts, Tyberg contributes to the three-study observational-only primary models: CR-POPF 14/91 versus 50/235 (RR 0.807, 95% CI 0.257–2.537) and major morbidity 22/91 versus 68/235 (RR 0.846, 95% CI 0.169–4.246). These observational estimates are not combined with randomized-trial evidence. Other outcomes enter their appropriate secondary or sensitivity lanes only when definitions and data support analysis. The pre-existing parent-publication record (ES 88) remains NODATA for the relevant EUS-CDS-specific outcomes: its EUS-BD arm includes CDS, hepaticogastrostomy and rendezvous, so it is not combined with the EUS-CDS-specific chart-review extraction.

Perioperative mortality remains descriptive because the supplied extract labels the window “30-day or in-hospital” and does not establish a uniform 30- or 90-day endpoint; its 0/0 table is non-informative for an RR. The broad postoperative-complication endpoint has no clearly specified follow-up window. Stent dysfunction is retained as a source-reported composite because obstruction and migration are not disaggregated. Bile leak is 0/0 and chyle leak was not collected. Continuous operative time uses the chart-derived mean/SD while retaining median/IQR as descriptive source statistics; blood loss and length of stay are median/IQR-only and any conversion to mean/SD is flagged as derived using the prespecified Wan method. These outcome-specific limitations remain visible and are not resolved by the cohort-denominator assumption.
