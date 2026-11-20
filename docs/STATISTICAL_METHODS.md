# Statistical methods and interpretation

## 1. Analysis principle

The analysis is organized around the protocol-defined comparison rather than around statistically convenient outcomes. The unit of synthesis is an independent study contribution within an exact outcome-definition-design stratum.

## 2. Endpoint harmonization

The primary postoperative endpoints are clinically significant postoperative pancreatic fistula (CR-POPF), ISGPS/ISGPF grade B/C; major morbidity, Clavien-Dindo grade III or higher; and postoperative mortality. For mortality, 30-day and 90-day windows are separate strata. Grade-uncertain POPF and unconfirmed morbidity thresholds remain outside strict primary pools. A separately labelled broad POPF sensitivity analysis may retain grade-uncertain evidence when supported by the extraction.

## 3. Effect measures

Binary outcomes use risk ratios (RR), expressed as EUS-CDS relative to ERCP. Continuous outcomes use mean difference when directly comparable and Hedges' g when a standardized mean difference is specified. Time-to-event outcomes use hazard ratios on the log scale.

## 4. Study-level calculations

Binary effects are calculated from extracted event counts and denominators. A continuity correction of 0.5 is applied only where required for zero cells. Double-zero and double-all-event comparisons are not treated as informative pooled binary comparisons. Continuous effects use extracted means/SDs or explicitly flagged Wan et al. conversions for median/IQR or median/range summaries.

## 5. Primary meta-analysis

Primary pooled models use inverse-variance random effects with REML estimation of tau-squared and Hartung-Knapp confidence intervals. DerSimonian-Laird is retained as a secondary estimator/check, and `metafor::rma.uni()` provides an independent REML/Hartung-Knapp cross-check.

The pooled estimate is not allowed to combine different clinical endpoints, endpoint definitions, protocol categories, randomized and observational designs, mortality windows, or repeated rows from the same study.

## 6. Small evidence bases

A pooled estimate may be calculated with at least two independent studies that satisfy the exact pooling rules, but fewer than three studies are explicitly flagged as a very small evidence base. Prediction intervals are withheld below three independent studies. Such estimates should be interpreted as summaries of sparse available evidence rather than robust comparative-effectiveness evidence.

## 7. Heterogeneity

The output reports tau-squared, I², Cochran's Q and its p-value. These statistics describe heterogeneity after clinical/methodological compatibility has been established; they are not used as a mechanical rule for deciding whether different clinical endpoints may be pooled.

## 8. Sensitivity analyses

Separate lanes are retained for protocol sensitivity cohorts, no-derived-value sensitivity, strict sensitivity excluding comparability cautions, no-median-conversion sensitivity, broadened POPF sensitivity, exploratory outcomes outside the amended protocol, and indirect evidence. Leave-one-out analysis is generated for primary groups with at least three independent studies.

## 9. Publication bias and small-study effects

Funnel plots are generated for fitted pooled strata with at least two independent studies so study-effect distributions can be inspected. For pools with fewer than 10 studies, each plot is explicitly labelled visual-only: its shape is not a reliable assessment of publication bias or small-study effects. Formal asymmetry tests (Egger, and Harbord/Peters where appropriate for binary outcomes) remain restricted to pools with at least 10 independent studies. Trim-and-fill is treated only as a conditional sensitivity diagnostic after a qualifying asymmetry signal, not as an automatic correction.

## 10. Interpretation hierarchy

Interpret results in this order: protocol-defined endpoint and population; number and design of independent studies; direction and magnitude; confidence interval and prediction interval when available; heterogeneity; sensitivity analyses; risk of bias and indirectness; clinical applicability. Statistical significance does not override endpoint mismatch, serious bias, indirect population, or an extremely small evidence base.

## 11. Risk of bias and GRADE

The repository contains structured risk-of-bias and GRADE templates. These are not inferred from the extraction table when required domain-level information is absent. An incomplete assessment remains an explicit manuscript task rather than being silently classified as low risk.

## 12. Reproducibility

All current estimates are recalculated from `maindata.csv`. Historical Claude/Gemini aggregate estimates are comparison material only and are never entered into current statistical models as study-level observations.
