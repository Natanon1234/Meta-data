# Claude analysis recommendations adopted into the canonical pipeline

**Date:** 21 November 2026

The Claude analysis script was reviewed as a source of useful supplementary methods and presentation ideas. Its code was not copied wholesale; the repository retains `Tai_Analyze.R` as its single supported pipeline and recalculates all results from source-level extraction records.

## Adopted (already present in V1.4.0 or now added)

| Claude recommendation | Canonical pipeline implementation |
|---|---|
| Study overview and per-study sample sizes | Study-level overview and dataset descriptive-characteristics tables/figures. Outcome-specific denominators remain distinct; arm totals are not summed across overlapping cohorts. |
| Outcome availability by study | Outcome-coverage matrix/figure and protocol outcome availability inventory. |
| Explicit row-level data validation and logging | Numeric parse audit, eligibility audit, pooling audit, run summary, runtime validation and publication-readiness quality gate. |
| Random-effects prediction intervals | Reported only for strata with at least three independent studies. |
| Leave-one-out sensitivity | Exported for eligible strata with at least three independent studies. |
| Funnel plots and formal small-study tests only at sufficient k | Funnel plots are visual-only below ten studies; Egger/Harbord/Peters remain gated at k>=10. |
| Compare pooling estimators and confidence-interval methods | New supplementary model-method table compares REML/ad hoc HK (primary), unmodified HK, Wald, DL/Wald and common-effect inverse variance. |
| Absolute effect presentation | New supplementary random-effects risk-difference estimates per 1,000 and a main-outcome absolute-effects summary. GRADE certainty is left unrated. |
| Data-quality and reviewer templates | Source extraction notes, author-contact log, eligibility, risk-of-bias, PRISMA and GRADE templates. |

## Deliberately not adopted automatically

- **Optimal information size using a fixed 25% relative risk reduction:** the effect threshold is not prespecified in the protocol and needs clinical agreement before it can inform imprecision.
- **SMD as a default continuous measure:** the protocol specifies MD for outcomes reported in common units; SMD is only appropriate where units/scales genuinely differ.
- **Automatic GRADE ratings:** reviewer judgements and consensus cannot be inferred by code.
- **Automatic pooling of composite stent dysfunction:** obstruction and migration are separately reported and could affect the same patient; the components are synthesized separately.
- **Replacement of the primary RR model by RD/common-effect estimates:** these are supplementary robustness/interpretation analyses only.

## Protocol inventory fix

The exported outcome inventory now shows the two eligible studies in the 90-day mortality model. It distinguishes the non-poolable combined obstruction/migration construct from the separately pooled stent-obstruction and stent-migration components (two studies each).
