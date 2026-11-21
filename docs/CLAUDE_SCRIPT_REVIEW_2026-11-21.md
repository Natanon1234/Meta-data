# Review of supplied Claude analysis script — 21 November 2026

## Adopted

1. A supplementary estimator/CI sensitivity table comparing the registered REML + modified Hartung–Knapp primary model with unmodified HK, REML/Wald, DerSimonian–Laird/modified HK and common-effect inverse-variance methods. Each method reuses the same study-level effect sizes and variances. The primary estimate is unchanged.
2. An absolute-effects Summary-of-Findings table for the main binary outcomes, using crude aggregate ERCP event risk as the illustrative baseline and transforming pooled RR/CI to events per 1,000. The table discloses that the baseline is crude/unadjusted and that GRADE certainty remains to be assessed by independent reviewers.
3. A separate random-effects risk-difference sensitivity on the additive scale. This is supplementary and does not replace RR.
4. An exploratory optimal-information-size table assuming RR 0.75, 80% power and two-sided alpha 0.05 at the crude ERCP baseline risk. It is explicitly a planning diagnostic, not a protocol-specified or formal GRADE OIS calculation.

## Not adopted

- The SMD forest for operative time, blood loss and length of stay was not adopted because those outcomes use common units and the protocol specifies MD.
- The absolute-effect baseline is not represented as adjusted or standardized.
- The OIS calculation is not used to assign GRADE imprecision or certainty.
- Automatic package installation and output-directory deletion were not adopted; GitHub Actions remains the controlled execution environment.
- Claude pooled results are not copied as observations. The canonical pipeline recalculates estimates from source-level extraction records.

## Validation

The four supplementary tables are required by the final workflow validator and workbook sheet audit. Failure to produce them stops publication of the artifact. They do not modify primary effect estimands, strict outcome definitions or protocol eligibility.
