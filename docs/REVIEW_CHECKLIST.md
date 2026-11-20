# Publication-readiness review checklist

This checklist is deliberately separate from the automated quality gate. The program can verify reproducibility and internal consistency, but it cannot replace clinical review of the extracted source papers.

## Automated checks

- Tai_Analyze.R is the only executable entry point.
- All numbered modules under R/ are present and sourced in order.
- maindata.csv has the required columns and unique ES_number values.
- Strict CR-POPF pooling contains only explicit ISGPS/ISGPF grade B/C records.
- Strict major morbidity pooling contains only Clavien-Dindo III+ records.
- Primary mortality pooling contains only 30-day or 90-day mortality.
- Duplicate study contributions are not treated as independent within an exact pooling stratum.
- Double-zero and double-all-event binary tables are excluded.
- REML/Hartung-Knapp results have an independent metafor cross-check.
- The combined manuscript figure exists as PNG, vector PDF and 600-dpi TIFF.
- The master workbook is created.
- Executable Claude/Gemini R source is absent from the historical archive.
- 99_quality_gate.csv reports no hard failures.

## Statistical review

- Confirm that each primary pooled stratum represents a clinically meaningful common estimand.
- Review every study contributing to the primary CR-POPF, major-morbidity and mortality pools against the original paper.
- Confirm the intervention and comparator populations are genuinely comparable to the protocol population.
- Review derived values and median/IQR or median/range conversions.
- Review all Comparability_caution records.
- Review sparse pools (k < 3) and avoid overinterpretation.
- Review heterogeneity statistics in context; do not use I² as a mechanical pooling rule.
- Review leave-one-out analyses where available.
- Review publication-bias diagnostics only where the number of independent studies makes them meaningful.
- Confirm risk-of-bias assessments and GRADE judgements from the source papers rather than inferring them from aggregate results.

## Clinical and extraction review

- Verify endpoint definitions and grading systems against the source papers.
- Verify mortality follow-up windows.
- Verify whether multiple publications represent overlapping cohorts.
- Verify that randomized and observational evidence are not inadvertently combined.
- Verify that indirect evidence is labelled and excluded from the primary resected-PD estimand.
- Verify denominators and event counts for every primary study contribution.
- Verify that source snippets and locations support the extracted values.
- Resolve any remaining REVIEW flags before manuscript submission.

## Figure review

- Check axis labels, effect direction and reference line.
- Check that endpoint definitions are visible in the figure or legend.
- Check that pooled and individual-study estimates are visually distinguishable.
- Check that no incompatible endpoint is represented as one pooled estimate.
- Check journal font, dimensions, TIFF requirements and line-weight requirements.
- Confirm the figure matches the final manuscript table exactly.

The automated gate is a reproducibility safeguard, not a substitute for this final clinical/statistical review.
