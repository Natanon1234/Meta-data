# EUS-CDS versus ERCP: abstract forest plots

> Archived analysis. Its plotting script was removed because `Tai_Analyze.R` supersedes it; the script remains in Git history.

The plotting script reads two curated, auditable inputs: `plot_data_binary.csv` and `plot_data_continuous.csv`. They were transformed from the supplied version-2 extract, retaining only selected `POOL` contributions suitable for the two abstract figures. The prepared files preserve each source effect-size ID and source URL.

## The two figures

1. **Clinical outcomes:** clinically relevant POPF (grade B/C), major morbidity (Clavien–Dindo III+), any postoperative complication, and postoperative mortality.
2. **Continuous perioperative/process outcomes:** operative time, intraoperative blood loss, time from drainage to surgery (no neoadjuvant therapy), and postoperative length of stay.

The script recomputes binary risk ratios from events and denominators; supplied effect estimates are not copied into the models. Continuous mean differences are calculated from the analysis means, SDs, and sample sizes. Each outcome is analysed separately using REML random effects and Hartung–Knapp inference. There is no overall pooled estimate across different outcomes.

The figures follow the supplied BCG-style forest layout: study rows, alternating shading, a null reference line, and one outcome-specific pooled diamond. The script also creates `Graphical_Abstract_OnePage`, a single landscape abstract page with the clinical forest plot as the main visual, a compact perioperative summary, and a prominent plain-language conclusion. The one-page abstract is the recommended figure for an abstract or presentation; the two larger standalone forest plots remain available for supplementary use. For adverse binary outcomes, RR < 1 favours EUS-CDS and RR > 1 favours ERCP. For lower-is-better continuous outcomes, a negative mean difference (EUS-CDS minus ERCP) favours EUS-CDS; for time from drainage to surgery, the sign indicates a shorter or longer interval and should not automatically be interpreted as a clinical benefit. PDF, high-resolution PNG, and TIFF versions are created in `simple_metafor/figures/`.

## Data decisions and limitations

- Nine binary and nine continuous study contributions are included. Sensitivity, descriptive, indirect, non-poolable, and single-study entries are not silently mixed into the figures.
- The Janet mortality row uses an outcome denominator of 43 (4/43), as stated in its source comment, rather than the 44-person as-treated arm total.
- Any-postoperative-complication follow-up differs (Fritzsche up to 30 days; Janet through day 90). Mortality is a mixed-window sensitivity outcome: Fritzsche in-hospital, Janet window not explicitly stated, and Belfil 90-day.
- Belfil major morbidity includes grade V deaths. All binary results are crude observational comparisons, not adjusted causal effects.
- Continuous medians/IQRs were converted to means/SDs. Fritzsche length-of-stay SD was reconstructed from a 95% CI, with outcome-specific n=40/121. Janet's as-treated postoperative length-of-stay ERCP denominator is 112, not the 128-person ITT cohort. Belfil outcome-specific Ns were not reported, so arm Ns are assumed for operative time, blood loss, and length of stay. The length-of-stay pool is exploratory.
- R0 resection is excluded because the Fritzsche row's stored denominator (15/42 vs 51/126) gives RR 0.882, not the supplied 0.913; the source comment instead refers to denominators 38/118. With that unresolved and only one other cohort, a pooled estimate is not appropriate.
- Stent dysfunction is excluded because the source composites add obstruction and migration, with unknown patient-level overlap and potential double counting.
- Technical and clinical success are excluded from pooled abstracts because analysis sets/definitions differ (ITT, per-attempt, and as-treated) and some denominators are derived or inconsistent.
- Each endpoint has only two or three cohorts. Wide intervals and non-significant p-values do not demonstrate equivalence or non-inferiority. Nominal p-values are not adjusted for multiple outcomes.

## Suggested abstract conclusion

No clear difference was detected between EUS-CDS and ERCP in the selected postoperative or perioperative outcomes. The evidence is small and imprecise; these findings do not establish equivalence or non-inferiority and should not be interpreted as adjusted causal effects.
