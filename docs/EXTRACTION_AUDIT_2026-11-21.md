# Extraction audit and source-verification notes — 21 November 2026

## Scope

This audit checked the source-table consistency of the 122 original rows in `maindata.csv`. Three separate stent-migration rows were added (Janet ITT and per-protocol; Belfil unmatched). It is not a substitute for independent dual-reviewer extraction.

## Confirmed corrections

| Study / ES | Correction | Basis |
|---|---|---|
| Janet 2023 / 64–65 | DGE denominators: PP 20/43 vs 51/111; ITT 14/27 vs 57/127. | Reproduces printed percentages; grade not stated, broad sensitivity only. |
| Janet 2023 / 67 | Label corrected from Ampulla adenoma to Bleeding. | Source table row label and verbatim snippet say Bleeding. |
| Janet 2023 / 70–71 | Mortality classified as 90-day. | The Methods specify postoperative complications (grades I–V) until day 90 and postoperative morbidity before discharge or within 90 days; the postoperative death rows sit within this outcome set. PP text/table percentage discrepancy is retained. |
| Janet 2023 / 72–73 | Obstruction only: PP 1/44 vs 10/110; ITT 1/28 vs 10/126. | Migration no longer added to obstruction; potential patient overlap is unknown. |
| Janet 2023 / 74–75 | ERCP pancreatitis denominator corrected to PP 110 and ITT 126. | Reproduces percentages. |
| Janet 2023 / 76–77 | PP endoscopic complications ERCP N=110; ITT 39/128 retained. | The thesis Table 5 percentage 40.0% conflicts with the final journal abstract (30.5%); 39/128=30.5% retained from the final published paper, discrepancy noted. |
| Janet 2023 / 78–81 | ERCP technical-success N=111 PP, 127 ITT; clinical-success N=98 PP, 114 ITT. | Reproduces percentages. |
| Janet 2023 / 82 | PP postoperative LOS ERCP denominator corrected to 112. | PP group size, not ITT 128. |
| Janet 2023 / 110–111 | Cholangitis/sepsis ERCP N=110 PP and 126 ITT. | Reproduces percentages. |
| Janet 2023 / 123–124 (new) | Migration: PP 0/44 vs 7/110; ITT 0/28 vs 7/126. | ERCP denominators derived from corresponding table-level available-case stent-event denominators. |
| Belfil 2026 / 92–94 | Biliary leak, DGE and bleeding relabelled as grade unspecified. | Source table does not state B/C threshold. Broad secondary sensitivity only. |
| Belfil 2026 / 98 | Obstruction corrected to 0/32 vs 3/78. | Excludes separate migration events. |
| Belfil 2026 / 125 (new) | Migration extracted as 0/32 vs 2/78. | Separate Table 4 outcome; not combined with obstruction. |
| Fritzsche 2025 / 20 | Unmatched R0 denominator corrected to 38 and 798. | Derived from 15 (39.5%) and 443 (55.5%); Table 2 footnote states percentages exclude missing values. |
| Fritzsche 2025 / 37–39 | Hospital LOS sample sizes corrected to 40/121 matched and 40/863 unmatched. | Table 3 footnote explicitly gives outcome-specific denominators; previous full-arm assumptions were incorrect. |

## Stent dysfunction

Stent obstruction and migration are pooled separately because summing the separate table rows could double-count patients. Main stent-obstruction and migration comparisons use Janet per-protocol and Belfil unmatched cohorts; Janet ITT is kept for sensitivity. Janet migration denominators are derived and should be confirmed with authors.

## Additional papers not meeting V1.0.1 eligibility

- Gaujoux et al. 2021: single-arm EUS-CDS surgical series, no ERCP comparator; possible overlap with the later Janet French intergroup cohort.
- Fabbri et al. 2019: small EUS-CDS-to-PPPD series after failed ERCP, no comparator arm.
- Tyberg et al. 2023: mixed drainage routes and mixed operations; CDS-specific Whipple outcomes not separable.
- Okuno et al. 2025: EUS-HGS rather than EUS-CDS.
- Chen et al. 2023 ELEMENT: only 6 EUS and 4 ERCP PD subgroup patients; ERCP arm below the minimum of five.
- Bang et al. 2018: very small surgical subgroup with inadequate extractable postoperative counts.
- Anderloni et al. 2026: a separable PD subgroup with at least five per arm and perioperative outcomes is not provided in the main report; obtain supplementary data/authors before addition.

## Remaining queries

1. Janet 2023 discrepancy: ITT endoscopic complications 39 (40.0%) in Table 5 vs 39/128 (30.5%) in abstract/text.
2. Janet 2023 discrepancy: postoperative mortality text and table percentages differ; obtain mortality denominator/window confirmation.
3. Confirm Janet per-protocol and ITT migration denominators from source supplements.
4. Ask Janet and Belfil author groups whether patient cohorts overlap at French centres during the overlapping recruitment period.
5. Obtain outcome-specific n/SD for continuous outcomes where assumed or converted.
6. Complete independent dual-reviewer risk-of-bias and GRADE assessments.

## Primary Janet source

Janet J et al. *Pancreatoduodenectomy Following Preoperative Biliary Drainage Using Endoscopic Ultrasound-Guided Choledochoduodenostomy Versus a Transpapillary Stent: A Multicenter Comparative Cohort Study of the ACHBT-FRENCH-SFED Intergroup*. Ann Surg Oncol. 2023;30(8):5036–5046. DOI: 10.1245/s10434-023-13466-8. Tables 4–8 and Methods.


## Additional original-source checks

- Janet 2023 thesis Methods (PDF pp. 92–93) state that post-PD complications (Clavien–Dindo grades I–V) were followed until day 90 and define postoperative morbidity as complications before discharge or within 90 days. Accordingly, the postoperative-death rows are assigned a 90-day window.
- The thesis Table 5 prints 39 (40.0%) for ITT endoscopic complications, but the final published article abstract reports 30.5% for the same 39 first-cannulation events in the 128-patient group. The extraction retains 39/128 and logs the thesis/final-paper discrepancy.
- Fritzsche 2025 Table 3 footnote explicitly states outcome-specific LOS Ns: unmatched EUS-CDS 40, ERCP 863; matched ERCP 121 (matched EUS-CDS also 40 based on the reported non-missing cohort). These replace full-arm assumptions in ES 37–39.


The grade-unspecified Belfil row label “Biliary leak” is included in the broad biliary leak/fistula sensitivity through an explicit “biliary leak” source-label match; it is not moved into a strict B/C pool.


The strict 90-day mortality model is now supported by two eligible independent observational cohorts (Janet 2023 and Belfil 2026) and is shown as a pooled model in the primary focused forest. The mixed-follow-up mortality sensitivity remains a separate three-cohort analysis; Fritzsche in-hospital mortality is not included in the strict 90-day model.


## Analysis enhancements adopted from the Claude script review

The current canonical pipeline retains its existing study overview, outcome-by-study availability matrix, record-level eligibility and data-quality audits, independent leave-one-out analyses (when k>=3), prediction intervals (when k>=3), REML/Hartung-Knapp primary models, DL sensitivity, metafor cross-checks, and funnel-plot/formal-test threshold of ten studies. New supplementary exports now add: (1) comparison of modified-HK primary inference with unmodified HK, Wald, DL/Wald and common-effect estimates; (2) random-effects risk differences per 1,000 with ad hoc HK intervals and no continuity correction; and (3) a main-outcome absolute-effects summary with GRADE left unrated.

The Claude script's 25% relative-risk-reduction optimal-information-size assumption was deliberately not adopted because the registered protocol does not specify that minimally important effect. It requires a clinical decision before it is used to judge GRADE imprecision. The current GRADE template remains for two-reviewer completion.

## Protocol inventory correction

The protocol outcome inventory now reports the two-cohort 90-day mortality pool and separates stent obstruction and stent migration. The combined recurrent-obstruction/stent-dysfunction composite remains unpooled because patient-level overlap between the separately reported components is unknown.
