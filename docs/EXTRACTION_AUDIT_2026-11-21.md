# Extraction audit and source-verification notes — 21 November 2026

## Scope

This audit covers the 122 original source records in `maindata.csv`, with row-level checks focused on the comparative studies contributing quantitative data and on records with ambiguous grades, derived denominators, or composites. It is not a second independent dual-reviewer extraction; all source discrepancies must still be checked by the review team.

## Confirmed corrections made to the extraction

| Study / ES | Correction | Rationale |
|---|---|---|
| Janet 2023 / 64–65 | DGE denominators corrected to 20/43 vs 51/111 (PP) and 14/27 vs 57/127 (ITT). | These denominators reproduce the published 46.5%, 45.9%, 51.9%, and 44.9% available-case percentages. DGE grade is not stated. |
| Janet 2023 / 67 | Outcome relabelled from “Ampulla adenoma” to “Bleeding”. | The Table 5/6 source row and verbatim extraction snippet are Bleeding. |
| Janet 2023 / 70–71 | Mortality follow-up classified as 90 days. | The source methods define postoperative complications as occurring before discharge or within 90 days; deaths are included in the postoperative outcomes table. The PP mortality percentage in text (9.9%) conflicts with Table 8 (4/43=9.3%); the table count/denominator is retained with a caveat. |
| Janet 2023 / 74–75 | ERCP pancreatitis denominators corrected to 110 (PP) and 126 (ITT). | Derived from the printed event counts and percentages. |
| Janet 2023 / 76 | PP ERCP endoscopic-complication denominator corrected to 110. | 34/110 reproduces 30.9%. The ITT source prints 39 (40.0%) in Table 5, whereas the article abstract/text report 39/128 (30.5%); 39/128 is retained and flagged. |
| Janet 2023 / 78–81 | Technical-success denominators corrected to 111 (PP) and 127 (ITT); clinical-success denominators corrected to 98 (PP) and 114 (ITT). | These reproduce the printed outcome percentages. |
| Janet 2023 / 82 | PP ERCP LOS denominator corrected from 128 to 112. | Table 8 is the PP dataset (All-Stent n=112; All-LAMS n=44), not ITT. Outcome-specific n was not printed and full PP arm n is used with caution. |
| Janet 2023 / 110–111 | ERCP cholangitis/sepsis denominators corrected to 110 (PP) and 126 (ITT). | These reproduce the printed outcome percentages. |
| Janet 2023 / 72–73, 123–124 | Stent obstruction separated from migration; migration rows kept descriptive. | The source lists obstruction and migration separately. Their counts must not be added without evidence that the same patients could not experience both. ITT obstruction/migration denominators are not uniquely recoverable from rounded percentages. |
| Belfil 2026 / 92–94 | Biliary leak, delayed gastric emptying, and postoperative bleeding relabelled as grade unspecified. | The outcomes table does not report the claimed grade B/C threshold. These records remain broad-definition sensitivity outcomes only. |
| Belfil 2026 / 98, 125 | Stent obstruction and migration separated. | The table reports obstruction (0 vs 3) and migration (0 vs 2) as separate components; no composite is reconstructed. |
| Fritzsche 2025 / 20 | Unmatched R0 denominators corrected to 38 and 798. | Derived from 15 (39.5%) and 443 (55.5%), not the full arm sizes 42 and 895. |

## Records retained but not quantitatively pooled

- Janet ITT stent obstruction and both Janet stent-migration records: rounded percentages do not identify a unique denominator, so they remain descriptive pending author confirmation.
- Belfil stent migration: one comparative study only; retained descriptively.
- GRADE-uncertain Janet/Belfil fistula and postoperative event rows remain in broad sensitivity lanes rather than strict grade B/C pools.
- Fritzsche matched surgical-site infection remains excluded because source event counts and printed effect estimate are internally inconsistent.
- Chen ELEMENT and Bang 2018 retain the documented surgical-subgroup data limitations and minimum-arm restrictions.
- Anderloni 2026 RCT has a reported pancreaticoduodenectomy rate but no extractable comparative perioperative outcome table in the accessible main report; request the supplement or subgroup data from authors before adding it.

## Literature candidates not meeting the full comparative eligibility criteria

- Fabbri et al. 2019: five EUS-CDS-to-PPPD cases after failed ERCP; no ERCP comparator arm, so non-comparative case series exclusion.
- Gaujoux et al. 2021: EUS-CDS followed by pancreatoduodenectomy ACHBT–SFED single-arm series; no ERCP comparison. It shares the same collaborative network and some hospitals/authors with Janet 2023, so it should not be counted as a separate independent comparative cohort.
- Tyberg et al. 2023: mixed EUS drainage routes (CDS, HGS, rendezvous) and mixed hepatobiliary operations; CDS-only Whipple outcomes are not separable in the report.
- Okuno et al. 2025: EUS-HGS rather than EUS-CDS; wrong intervention.
- Ghoneem et al. 2024: comparative EUS-CDS/ERCP drainage cohort in unresectable/palliative malignant obstruction; wrong surgical population.
- Chen et al. 2023 ELEMENT: only a very small pancreaticoduodenectomy subgroup (6 vs 4) and no extractable comparative main surgical morbidity counts; ERCP arm is below the protocol minimum.
- Bang et al. 2018: only five PD patients per arm; postoperative outcomes are not numerically reported.

## Independence warning

Janet 2023 and Belfil 2026 are both French multicentre cohorts, and their recruitment periods overlap (Janet 2015–2022; Belfil report 2016–2023). Belfil includes Marseille and Clermont-Ferrand sites; Janet's network includes Clermont-Ferrand, while the two papers do not provide patient-level cross-cohort de-duplication in the available reports. This does not prove overlap, but it is a material possibility. Contact both author groups to confirm whether any patients from Hôpital Estaing/Clermont-Ferrand or other common participating centres were shared. Until clarified, present a sensitivity analysis excluding one cohort from the other, and avoid claiming three independent French/Dutch comparative datasets without qualification.

## Items still needing human/source resolution

1. Obtain the full source tables/records and author confirmation for the Janet ITT endoscopic-complication percentage and the PP mortality percentage discrepancy.
2. Confirm whether Janet 2023 and Belfil 2026 have overlapping Clermont-Ferrand patients or any other shared center-period population.
3. Obtain patient-level overlap information for stent obstruction and migration if a composite is desired.
4. Obtain outcome-specific sample sizes and original SDs for continuous variables where the paper only reports medians/IQRs or bootstrap CIs.
5. Complete two-reviewer risk-of-bias and GRADE assessments with consensus.

## Primary data source checked for Janet rows

Janet J. *Duodénopancréatectomie céphalique après drainage biliaire préopératoire par CPRE versus anastomose cholédoco-bulbaire endoscopique: étude de cohorte comparative multicentrique de l'ACHBT, FRENCH, SFED*. Université de Limoges thesis, 2022. Tables 5–8 and Methods section; the thesis underlies the subsequently published cohort. DOI for the published cohort: 10.1245/s10434-023-13466-8.
