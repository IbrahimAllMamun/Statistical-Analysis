# Reviewer 1: what is fixed, and what still needs a manual rewrite

Companion to `fix_reviewer1_issues.R`. For a guided, interactive version of everything below, with
draft responses you can copy, open `Reviewer1_response_explainer.html` in a browser. Numbers come from `fix_reviewer1_log.txt` and
`Reviewer1_corrected_tables.docx`. Re-run the script first if the data change:

```bash
cd "Project-9 ---" && Rscript Review/fix_reviewer1_issues.R
```

## A. Statistical and data issues (handled by the script)

| R1 § | Issue | Finding | Fix |
|---|---|---|---|
| 1 | Table 5 outcome mismatch | The code fits the right outcomes. The re-derived outcomes match `model_data.RDS` exactly. The submitted "practice" Table 5 is the **knowledge** model pasted under the wrong title: colorectal family history 0.53 (0.29–0.92) is the knowledge model. The true practice estimate is 0.84 (0.41–1.64). The reviewer's root cause #1 is the right one. | Revised Table 5 = knowledge, Table 6 = practice, both rebuilt from the raw data. |
| 8 | Column vs row % | Column % was printed. Example from the review: age ≤40, good prostate practice was printed as 59.1%; the true prevalence is 39/268 = 14.6%. | Revised Tables 3/4 show n/N (row %) with a Wilson 95% CI, and the footnote states the denominator. |
| 6 | Sparse data / separation | Before: EPV 6.0 (prostate practice) and 8.3 (colorectal practice). Age >60 colorectal practice was 0/7, so the OR was 0.00 with no CI. | Age collapsed to ≤40 vs >40. Practice models use Firth. Unadjusted (COR) and adjusted (AOR) estimates sit side by side. ML comparison in S2, EPV and fit in S1. |
| 7 | CI excludes 1 but p > 0.05 | gtsummary printed profile CIs next to Wald p-values. | Profile CI + likelihood-ratio p throughout; 0 inconsistencies remain. |
| 6 | Multicollinearity | Age vs years since graduation: 122 of 124 physicians 6–10 years after graduation are aged ≤40. | Age collapsed. Largest VIF is now 1.91. |
| 3 | Circularity (awareness in score and as predictor) | The predictor is the *general* awareness item. The score uses the *disease-specific* item. phi = −0.05 (prostate) and 0.08 (colorectal). | No change needed. The Methods should say they are different items. |

### Problems found that the reviewer did not raise. The authors must be told.
1. **Department misclassification (a coding bug in `data_clean.R`).** Biochemistry (8), Community
   Medicine (2) and Forensic Medicine (6) were coded as *clinical* because of label spelling and case
   mismatches. Observed non-clinical is 66, not 50. After imputation the count is 82, not 66.
   **On its own, this fix changes three colorectal-practice conclusions:**
   - clinical department becomes significant (AOR 2.08, 1.06–4.41, p = 0.033);
   - general awareness becomes significant (2.06, 1.01–4.63, p = 0.047);
   - >10 years since graduation is no longer significant (1.95, p = 0.071).
2. **Imputation is undisclosed.** Years since graduation (102 missing) and department (108 missing)
   were imputed with a single mice imputation. This must go in Methods. Complete-case results are in
   S3 (n = 245). Colorectal-practice awareness and department lose significance there. Prostate-practice
   awareness (3.45, p = 0.049) and colorectal 6–10 years (2.40, p = 0.031) hold, and personal history of cancer
   becomes significant for prostate practice (2.88, p = 0.035). Say so in Limitations.
3. **No hospital variable.** The reviewer's request to adjust for site is impossible until the
   client supplies a site identifier.
4. **54.7% vs 51.5% (§9).** 54.7% = 35/64, among the physicians whose relative's age at diagnosis
   was recorded (4 missing). Keep 54.7% but state n = 64.
5. `doc/models/pro_col_modformatted.docx` is an older formatted copy. Its "Table 7: Practice"
   colorectal columns duplicate the knowledge model. Do not reuse it.

### Revised headline results (adjusted, all p < 0.05)
- Prostate knowledge: perceived usefulness, AOR 2.01 (1.01–4.00). It was borderline (p = 0.055) before.
- Colorectal knowledge: family history, AOR 0.53 (0.30–0.92).
- Prostate practice (Firth): general awareness, AOR 4.21 (1.56–15.76). Previously 4.87 (1.69–20.70).
- Colorectal practice (Firth): 6–10 years since graduation, 3.32 (1.71–6.74); general awareness,
  2.06 (1.01–4.63); clinical department, 2.08 (1.06–4.41).
- Family history is **not** associated with either practice outcome (0.62 and 0.87).

### Statistical items not done (optional; tell the client)
Bootstrap coefficient stability, calibration plots and influence diagnostics,
continuous-score sensitivity models, a finer specialty grouping (department is 26% missing),
pooling over multiple imputations (currently a single completed dataset), and site adjustment (no variable).

## B. Prose-only issues: manual rewrite pass still needed

Do these **after** the numbers above are accepted, because most quote them. The manuscript text
for this paper is not in the repository: `Manuscript/` holds the breast/cervical manuscript and its
response letter. Ask the client for the prostate/colorectal manuscript file.

| R1 § | Item | Depends on new numbers? |
|---|---|---|
| 1, 10 | Re-attribute every Table 5 claim in the Abstract, Results, Discussion and Conclusion. Family history goes with **knowledge**, not practice. | Yes |
| 2 | Replace "knowledge → practice" with "general screening awareness → practice". Use "AOR" not "OR", and give 95% CIs in the Abstract. "Attitudes" becomes "perceived usefulness (single item)". | Yes |
| 2, 9 | One term per construct: colorectal (not colon); good (not optimal) practice; awareness ≠ knowledge ≠ proficiency ≠ expertise; years since graduation; perceived usefulness. | No |
| 3 | Methods 2.5: state cut-offs (prostate knowledge ≥2/4, colorectal knowledge ≥3/6, prostate practice ≥3/6, colorectal practice ≥2/4) and scoring rules (`Materials/Colon_Prostate_Scoring_Method.docx`). Add a questionnaire supplement, validation, pilot and reliability details (client must supply), and say why the instrument is in English. | Partly |
| 4 | Practice = self-reported recommendation and counselling. Prostate screening involves shared decision-making. Consider the reviewer's suggested title. | No |
| 5 | Sampling frame, response rate per site, flow diagram, definition of "non-clinical" (now 82 after the fix), "Northern Bangladesh" becomes "Rangpur". | Client data |
| 6 | Methods: a priori covariate set (no p-value screening), age grouping, Firth for practice, profile CI + LR p, imputation, VIF, model fit. Replace "determinants" with "factors associated with". | Yes |
| 7 | Mark wide CIs as imprecise; footnotes already say AOR. | Yes |
| 8 | Remove claims that prostate knowledge was "higher" or practice "lower" than colorectal (different scales). | No |
| 9 | 54.7% with n = 64 stated. Clarify the family-history definition and drop comparisons with disease-specific family-history literature. | No |
| 10 | Rewrite the Discussion: drop "confidence", institutional protocols and referral claims. Add the 13 listed limitations plus imputation, the department recoding and complete-case attenuation. Adapt the reviewer's template conclusion to the revised results (awareness → prostate practice; years since graduation, awareness and clinical department → colorectal practice). | Yes |
| 11 | STROBE checklist; Figure 1 caption (use `Figure1_revised_practice_models.png`); citation brackets "[11,14." and "[20.21]."; "World Health Organization" in ref 4; ref 27 to Vancouver style; justify the ACS 2018 and USPSTF 2018 standards; ethics number; CRediT (A. Saha, R. Islam); data deposition. Add refs: Heinze & Schemper 2002 (Firth), Peduzzi 1996 (EPV). | No |
