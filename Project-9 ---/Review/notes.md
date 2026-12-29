# Reviewer 1: what is fixed, and what still needs a manual rewrite

**Internal analyst record.** The explainer (`Reviewer1_response_explainer.html`) and the tables
(`Reviewer1_corrected_tables.docx`) cover only what Reviewer 1 raised. This file also keeps the points the
reviewer did not raise. The data behind every revised table are in `Final_Dataset.xlsx` (imputed data).
Numbers come from `fix_reviewer1_log.txt`. Re-run the script if the data change:

```bash
cd "Project-9 ---" && Rscript Review/fix_reviewer1_issues.R
```

## A. Statistical and data issues (handled by the script)

| R1 § | Issue | Finding | Fix |
|---|---|---|---|
| 1 | Table 5 outcome mismatch | The code fits the right outcomes. The re-derived outcomes match `model_data.RDS` exactly. The submitted "practice" Table 5 is the **knowledge** model pasted under the wrong title: colorectal family history 0.53 (0.29–0.92) is the knowledge model. The true practice estimate is 0.84 (0.41–1.64). The reviewer's root cause #1 is the right one. | Revised Table 5 = knowledge, Table 6 = practice, both rebuilt from the raw data. |
| 8 | Column vs row % | Column % was printed. Example from the review: age ≤40, good prostate practice was printed as "59.0" (39/66 = 59.1%, rounded to a whole number); the true prevalence is 39/268 = 14.6%. | Revised Tables 3/4 show n/N (row %) with a Wilson 95% CI, and the footnote states the denominator. They also carry bivariable p-values from the tests the Methods name (Pearson, or Fisher when an expected count is < 5). |
| 6 | Sparse data / separation | Before: EPV 6.0 (prostate practice) and 8.3 (colorectal practice). Age >60 colorectal practice was 0/7, so the OR was 0.00 with no CI. | Age collapsed to ≤40 vs >40. Practice models use Firth. Unadjusted (COR) and adjusted (AOR) estimates sit side by side. EPV and fit in S1; score items in S2. |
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
2. **Imputation is not described in the manuscript.** Years since graduation (102 missing) and
   department (108 missing) were imputed with a single mice imputation. The imputed data are the main
   data, and the docx and explainer do not mention it. Reviewer 1 asks for missing-data counts
   (§8, §11), so the authors must decide how to answer. Complete-case results (n = 245) are in the log
   only: four of the six significant associations lose significance there (usefulness and prostate
   knowledge; family history and colorectal knowledge; awareness and clinical department with
   colorectal practice). Prostate-practice awareness (3.45, p = 0.049) and colorectal 6–10 years
   (2.40, p = 0.031) hold.
3. **No hospital variable.** The reviewer's request to adjust for site is impossible until the
   client supplies a site identifier.
4. **54.7% vs 51.5% (§9).** 54.7% = 35/64, among the physicians whose relative's age at diagnosis
   was recorded (4 missing). The text is right; **Table 1 is wrong**: it prints 14 relatives aged <45,
   the data have 10, so the 4 missing ages were counted as <45. Revised Table 1 fixes it. Keep 54.7%
   and state n = 64.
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

### Check against the submitted manuscript (`Submitted_Manuscript.pdf`, the copy Reviewer 1 read)
Done on 22 December 2026 with the previous version of the script (commit d7b3845, Section 5b), which
typed in every printed table value and compared it with the data.

- **What reproduces:** all 44 printed estimates in Tables 5–6 (AOR, CI, p) and all 152 counts in
  Tables 3–4. Tables 1–2 match except one row. So every "submitted" value in the comparisons is
  exactly what the reviewer saw, and every quotation in the review matches the PDF.
- **Problems the reviewer did not raise:**
  - **Table 1, relative's age at diagnosis.** It printed 14 relatives aged <45; the data have 10,
    plus 4 with no age recorded (see item 4 above).
  - **Table 1, imputed values shown as recorded.** Department (66/348) and years since graduation
    (122/124/168) appear with no missing category. They include 108 and 102 imputed values, and
    department also includes the 16 misclassified physicians. Recorded values: non-clinical 66,
    clinical 240, not recorded 108; years since graduation 90/95/127, not recorded 102.
  - **Bivariable p-values (Tables 3–4).**
    - 25 of 32 are chi-square with Yates' correction (R's default), not the Pearson/Fisher the
      Methods state.
    - Fisher was never used.
    - 6 match no standard test. For example, colorectal knowledge × perceived usefulness is printed
      0.090; the data give 0.043 (Pearson) and 0.046 (Fisher).
    - With the department fix, department × colorectal practice gives p = 0.036 (printed 0.330).
    - **→ p-values added to revised Tables 3–4.**
  - **Methods 2.5, colorectal knowledge.** Described as 5 items (0–5); it has 6 (0–6).
  - **Blank values in the PDF.**
    - Methods 2.5 and 2.8: the cut-off values, the bivariable selection threshold and α are blank;
      so are two p-values in the Discussion. These were probably equation objects lost in conversion.
    - The cut-offs used are ≥50% of the maximum score. "Modified Bloom's" usually means 60% or 80%.
  - **Practice "excluding personal screening behavior", yet the prostate practice score includes
    "do DRE or PSA as screening test".** The scoring document reads this item as "underwent", but
    38 of 150 female physicians said yes. Ask the authors what the item asked.
  - **Software.** The Methods name SPSS 27, but the tables came from R (profile-likelihood CIs).
  - **Covariates.**
    - The Methods describe selection by bivariable p, but all four models use the same eight
      covariates.
    - Professional designation is listed as an independent variable but is in no model. It overlaps
      with age (Cramér's V = 0.60).
  - **Table titles.** The Results call Table 5 a "sociodemographic" model and Table 6 a "knowledge
    and perception" model. The covariates are identical; the outcome differs.
  - **Discussion.**
    - It quotes the knowledge-model usefulness AORs (1.96, 1.91) as practice results.
    - It says awareness is not associated with practice, which contradicts Table 6.
  - **Prostate practice prevalence:** 16.0% in the Abstract vs 15.9% in the Discussion. Use 15.9%.
  - **Figure 1:**
    - the axis says "Odds ratio";
    - the label "Percieved Usefullness" is misspelt;
    - the age rows are missing.
  - **Ethics number.** The manuscript prints "ERC-**Rpme**/2024/2339-C"; the certificate reads
    "ERC-**Rpmc**/2024/2339-C", dated 24/09/2024 and valid one year. Data collection ran to December
    2025, so confirm an extension.
  - **CRediT.** The main document and the submission system give Arnab Saha and Rakibul Islam no
    Conceptualization role; the title page does.
  - **Age labels.** "51–60" and "≥60" overlap at 60 (the data mean >60).

## B. Prose-only issues: manual rewrite pass still needed

Do these **after** the numbers above are accepted, because most quote them. The manuscript is
`Review/Submitted_Manuscript.pdf` (the copy Reviewer 1 read); only a PDF is available, so the edits
go into the authors' Word file.

| R1 § | Item | Depends on new numbers? |
|---|---|---|
| 1, 10 | Re-attribute every Table 5 claim in the Abstract, Results, Discussion and Conclusion. Family history goes with **knowledge**, not practice. | Yes |
| 2 | Replace "knowledge → practice" with "general screening awareness → practice". Use "AOR" not "OR", and give 95% CIs in the Abstract. "Attitudes" becomes "perceived usefulness (single item)". | Yes |
| 2, 9 | One term per construct: colorectal (not colon); good (not optimal) practice; awareness ≠ knowledge ≠ proficiency ≠ expertise; years since graduation; perceived usefulness. | No |
| 3 | Methods 2.5: type the cut-offs as plain text (prostate knowledge ≥2/4, colorectal knowledge ≥3/6, prostate practice ≥3/6, colorectal practice ≥2/4; ≥50% of maximum); colorectal knowledge has **six** items, not five; justify the 50% threshold or drop "modified Bloom's"; scoring rules (`Materials/Colon_Prostate_Scoring_Method.docx`). Add a questionnaire supplement, validation, pilot and reliability details (client must supply), and say why the instrument is in English. | Partly |
| 4 | Practice = self-reported recommendation and counselling. Prostate screening involves shared decision-making. Consider the reviewer's suggested title. Say what "do DRE or PSA as screening test" asked (performing it, or undergoing it); the Methods currently say practice excludes personal behaviour. | Client |
| 5 | Sampling frame, response rate per site, flow diagram, definition of "non-clinical" (now 82 after the fix), "Northern Bangladesh" becomes "Rangpur". | Client data |
| 6 | Methods 2.8: software is R (not SPSS); a priori covariate set (no p-value screening; why designation is left out), age grouping, Firth for practice, profile CI + LR p, Pearson/Fisher for Tables 3–4, imputation, VIF, model fit, α = 0.05 as plain text. Replace "determinants" with "factors associated with". Results: quote the recomputed bivariable p-values; retitle Tables 5–6 by outcome. | Yes |
| 7 | Mark wide CIs as imprecise; footnotes already say AOR. | Yes |
| 8 | Remove claims that prostate knowledge was "higher" or practice "lower" than colorectal (different scales). | No |
| 9 | 54.7% with n = 64 stated; replace Table 1 with revised Table 1; 15.9% (not 16.0%) for prostate practice. Clarify the family-history definition and drop comparisons with disease-specific family-history literature. | No |
| 10 | Rewrite the Discussion: drop "confidence", institutional protocols and referral claims. Add the 13 listed limitations plus imputation, the department recoding and complete-case attenuation. Adapt the reviewer's template conclusion to the revised results (awareness → prostate practice; years since graduation, awareness and clinical department → colorectal practice). | Yes |
| 11 | STROBE checklist; Figure 1 caption (use `Figure1_revised_practice_models.png`); citation brackets "[11,14." and "[20.21]."; "World Health Organization" in ref 4; ref 27 to Vancouver style; justify the ACS 2018 and USPSTF 2018 standards; ethics number is ERC-Rpmc/2024/2339-C (manuscript has "Rpme") and the one-year approval from 24/09/2024 must cover data collection to Dec 2025; CRediT (A. Saha, R. Islam: main document and submission system omit Conceptualization, title page includes it); data deposition. Add refs: Heinze & Schemper 2002 (Firth), Peduzzi 1996 (EPV). | No |

## C. Data query for the authors (not raised by the reviewer)
Self-reported cancer type and sex do not always agree (Table 2, `personal_cancer_type`): some men report
cervical or ovarian cancer, and some women report prostate cancer. Values are left as entered. They do not
affect Tables 1 or 3–6, which use only the yes/no answer.
