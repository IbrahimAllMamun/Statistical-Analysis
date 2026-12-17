# Reviewer 1 — Structured Comments on Manuscript
*(Prostate and Colorectal Cancer Screening: Knowledge and Practice Among Physicians, Rangpur, Bangladesh — Cross-Sectional Study, N=414)*

> Purpose of this file: this is the original Reviewer 1 feedback, reorganized and rewritten so an AI agent (or a human doing a rapid revision pass) can act on it directly — each issue has a **problem statement**, **evidence**, and **required action**, instead of being embedded in reviewer prose.

---

## 0. Overall Verdict

Not ready for publication. Core issue: **Table 5's stated outcome (screening *practice*) does not match its numbers, which align instead with the *knowledge* outcome.** This error cascades into Results, Discussion, and Conclusion. Additional issues: non-reproducible outcome definitions, likely overfit/sparse-data regression models, and conclusions that overstate what the measured constructs can support.

**Verdict for an agent:** Treat this as "major revision required," not a copyediting pass. Any automated correction must re-derive every regression table from the raw dataset before touching any prose.

---

## 1. CRITICAL — Table 5 Outcome Mislabeling (Highest Priority)

**Claim being checked:** Table 5 is labeled as a multivariable model of "good prostate and colorectal cancer **screening practice**."

**Evidence it's wrong:**
- Table 3 (knowledge data): family history present → 22 good / 46 poor colorectal knowledge; family history absent → 165 good / 181 poor. Unadjusted OR ≈ **0.52**.
- Table 5 (labeled "practice") reports an adjusted OR of **0.53** for the same family-history variable — matches the *knowledge* OR, not the practice OR.
- Table 4 (practice data): family history present → 14 good / 54 poor colorectal practice; absent → 77 good / 269 poor. Unadjusted OR ≈ **0.91** (non-significant) — this is what Table 5 *should* approximately match if it were really modeling practice, and it doesn't.
- Same mismatch pattern recurs for the prostate variables (general screening awareness in Table 5 tracks the knowledge outcome, not practice).

**Root cause (one of three, author must confirm which):**
1. Table 5 is actually the knowledge model, mislabeled, or
2. Correct model exists but wrong numbers were pasted in, or
3. The outcome variable was coded incorrectly during analysis.

**Required actions:**
- [ ] Re-run all four intended models from source data: prostate knowledge, colorectal knowledge, prostate practice, colorectal practice.
- [ ] Re-verify the dependent variable actually used in each regression call/script.
- [ ] Retitle/recreate Table 5 correctly.
- [ ] Propagate the fix through Abstract, Methods, Results, Discussion, Figure 1, Conclusion — every number tied to this outcome needs re-attribution.
- [ ] Supply full statistical syntax/model output as supplementary material so this is auditable going forward.

**Downstream impact flag:** Until this is fixed, nothing else in Results/Discussion that cites Table 5 can be trusted — treat as blocking.

---

## 2. Construct Confusion: "Awareness" Reported as "Knowledge"

**Problem:** Abstract says "Knowledge was linked to good prostate cancer practice" (OR = 4.87), but Table 6 shows the actual predictor is **general screening awareness** (AOR = 4.87, 95% CI 1.69–20.70) — not a validated knowledge score.

**Also flagged:**
- "OR" used where "AOR" (adjusted) is meant.
- Discussion relabels awareness as "proficiency" or "expertise" — these are not interchangeable constructs.
- Abstract calls a single binary item ("perceived usefulness") a measure of "positive attitudes" — one item ≠ an attitude scale.

**Required actions:**
- [ ] Either (a) swap in the actual disease-specific knowledge score as the predictor if that's the real research question, or (b) rewrite every "knowledge→practice" claim as "general screening awareness→practice."
- [ ] Standardize terminology across Abstract/Discussion/Conclusion: pick one term per construct (awareness vs. knowledge vs. proficiency vs. expertise) and use it consistently.
- [ ] Downgrade "attitudes" language to "perceived usefulness (single item)."

---

## 3. Non-Reproducible Instrument: Missing Questionnaire & Scoring Rules

**Problem:** Section 2.5 never states the numeric thresholds for "good" vs. "poor" knowledge/practice. No questionnaire or scoring supplement was submitted.

**Checklist of what must be supplied:**
- [ ] Full questionnaire, exact item wording (prostate + colorectal)
- [ ] Response options + correct-answer key
- [ ] Per-response scoring values
- [ ] Exact good/poor cutoff thresholds
- [ ] Handling rule for unanswered/multi-marked items
- [ ] Recall period for practice questions
- [ ] Whether pilot participants were folded into the final sample
- [ ] Number/expertise of content validators + validation method (quantitative indices preferred)
- [ ] Pilot sample size and resulting instrument changes
- [ ] Reliability statistics per scale
- [ ] Justification for using an English-language instrument in this population

**Additional structural flaw — circularity risk:**
"Screening awareness" is listed as a *component* of the knowledge score, but also used as an *independent predictor* in the same regression. If Table 5 really is a knowledge model (see §1), this is a part-whole circularity and must be removed or restructured.

---

## 4. Practice Measure May Not Reflect Actual Guideline-Concordant Screening

**Problem:** The "practice" score measures recommending/counseling/discussing — not tests ordered, referrals made, or completion rates. For **prostate cancer specifically**, this is a meaningful validity problem: PSA screening is preference-sensitive/shared-decision-making, so not recommending it isn't necessarily "poor practice."

**Clarifications required from authors:**
- [ ] Were questions restricted to screening-eligible, asymptomatic patients?
- [ ] What ages/risk categories were specified?
- [ ] Was "recommendation" distinguished from "shared decision-making"?
- [ ] Was there a defined recall window (e.g., 6–12 months)?
- [ ] Were respondents asked how often they even see eligible patients?
- [ ] Were low-opportunity specialties unfairly scored as "poor practice"?

**Suggested title fix (reviewer-proposed):**
> "Physicians' Knowledge and Self-Reported Screening Recommendation and Counseling Practices for Prostate and Colorectal Cancer in Three Tertiary Hospitals in Rangpur, Bangladesh: A Cross-Sectional Study"

---

## 5. Sampling Frame / Response Rate Underreported

**Missing information:**
- [ ] Total eligible physicians; number approached; number declined; incomplete returns
- [ ] Reasons for nonparticipation
- [ ] Per-hospital recruitment counts
- [ ] Whether multi-site physicians could be double-enrolled
- [ ] How the sampling frame was maintained across the 1-year collection window
- [ ] A participant-flow diagram
- [ ] Response rate, overall and by site

**Inconsistencies to resolve:**
- Methods say eligibility = involved in adult patient care, but Table 1 includes 66 physicians from "non-clinical" departments — define this term and reconcile with eligibility criteria.
- Oncology/radiotherapy physicians excluded (reasonable, but discuss impact on generalizability/knowledge levels in Limitations).
- All sites are in Rangpur — "Northern Bangladesh" in the title may overstate geographic coverage.

---

## 6. Regression Methodology — Overfitting / Sparse-Data Bias Risk

**Missing methodological disclosures:**
- [ ] Bivariable p-value threshold used for variable selection
- [ ] Significance threshold used for final models

**Core statistical problem:**
- Practice models: only 66 prostate events / 91 colorectal events, against ~11 parameters → roughly **6 events/parameter (prostate)** and **8 events/parameter (colorectal)** — both well below conventional adequacy thresholds (~10 EPV), risking overfitting, unstable CIs, inflated associations.
- Confirmed sparse-data failure: age 60+ group (n=7) has **zero** good colorectal practice cases → Table 6 reports AOR = 0.00 with no CI — a non-estimable, invalid result (likely complete/quasi-complete separation).

**Recommended fixes:**
- [ ] Prespecify a smaller, clinically justified predictor set (not purely bivariable-p-value-driven selection)
- [ ] Collapse sparse age categories
- [ ] Use penalized regression (e.g., Firth correction) for practice outcomes
- [ ] Bootstrap coefficient stability
- [ ] Report unadjusted AND adjusted estimates
- [ ] Sensitivity analysis using continuous/original score, not just dichotomized outcome
- [ ] Model diagnostics: calibration, influential points, multicollinearity

**Multicollinearity concern:** Age and years-since-graduation are likely highly correlated; professional designation relates to both but is dropped from the model without justification — address this.

**Other structural gaps:**
- [ ] Hospital site not adjusted for, despite 3-site recruitment — should be a fixed-effect covariate at minimum
- [ ] Specialty treated only as clinical/non-clinical binary — too coarse
- [ ] Replace "determinants" with "factors associated with" throughout (cross-sectional design can't establish causality/temporality)

---

## 7. Internal Inconsistencies in Reported Statistics

- Colorectal "perceived usefulness": AOR = 2.72, 95% CI 1.01–9.49, but reported p > 0.05 — **CI excludes 1.0 while p-value says non-significant**. Internally inconsistent; needs regeneration from the same model/method.
- AOR = 0.00 with no CI (age 60+, colorectal) — invalid, see §6.
- Table footnotes define "OR" while column headers say "AOR" — fix labeling.
- Very wide CIs (awareness, perceived usefulness) should be explicitly flagged as imprecise, not treated as confident estimates.

**Action:** Regenerate ALL point estimates/CIs/p-values from the final locked dataset in one pass to guarantee internal consistency.

---

## 8. Table 3 & 4 Percentage Denominator Is Wrong/Misleading

**Problem:** Percentages appear to be **column percentages** (share of all good-outcome cases with trait X) rather than **row/prevalence percentages** (share of trait-X group with good outcome).

**Concrete example:**
- Table 4 reports 39 physicians age ≤40 as "59.0%" of the good-prostate-practice column.
- Table 1 shows 268 physicians are age ≤40 total.
- True prevalence = 39/268 ≈ **14.6%**, not 59.0%.
- The reported 59.0% is actually: (39 good-practice-and-≤40) / (all good-practice physicians) — a different, less useful denominator.

**Required fix:**
- [ ] Recompute tables as: `n with good outcome / total in category (%)` — i.e., row/prevalence percentages
- [ ] State the denominator explicitly in table headers/footnotes
- [ ] Add: item-level responses, means/medians + distributions of raw scores, CIs around prevalence estimates, missing-data counts, unadjusted estimates with 95% CI, hospital- and specialty-level breakdowns
- [ ] Remove/qualify any claim that prostate knowledge was "higher" or practice "lower" than colorectal — the two scales use different items/thresholds and may not be comparable at all.

---

## 9. Numerical & Terminology Inconsistencies to Correct

- Results state 54.7% of affected relatives diagnosed age 45–55; Table 1 shows 35/68 = **51.5%**. Fix the text.
- Standardize terminology (pick one term each, use consistently):
  - "Colon cancer" vs. "colorectal cancer"
  - "Good practice" vs. "optimal practice"
  - "Awareness" vs. "knowledge" vs. "proficiency" vs. "expertise"
  - "Years since graduation" vs. "professional experience"
  - "Perceived usefulness" vs. "attitude"
- Family-history variable is ambiguous: unclear if it means first-degree relatives only, disease-specific (prostate vs. colorectal) history, or multiple relatives. **Do not compare this variable against disease-specific family-history literature** until this is clarified — current manuscript does this incorrectly.

---

## 10. Discussion/Conclusion Must Be Rewritten Post-Reanalysis

**Unsupported claims currently in the Discussion:**
- "Proficiency" described as main predictor of prostate practice → actually general screening awareness (Table 6).
- Family history interpreted as independent correlate of *practice* → Table 5 appears to model *knowledge* (see §1).
- Claims that longer tenure "increases confidence" — confidence was never measured.
- Institutional protocols/system support/referral patterns/earlier detection discussed as outcomes — none of these were actually assessed in this study.

**Limitations section — currently covers:** cross-sectional design, self-report, limited geographic generalizability.

**Must additionally add:**
- [ ] Nonresponse/selection bias
- [ ] Exclusion of oncology/radiotherapy physicians
- [ ] Possible double-counting of multi-site physicians
- [ ] No hospital-level adjustment
- [ ] Coarse specialty grouping
- [ ] Limited instrument validation
- [ ] Arbitrary dichotomization of short scores
- [ ] No measure of actual opportunity to counsel eligible patients
- [ ] Can't distinguish "appropriate non-screening" from "inadequate care"
- [ ] Sparse outcome events / overfitting risk
- [ ] Social-desirability bias
- [ ] No objective verification (records/referrals/orders)
- [ ] No disease-specific family-history data

**Reviewer-suggested revised conclusion (template):**
> "Among physicians at three tertiary hospitals in Rangpur, self-reported screening recommendation and counseling scores were low. General cancer-screening awareness was associated with the prostate practice outcome, while years since graduation was associated with the colorectal practice outcome. These exploratory associations should be interpreted cautiously because of measurement limitations, sparse outcome events, and the restricted tertiary-hospital sample."

---

## 11. Minor / Editorial Items (Checklist)

- [ ] Submit completed STROBE checklist; fully report participant flow, missing data, variable definitions, bias sources, model-building process
- [ ] Figure 1 caption: state which regression/table it represents, define all reference categories, explain omitted age-category estimates
- [ ] Use "AOR" consistently wherever adjusted estimates appear (text, tables, abbreviations key); include 95% CIs for all principal findings in the Abstract
- [ ] Fix citation bracket/punctuation errors: "[11,14." and "[20.21]."
- [ ] Correct "Word Health Organisation" → "World Health Organization" (Reference 4)
- [ ] Standardize reference formatting — Reference 27 is in APA style while most others are Vancouver-style; fix per journal requirements
- [ ] Justify use of 2018 ACS colorectal guideline + 2018 USPSTF prostate recommendation as scoring standards for Bangladeshi physicians; describe local adaptation process
- [ ] Reconcile ethics approval number across manuscript vs. scanned certificate — manuscript currently states "ERC-Rpme/2024/2339-C"
- [ ] Reconcile CRediT author-contribution statements between main manuscript and title page (specifically: Arnab Saha, Rakibul Islam — conceptualization role discrepancy)
- [ ] Consider depositing de-identified dataset + questionnaire + scoring key + data dictionary + analysis syntax in a public repository rather than "available by email request only"

---

## Suggested Agent Workflow for Revision

1. **Data/stats pass first** — rebuild all 4 regression models (prostate knowledge, colorectal knowledge, prostate practice, colorectal practice) from raw data; fix Table 3/4 percentage denominators; apply Firth correction or variable reduction to practice models; regenerate all AOR/CI/p-value triples together.
2. **Table/Figure pass** — rebuild Tables 3, 4, 5, 6 and Figure 1 with corrected outcomes, row percentages, and complete footnotes.
3. **Terminology normalization pass** — pick single terms for each construct (§2, §9) and find/replace consistently across Abstract/Methods/Results/Discussion/Conclusion.
4. **Prose rewrite pass** — Abstract, Discussion, Conclusion, Limitations, Title — only after steps 1–3 are locked, so prose matches corrected numbers.
5. **Documentation pass** — STROBE checklist, questionnaire/scoring supplement, ethics number reconciliation, CRediT reconciliation, reference formatting, dataset deposition.
