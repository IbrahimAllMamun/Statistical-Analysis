# =============================================================================
# Project 9 -- Prostate & colorectal cancer screening KAP among physicians
#              (Rangpur, Bangladesh; N = 414)
# fix_reviewer1_issues.R : statistical / data fixes for Reviewer 1
# -----------------------------------------------------------------------------
# Run from the project folder (paths are relative to it):
#   cd "Project-9 ---" && Rscript Review/fix_reviewer1_issues.R
#
# DATA SOURCES
#   Data/Knownledge_data2.dta  raw questionnaire data (414 x 58). Every score in
#                              this script is re-derived from this file.
#   Data/model_data.RDS        the locked analysis dataset behind the submitted
#                              tables (written by data_clean.R). It is used for
#                              only two things: (i) to reproduce the submitted
#                              Tables 3-6 exactly, so the changes can be
#                              computed rather than typed in, and (ii) to reuse
#                              its imputed values for the 102 missing "years
#                              since graduation" and 108 missing "department"
#                              entries (see decision 4).
#
# OUTPUTS (all written to Review/; no existing file is modified)
#   Reviewer1_corrected_tables.docx   cover page with the key changes, revised
#                                     Tables 3-6 and Figure 1, Supplementary
#                                     S1-S3, and "changes vs submitted"
#                                     Table 1 (revised), Appendices A-C (A: AORs,
#                                     B: manuscript check, C: percentages)
#   Reviewer1_response_explainer.html interactive walk-through of every
#                                     comment, the evidence, the fix and a draft
#                                     response; built from
#                                     reviewer1_explainer_template.html with
#                                     this run's numbers injected (Section 13)
#   reviewer1_model_changes.csv       every submitted OR next to its revised value
#   reviewer1_percentage_changes.csv  submitted column % vs revised row %
#   Figure1_revised_practice_models.png  replaces the practice forest plot
#   fix_reviewer1_log.txt             running log: checks, counts, flags
#   (notes.md, written by hand, lists the prose-only items still to rewrite)
#
# WHAT WAS WRONG, AND THE DECISIONS TAKEN HERE
#   R1 §1  Table 5 outcome mislabelled. The analysis code (tables.Rmd) fits the
#          four models with the right outcomes. The submitted "practice" Table 5
#          reproduces the *knowledge* model to the last digit (colorectal family
#          history OR 0.53, 0.29-0.92), and Table 6 is the practice model. So
#          the cause is option 1 in the reviewer's list: the knowledge model was
#          pasted under a practice title. Section 5 shows this, and Section 4
#          checks that the outcomes re-derived from the raw data match the
#          locked dataset exactly.
#          (A second paste error sits in doc/models/pro_col_modformatted.docx:
#          its "Table 7: Practice" colorectal columns are a copy of the
#          colorectal knowledge columns.)
#   R1 §8  Tables 3/4 printed column percentages. They now print row
#          (prevalence) percentages, n good / N in category, with Wilson 95% CIs.
#   R1 §6  Sparse data. Practice models had 66 (prostate) and 91 (colorectal)
#          events against 11 parameters, and no physician aged 60+ had good
#          colorectal practice (n = 7), so ML gave OR = 0.00 with no CI. Fixes:
#          (a) age collapsed to <=40 vs >40 years, as in the companion
#              breast/cervical revision. The 51-60 (n = 35) and 60+ (n = 7)
#              groups are sparse, and age overlaps with years since
#              graduation (122 of 124 physicians 6-10 years after graduation
#              are aged <=40);
#          (b) practice models fitted with Firth's penalized likelihood
#              (Heinze & Schemper 2002); ML fits kept in Table S2 for comparison;
#          (c) unadjusted (crude) and adjusted ORs reported side by side.
#          The knowledge models have 160 and 187 events (EPV about 18-21) and
#          stay ML.
#   R1 §7  "CI excludes 1 but p > 0.05" (colorectal perceived usefulness
#          2.72, 1.01-9.49, p = 0.072). gtsummary printed profile-likelihood CIs
#          next to Wald p-values. Every CI and p-value here comes from the same
#          (penalized) likelihood: profile CIs and likelihood-ratio p-values, so
#          the two always agree.
#
# DATA PROBLEMS FOUND DURING THE RE-DERIVATION (not raised by the reviewer)
#   4. DEPARTMENT MISCLASSIFICATION. data_clean.R lists non-clinical
#      departments as "Biochemistry", "Community medicine" and "Forensic
#      medicine", but the .dta labels are "Biochemstry", "Community Medicine"
#      and "Forensic Medicine". Those 16 physicians (8 + 2 + 6) were coded
#      "Clinical". Observed non-clinical is really 66, not 50. They are
#      reclassified here. The 108 rows with missing department keep their
#      imputed value from the locked dataset. Re-running mice would also
#      change the graduation-year imputations, and every submitted count
#      would then move for a reason unrelated to the reviewer. Table S3 is a
#      complete-case sensitivity analysis that uses no imputed values.
#   5. IMPUTATION IS UNDISCLOSED. Years since graduation and department were
#      imputed (mice, single completed dataset, imputation 5 of 5) before every
#      table. The manuscript does not say so.
#   6. NO HOSPITAL VARIABLE. Reviewer 1 asks for adjustment for hospital site,
#      but the dataset holds no site identifier, so this cannot be done until
#      the client supplies one.
#   7. 54.7% vs 51.5% (R1 §9). The manuscript's 54.7% is 35/64, i.e. among the
#      64 physicians whose relative's age at diagnosis was recorded (4 of 68
#      missing). The submitted Table 1 is what is wrong: it prints 14 relatives
#      aged <45, but the data have 10, so the 4 missing ages were counted as
#      <45 (which made the 45-55 row 35/68 = 51.5%). The text stays; Table 1
#      is rebuilt (revised Table 1) with a "not recorded" row.
#
# CHECK AGAINST THE SUBMITTED MANUSCRIPT (Review/Submitted_Manuscript.pdf, the
# copy Reviewer 1 read; Section 5b)
#   - All 44 printed estimates in Tables 5-6 (AOR, CI, p) and all 152 counts in
#     Tables 3-4 are reproduced, so the "submitted" column of every comparison
#     here is what the reviewer saw.
#   - Problems in that copy that the reviewer did not raise, each listed in
#     Appendix B of the docx and on the explainer page: Table 1 relative's age
#     (item 7) and imputed values printed as observed; colorectal knowledge
#     described as 5 items (it has 6); "practice excludes personal behaviour"
#     although the prostate practice score contains "do DRE or PSA"; cut-offs,
#     selection threshold and alpha blank in the PDF; SPSS named, R used;
#     bivariable p-values from Yates-corrected chi-square, and 8 of them
#     (awareness, usefulness) not reproducible at all; ethics number "Rpme"
#     vs "Rpmc" on the certificate, and a one-year approval from 24/09/2024
#     against data collected to December 2025.
#   - New outputs because of it: revised Table 1, bivariable p-values (Pearson
#     or Fisher, as the Methods state) in revised Tables 3-4, Appendix B.
#
# NOT DONE HERE (listed in notes.md): bootstrap stability, calibration plots,
# continuous-score sensitivity models, hospital adjustment (no variable), finer
# specialty grouping (department is 26% missing), and every prose change.
#
# Firth fits use a self-contained implementation (Section 6) so the script runs
# without logistf. It maximises the same penalized likelihood as
# logistf::logistf and reports the same profile-penalized-likelihood CIs and
# penalized LR p-values. Section 8 cross-checks it against logistf and/or
# brglm2 (AS_mean = Firth) when either is installed; the run logged here agreed
# with brglm2 to 1e-7 on the log-OR scale. Section 8 also refits with the
# submitted department coding, to show which changes come from that fix alone.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(stringr)
  library(haven)
  library(flextable)
  library(officer)
  library(ggplot2)
})
select <- dplyr::select

out_dir <- "Review"
stopifnot(dir.exists(out_dir), file.exists("Data/Knownledge_data2.dta"))

# Running log
log_file <- file.path(out_dir, "fix_reviewer1_log.txt")
log_lines <- character()
logmsg <- function(...) {
  txt <- paste0(...)
  cat(txt, "\n")
  log_lines <<- c(log_lines, txt)
}
logmsg("fix_reviewer1_issues.R run on ", format(Sys.time(), "%Y-%m-%d %H:%M"),
       " (", R.version.string, ")")

# Windows locks files open in Word or Excel: warn instead of aborting.
safe_write <- function(expr, target) {
  tryCatch({ expr; logmsg("  wrote ", target) },
           error = function(e) logmsg("  WARNING: could not write ", target,
                                      " (open in another program?): ",
                                      conditionMessage(e)))
}

fmt_p <- function(p) ifelse(is.na(p), "",
                     ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
fmt_or <- function(x) {
  case_when(is.na(x)        ~ "",
            !is.finite(x) & x > 0 ~ ">1000",
            x > 1000        ~ ">1000",
            x < 0.001       ~ "<0.001",
            TRUE            ~ sprintf("%.2f", x))
}
fmt_ci <- function(est, lo, hi) ifelse(is.na(est), "",
  paste0(fmt_or(est), " (", fmt_or(lo), "\u2013", fmt_or(hi), ")"))


# -----------------------------------------------------------------------------
# 1. Read raw data
# -----------------------------------------------------------------------------
raw <- read_dta("Data/Knownledge_data2.dta")
logmsg("\n# 1. Raw data: ", nrow(raw), " rows x ", ncol(raw), " columns")

yn <- function(x) as.numeric(zap_labels(x))     # 1 = yes, 2 = no in every item
dept_lab <- as.character(as_factor(raw$dept))


# -----------------------------------------------------------------------------
# 2. Re-derive knowledge / practice scores from the raw items
#    Rules = Materials/Colon_Prostate_Scoring_Method.docx (identical to
#    data_clean.R). An interval item scores 0 when blank (behaviour not
#    reported), and a blank "age to start" scores 0.
# -----------------------------------------------------------------------------
pt <- function(cond) as.integer(!is.na(cond) & cond)

scores <- tibble(
  know_prostate_score =
    pt(yn(raw$know_prost_scrn) == 1) + pt(raw$ageproscs >= 50) +
    pt(raw$interproscs %in% 1)       + pt(yn(raw$att_prost_scrn) == 1),
  prac_prostate_score =
    pt(yn(raw$do_dre_psa) == 1)        + pt(raw$interpsadre %in% c(1, 2)) +
    pt(yn(raw$pros_scrn_family) == 1)  + pt(raw$iprosf %in% c(1, 2)) +
    pt(yn(raw$pros_scrn_patient) == 1) + pt(raw$interprospt %in% c(1, 2)),
  know_colon_score =
    pt(yn(raw$know_colon_ca) == 1)  + pt(raw$age_colon_ca >= 45) +
    pt(raw$intecolocas %in% 3)      + pt(yn(raw$do_colonoscopy) == 1) +
    pt(raw$intercolonos %in% 3)     + pt(yn(raw$att_colon_ca) == 1),
  prac_colon_score =
    pt(yn(raw$colon_scrn_family) == 1)  + pt(raw$intercolonfamil %in% 3) +
    pt(yn(raw$colon_scrn_patient) == 1) + pt(raw$intercolonspt %in% 3)
)

# Cut-offs, as in data_clean.R: prostate knowledge >=2/4, colorectal knowledge
# >=3/6, prostate practice >=3/6, colorectal practice >=2/4.
gp <- function(x, cut) factor(ifelse(x >= cut, "Good", "Poor"), levels = c("Poor", "Good"))
outcomes <- scores %>% transmute(
  know_prostate = gp(know_prostate_score, 2),
  know_colon    = gp(know_colon_score,    3),
  prac_prostate = gp(prac_prostate_score, 3),
  prac_colon    = gp(prac_colon_score,    2)
)
outcome_info <- tribble(
  ~outcome,        ~label,                          ~domain,     ~cancer,
  "know_prostate", "Good prostate cancer screening knowledge",  "Knowledge", "Prostate",
  "know_colon",    "Good colorectal cancer screening knowledge","Knowledge", "Colorectal",
  "prac_prostate", "Good prostate cancer screening practice",   "Practice",  "Prostate",
  "prac_colon",    "Good colorectal cancer screening practice", "Practice",  "Colorectal"
)
logmsg("\n# 2. Outcomes re-derived from raw items (no missing values in any item)")
for (o in outcome_info$outcome)
  logmsg(sprintf("  %-14s good = %3d / 414 (%.1f%%)", o, sum(outcomes[[o]] == "Good"),
                 100 * mean(outcomes[[o]] == "Good")))


# -----------------------------------------------------------------------------
# 3. Covariates from raw (before imputation)
# -----------------------------------------------------------------------------
# Correct spellings, as stored in the .dta value labels (see header item 4).
non_clinical_correct <- c("Anatomy", "Physiology", "Biochemstry", "Community Medicine",
                          "Forensic Medicine", "Pharmacology", "Pathology", "Microbiology")
# The list data_clean.R actually used (three entries never match).
non_clinical_submitted <- c("Anatomy", "Physiology", "Biochemistry", "Community medicine",
                            "Forensic medicine", "Pharmacology", "Pathology", "Microbiology")

cov_raw <- tibble(
  age_years   = as.numeric(raw$age),
  age4        = cut(raw$age, c(-Inf, 40, 50, 60, Inf),
                    labels = c("<=40", "41-50", "51-60", "60+")),
  Sex         = factor(ifelse(yn(raw$Sex) == 1, "Male", "Female"), levels = c("Male", "Female")),
  Family      = factor(ifelse(yn(raw$Family) == 1, "Yes", "No"), levels = c("No", "Yes")),
  dx_self_cancer = factor(ifelse(yn(raw$dx_self_cancer) == 1, "Yes", "No"), levels = c("No", "Yes")),
  know_ca_scrn   = factor(ifelse(yn(raw$know_ca_scrn) == 1, "Yes", "No"), levels = c("No", "Yes")),
  att_ca_scrn    = factor(ifelse(yn(raw$att_ca_scrn) == 1, "Yes", "No"), levels = c("No", "Yes")),
  dgrad_obs   = cut(raw$dgraduation, c(-Inf, 5, 10, Inf), labels = c("<6", "6-10", ">10")),
  dept_obs_correct   = factor(ifelse(is.na(dept_lab), NA,
                         ifelse(dept_lab %in% non_clinical_correct, "Non-clinical", "Clinical")),
                         levels = c("Non-clinical", "Clinical")),
  dept_obs_submitted = factor(ifelse(is.na(dept_lab), NA,
                         ifelse(dept_lab %in% non_clinical_submitted, "Non-clinical", "Clinical")),
                         levels = c("Non-clinical", "Clinical"))
)

logmsg("\n# 3. Department coding check (observed rows, n = ", sum(!is.na(dept_lab)), ")")
mis <- table(dept_lab[cov_raw$dept_obs_correct != cov_raw$dept_obs_submitted &
                        !is.na(dept_lab)])
logmsg("  Non-clinical as submitted: ", sum(cov_raw$dept_obs_submitted == "Non-clinical", na.rm = TRUE),
       "; correctly classified: ", sum(cov_raw$dept_obs_correct == "Non-clinical", na.rm = TRUE))
logmsg("  FLAG: misclassified as Clinical in data_clean.R: ",
       paste0(names(mis), " (", mis, ")", collapse = ", "))
logmsg("  Missing before imputation: years since graduation ", sum(is.na(raw$dgraduation)),
       ", department ", sum(is.na(raw$dept)))


# -----------------------------------------------------------------------------
# 4. Verify against the locked dataset, then build the revised analysis data
# -----------------------------------------------------------------------------
locked <- readRDS("Data/model_data.RDS")
logmsg("\n# 4. Verification against Data/model_data.RDS (", nrow(locked), " rows)")

chk <- function(name, a, b) {
  ok <- identical(as.character(a), as.character(b))
  logmsg(sprintf("  %-46s %s", name, if (ok) "identical" else
    paste0("MISMATCH in ", sum(as.character(a) != as.character(b), na.rm = TRUE), " rows")))
  ok
}
ok <- c(
  chk("know_prostate (raw re-derivation vs locked)", outcomes$know_prostate, locked$know_prostate),
  chk("know_colon",    outcomes$know_colon,    locked$know_colon),
  chk("prac_prostate", outcomes$prac_prostate, locked$prac_prostate),
  chk("prac_colon",    outcomes$prac_colon,    locked$prac_colon),
  chk("age group (row alignment)", cov_raw$age4, locked$age),
  chk("sex", cov_raw$Sex, locked$Sex),
  chk("family history", cov_raw$Family, locked$Family),
  chk("graduation group, observed rows",
      cov_raw$dgrad_obs[!is.na(cov_raw$dgrad_obs)],
      locked$dgraduation[!is.na(cov_raw$dgrad_obs)]),
  chk("department (submitted coding), observed rows",
      str_replace(cov_raw$dept_obs_submitted[!is.na(dept_lab)], "Non-clinical", "Non Clinical"),
      locked$dept[!is.na(dept_lab)])
)
if (!all(ok)) stop("Raw re-derivation does not reproduce the locked dataset; stop and inspect.")
logmsg("  => the outcome variables used in every submitted model are the correct ones;",
       " the Table 5 problem is a labelling/pasting error, not a coding error.")

locked_dept <- factor(str_replace(as.character(locked$dept), "Non Clinical", "Non-clinical"),
                      levels = c("Non-clinical", "Clinical"))

an <- bind_cols(cov_raw, outcomes) %>%
  mutate(
    imputed_dgrad = is.na(dgrad_obs),
    imputed_dept  = is.na(dept_obs_correct),
    dgraduation   = factor(ifelse(imputed_dgrad, as.character(locked$dgraduation),
                                  as.character(dgrad_obs)), levels = c("<6", "6-10", ">10")),
    dept          = factor(ifelse(imputed_dept, as.character(locked_dept),
                                  as.character(dept_obs_correct)),
                           levels = c("Non-clinical", "Clinical")),
    age2          = factor(ifelse(age4 == "<=40", "<=40", ">40"), levels = c("<=40", ">40"))
  )
logmsg("  Revised analysis data: department Non-clinical/Clinical = ",
       paste(table(an$dept), collapse = "/"), " (locked: ",
       paste(table(locked$dept), collapse = "/"), "); ",
       sum(an$dept != locked_dept), " rows changed")

logmsg("  Age x years since graduation (why age is collapsed):")
tab_ag <- table(an$age4, an$dgraduation)
for (r in rownames(tab_ag)) logmsg(sprintf("    %-6s %s", r, paste(sprintf("%4d", tab_ag[r, ]), collapse = "")))

# Circularity check (R1 §3): the general awareness predictor vs the
# disease-specific awareness item inside each knowledge score.
phi <- function(a, b) cor(as.numeric(a == "Yes" | a == 1), as.numeric(b == 1))
logmsg("  Circularity check: phi(general awareness predictor, prostate awareness item) = ",
       sprintf("%.2f", phi(an$know_ca_scrn, yn(raw$know_prost_scrn))),
       "; colorectal = ", sprintf("%.2f", phi(an$know_ca_scrn, yn(raw$know_colon_ca))),
       ". The predictor is a different item from the score component, and the",
       " correlation is weak.")

# R1 §9 / header item 7
n_age_rel <- sum(!is.na(raw$agecancer))
n_4555    <- sum(raw$agecancer >= 45 & raw$agecancer <= 55, na.rm = TRUE)
logmsg(sprintf("  Relative's age at diagnosis 45-55: %d/%d = %.1f%% (non-missing); %d/68 = %.1f%%",
               n_4555, n_age_rel, 100 * n_4555 / n_age_rel, n_4555, 100 * n_4555 / 68))


# -----------------------------------------------------------------------------
# 5. Reproduce the submitted models exactly (original specification)
#    glm on the locked data, 4 age groups; profile CI + Wald p, as gtsummary did
# -----------------------------------------------------------------------------
logmsg("\n# 5. Reproducing the submitted Tables 5 and 6")
covs_orig <- "age + Sex + Family + dgraduation + dx_self_cancer + know_ca_scrn + att_ca_scrn + dept"
locked_mod <- locked %>% mutate(across(c(Family, dx_self_cancer, know_ca_scrn, att_ca_scrn),
                                       ~ relevel(factor(.x), ref = "No")))

orig_fit <- map_dfr(outcome_info$outcome, function(o) {
  m  <- suppressWarnings(glm(as.formula(paste(o, "~", covs_orig)), data = locked_mod,
                             family = binomial))
  ci <- suppressMessages(suppressWarnings(confint(m)))
  sm <- summary(m)$coefficients
  tibble(outcome = o, term = rownames(sm)[-1],
         or = exp(sm[-1, 1]), lo = exp(ci[-1, 1]), hi = exp(ci[-1, 2]),
         p_wald = sm[-1, 4])
})
show <- function(o, t) with(filter(orig_fit, outcome == o, term == t),
                            sprintf("%s (%s-%s), Wald p = %.3f", fmt_or(or), fmt_or(lo), fmt_or(hi), p_wald))
logmsg("  colorectal KNOWLEDGE, family history: ", show("know_colon", "FamilyYes"),
       "  <- printed in the manuscript as Table 5 'practice'")
logmsg("  colorectal PRACTICE,  family history: ", show("prac_colon", "FamilyYes"),
       "  <- what a practice Table 5 should have shown")
logmsg("  prostate PRACTICE, general awareness: ", show("prac_prostate", "know_ca_scrnYes"),
       "  (manuscript Table 6: 4.87, 1.69-20.70)")
logmsg("  colorectal PRACTICE, perceived usefulness: ", show("prac_colon", "att_ca_scrnYes"),
       "  (profile CI excludes 1 while Wald p > 0.05: R1 §7)")
logmsg("  colorectal PRACTICE, age 60+: ", show("prac_colon", "age60+"),
       "  (separation: 0/7 good practice)")

# Unadjusted ORs the reviewer computed by hand (R1 §1)
crude2x2 <- function(o) {
  t <- table(an$Family, an[[o]])
  (t["Yes", "Good"] / t["Yes", "Poor"]) / (t["No", "Good"] / t["No", "Poor"])
}
logmsg(sprintf("  Reviewer's hand check: crude OR family history, colorectal knowledge = %.2f, practice = %.2f",
               crude2x2("know_colon"), crude2x2("prac_colon")))


# -----------------------------------------------------------------------------
# 5b. Check against the manuscript the reviewer actually read
#     Review/Submitted_Manuscript.pdf (Health Science Reports, initial
#     submission). The printed values below are typed from that PDF; everything
#     they are compared with is computed. Tolerances allow for the printed
#     rounding only (2 decimals; 3 significant figures above 10; p >= 0.1 to
#     one decimal, as gtsummary prints them).
# -----------------------------------------------------------------------------
logmsg("\n# 5b. Check against the submitted manuscript (Review/Submitted_Manuscript.pdf)")
ms_terms <- c("age41-50", "age51-60", "age60+", "SexFemale", "FamilyYes", "dgraduation6-10",
              "dgraduation>10", "dx_self_cancerYes", "know_ca_scrnYes", "att_ca_scrnYes", "deptClinical")
# Printed Tables 5 (knowledge model, titled "practice") and 6 (practice model):
# AOR, lower, upper, p, in the order of ms_terms.
ms_printed <- list(
  know_prostate = list(c(1.42,1.13,1.57,0.79,0.60,1.41,1.17,1.34,1.02,1.96,1.29),
                       c(0.79,0.50,0.30,0.51,0.34,0.83,0.67,0.62,0.57,0.99,0.74),
                       c(2.56,2.59,11.80,1.22,1.03,2.42,2.04,3.05,1.79,3.92,2.24),
                       c("0.200","0.800","0.600","0.300","0.061","0.200","0.600","0.500",">0.900","0.055","0.400")),
  know_colon    = list(c(0.82,0.79,0.49,0.78,0.53,0.93,0.86,0.80,1.43,1.91,1.39),
                       c(0.46,0.34,0.07,0.50,0.29,0.55,0.50,0.36,0.82,0.94,0.80),
                       c(1.45,1.78,2.54,1.19,0.92,1.58,1.49,1.72,2.55,4.10,2.46),
                       c("0.500","0.600","0.400","0.300","0.027","0.800","0.600","0.600","0.200","0.083","0.200")),
  prac_prostate = list(c(1.31,1.50,1.12,1.15,0.57,1.99,1.55,2.28,4.87,1.40,1.40),
                       c(0.58,0.49,0.05,0.64,0.23,0.94,0.70,0.92,1.69,0.51,0.66),
                       c(2.94,4.26,8.97,2.06,1.25,4.34,3.50,5.32,20.70,4.96,3.29),
                       c("0.500","0.500",">0.900","0.600","0.200","0.076","0.300","0.063","0.010","0.500","0.400")),
  prac_colon    = list(c(1.28,1.32,0.00,1.47,0.84,3.72,2.15,1.67,2.02,2.72,1.64),
                       c(0.61,0.47,NA,0.88,0.41,1.89,1.03,0.70,0.96,1.01,0.81),
                       c(2.66,3.49,NA,2.45,1.64,7.65,4.63,3.80,4.66,9.49,3.58),
                       c("0.500","0.600",">0.900","0.140","0.600","<0.001","0.044","0.200","0.078","0.072","0.200")))
num_ok <- function(printed, x) ifelse(is.na(printed), is.na(x) | !is.finite(x) | x > 1000 | x < 0.001,
                                      abs(printed - x) <= ifelse(printed >= 10, 0.05, 0.005) + 1e-9)
p_ok <- function(printed, p) {
  v <- suppressWarnings(as.numeric(printed))
  ifelse(printed == "<0.001", p < 0.001, ifelse(printed == ">0.900", p > 0.9,
         abs(v - p) <= ifelse(v >= 0.1, 0.05, 0.0005) + 1e-9))
}
ms_est <- imap_dfr(ms_printed, function(v, o) {
  fit <- filter(orig_fit, outcome == o)[match(ms_terms, filter(orig_fit, outcome == o)$term), ]
  tibble(outcome = o, term = ms_terms, or_pr = v[[1]], lo_pr = v[[2]], hi_pr = v[[3]], p_pr = v[[4]],
         ok = num_ok(v[[1]], fit$or) & (num_ok(v[[2]], fit$lo) | is.na(v[[2]])) &
              (num_ok(v[[3]], fit$hi) | is.na(v[[3]])) & p_ok(v[[4]], fit$p_wald))
})
logmsg(sprintf("  Printed Tables 5-6: %d of %d estimates (AOR, CI and p) reproduced by the submitted specification",
               sum(ms_est$ok), nrow(ms_est)))
if (any(!ms_est$ok)) logmsg("  FLAG: not reproduced: ",
                            paste(ms_est$outcome[!ms_est$ok], ms_est$term[!ms_est$ok], collapse = "; "))

# Printed Tables 3-4: good and poor counts, in the manuscript's row order
# (age 4 groups; male, female; non-clinical, clinical; family yes, no;
# previous cancer yes, no; graduation <6, 6-10, >10; awareness yes, no;
# usefulness yes, no) and the printed bivariable p-values.
ms_vars <- c("age", "Sex", "dept", "Family", "dx_self_cancer", "dgraduation", "know_ca_scrn", "att_ca_scrn")
ms_lvls <- list(age = c("<=40", "41-50", "51-60", "60+"), Sex = c("Male", "Female"),
                dept = c("Non Clinical", "Clinical"), Family = c("Yes", "No"), dx_self_cancer = c("Yes", "No"),
                dgraduation = c("<6", "6-10", ">10"), know_ca_scrn = c("Yes", "No"), att_ca_scrn = c("Yes", "No"))
ms_counts <- list(
  know_prostate = list(good = c(158,70,21,5, 169,85, 36,218, 35,219, 22,232, 69,78,107, 213,41, 235,19),
                       poor = c(110,34,14,2, 95,65, 30,130, 33,127, 11,149, 53,46,61, 134,26, 139,21),
                       p = c("0.470","0.170","0.271","0.090","0.640","0.428",">0.900","0.070")),
  know_colon    = list(good = c(127,44,14,2, 124,63, 25,162, 22,165, 12,175, 59,58,70, 162,25, 175,12),
                       poor = c(141,60,21,5, 140,87, 41,186, 46,181, 21,206, 63,66,98, 185,42, 199,28),
                       p = c("0.566","0.382","0.245","0.029","0.380","0.481","0.140","0.090")),
  prac_prostate = list(good = c(39,19,7,1, 41,25, 9,57, 8,58, 9,57, 14,22,30, 63,3, 62,4),
                       poor = c(229,85,28,6, 223,125, 57,291, 60,288, 24,324, 108,102,138, 284,64, 312,36),
                       p = c("0.741","0.870","0.708","0.396","0.108","0.276","0.004","0.450")),
  prac_colon    = list(good = c(59,24,8,0, 52,39, 11,80, 14,77, 10,81, 15,38,38, 82,9, 87,4),
                       poor = c(209,80,27,7, 212,111, 55,268, 54,269, 23,300, 107,86,130, 265,58, 287,36),
                       p = c("0.560","0.172","0.330","0.886","0.325","0.002","0.081","0.060")))
locked_counts <- function(o, what) unlist(map(ms_vars, function(v) {
  t <- table(factor(as.character(locked[[v]]), levels = ms_lvls[[v]]), locked[[o]])
  t[, if (what == "good") "Good" else "Poor"]
}), use.names = FALSE)
n_cnt <- 0; n_cnt_ok <- 0
for (o in names(ms_counts)) for (w in c("good", "poor")) {
  n_cnt <- n_cnt + length(ms_counts[[o]][[w]])
  n_cnt_ok <- n_cnt_ok + sum(ms_counts[[o]][[w]] == locked_counts(o, w))
}
logmsg(sprintf("  Printed Tables 3-4: %d of %d counts match the locked dataset", n_cnt_ok, n_cnt))

# Which test produced the printed bivariable p-values? R's chisq.test default
# (Yates continuity correction on 2x2 tables) vs Pearson vs Fisher.
biv_p <- function(data, o, v, test) {
  t <- table(data[[v]], data[[o]])
  switch(test,
         yates   = suppressWarnings(chisq.test(t)$p.value),
         pearson = suppressWarnings(chisq.test(t, correct = FALSE)$p.value),
         fisher  = fisher.test(t)$p.value)
}
ms_biv <- imap_dfr(ms_counts, function(v, o) tibble(
  outcome = o, var = ms_vars, printed = v$p,
  yates   = map_dbl(ms_vars, ~ biv_p(locked, o, .x, "yates")),
  pearson = map_dbl(ms_vars, ~ biv_p(locked, o, .x, "pearson")),
  fisher  = map_dbl(ms_vars, ~ biv_p(locked, o, .x, "fisher"))) %>%
  mutate(pr = suppressWarnings(as.numeric(printed)),
         ok_yates = ifelse(printed == ">0.900", yates > 0.9, abs(pr - yates) < 0.0015),
         ok_any   = ok_yates | ifelse(printed == ">0.900", pearson > 0.9 | fisher > 0.9,
                                      abs(pr - pearson) < 0.0015 | abs(pr - fisher) < 0.0015)))
logmsg(sprintf("  Printed bivariable p-values: %d of %d reproduce as chisq.test() with Yates' correction (R's default);",
               sum(ms_biv$ok_yates), nrow(ms_biv)),
       " Methods say 'Pearson chi-square or Fisher exact'")
for (i in which(!ms_biv$ok_any))
  logmsg(sprintf("    FLAG: %s x %s printed %s; Yates %.3f, Pearson %.3f, Fisher %.3f (no standard test gives the printed value)",
                 ms_biv$outcome[i], ms_biv$var[i], ms_biv$printed[i], ms_biv$yates[i], ms_biv$pearson[i], ms_biv$fisher[i]))

# Printed Table 1 vs the data. Department and years since graduation are
# printed without a missing category: they are the imputed values (and the
# department figure carries the 16 misclassified physicians).
desig <- as.character(as_factor(raw$post))
desig3 <- factor(case_when(desig %in% c("Professor", "Associate Professor") ~ "Senior",
                           desig %in% c("Assistant Professor", "Consulttant", "Consultant") ~ "Mid-level",
                           !is.na(desig) ~ "Junior"), levels = c("Senior", "Mid-level", "Junior"))
rel_age3 <- cut(raw$agecancer, c(-Inf, 44.999, 55, Inf), labels = c("<45", "45-55", ">55"))
t1_check <- tribble(
  ~row,                                   ~printed,          ~data,
  "Age <=40/41-50/51-60/>60",             "268/104/35/7",    paste(table(cov_raw$age4), collapse = "/"),
  "Male/female",                          "264/150",         paste(table(cov_raw$Sex), collapse = "/"),
  "Family history yes",                   "68",              as.character(sum(cov_raw$Family == "Yes")),
  "Relative's age <45/45-55/>55",         "14/35/19",        paste(table(rel_age3), collapse = "/"),
  "Department non-clinical/clinical",     "66/348",          paste(table(locked$dept), collapse = "/"),
  "Designation senior/mid/junior",        "59/86/269",       paste(table(desig3), collapse = "/"),
  "Graduation <6/6-10/>10",               "122/124/168",     paste(table(locked$dgraduation), collapse = "/"),
  "Previous cancer / awareness / useful", "33/347/374",      paste(sum(cov_raw$dx_self_cancer == "Yes"),
                                                                   sum(cov_raw$know_ca_scrn == "Yes"),
                                                                   sum(cov_raw$att_ca_scrn == "Yes"), sep = "/")) %>%
  mutate(match = printed == data)
logmsg("  Printed Tables 1-2 vs data (department and graduation compared with the imputed, locked values):")
for (i in seq_len(nrow(t1_check)))
  logmsg(sprintf("    %-38s printed %-13s data %-13s %s", t1_check$row[i], t1_check$printed[i],
                 t1_check$data[i], if (t1_check$match[i]) "ok" else "MISMATCH"))
n_rel_na <- sum(cov_raw$Family == "Yes" & is.na(raw$agecancer))
logmsg(sprintf("  FLAG: Table 1 prints 14 relatives aged <45; the data have %d, plus %d with no age recorded.",
               sum(rel_age3 == "<45", na.rm = TRUE), n_rel_na),
       " The missing ages were counted as <45. The Results' 54.7% (35/64) is the correct figure.")
logmsg("  FLAG: Methods 2.5 describe colorectal knowledge as 5 items (0-5); the score uses 6 items (0-6),",
       " including colonoscopy/stool test and its interval.")
logmsg("  FLAG: Methods 2.5 say practice excludes personal screening behaviour, but the prostate practice score",
       " includes 'do DRE or PSA as screening test' (scoring document: 'underwent'); ",
       sum(cov_raw$Sex == "Female" & yn(raw$do_dre_psa) == 1, na.rm = TRUE), " of ",
       sum(cov_raw$Sex == "Female"), " female physicians answered yes.")
logmsg("  FLAG: cut-offs (2.5), the selection threshold and alpha (2.8) are blank in the submitted PDF;",
       " Methods name SPSS 27, but the tables come from R (glm + profile CIs, chisq.test).")
logmsg("  FLAG: ethics number printed 'ERC-Rpme/2024/2339-C'; certificate reads 'ERC-Rpmc/2024/2339-C'",
       " (24/09/2024, one year), while data collection ran January-December 2025.")


# -----------------------------------------------------------------------------
# 6. Logistic regression engine: ML or Firth, profile CIs, LR p-values
#    Penalized log-likelihood l*(b) = l(b) + 0.5 log|X'WX|  (Firth 1993).
#    Constrained fits (one coefficient held fixed) maximise the same full
#    penalized likelihood over the other coefficients, as logistf does, so the
#    CIs and p-values here match logistf's defaults (profile penalized
#    likelihood CI; penalized likelihood-ratio test).
# -----------------------------------------------------------------------------
log1pexp <- function(x) ifelse(x > 35, x, log1p(exp(x)))

pen_loglik <- function(b, X, y, firth) {
  eta <- drop(X %*% b); p <- plogis(eta); w <- p * (1 - p)
  ll <- sum(y * eta - log1pexp(eta))
  if (firth) ll <- ll + 0.5 * as.numeric(determinant(crossprod(X * sqrt(w)))$modulus)
  ll
}

fit_lr <- function(X, y, firth = TRUE, fix_idx = NULL, fix_val = NULL, start = NULL,
                   maxit = 200, tol = 1e-9) {
  k <- ncol(X)
  b <- if (is.null(start)) rep(0, k) else start
  if (!is.null(fix_idx)) b[fix_idx] <- fix_val
  free <- setdiff(seq_len(k), fix_idx)
  ll <- pen_loglik(b, X, y, firth)
  for (it in seq_len(maxit)) {
    p  <- plogis(drop(X %*% b)); w <- p * (1 - p)
    XW <- X * sqrt(w)
    I  <- crossprod(XW)
    resid <- y - p
    if (firth) {
      h <- rowSums((XW %*% solve(I)) * XW)          # leverages
      resid <- resid + h * (0.5 - p)
    }
    U <- crossprod(X, resid)
    delta <- rep(0, k)
    delta[free] <- solve(I[free, free, drop = FALSE], U[free])
    mx <- max(abs(delta)); if (mx > 5) delta <- delta * 5 / mx     # logistf maxstep
    # step halving on the (penalized) log-likelihood
    for (hs in 0:25) {
      b_new  <- b + delta / 2^hs
      ll_new <- pen_loglik(b_new, X, y, firth)
      if (is.finite(ll_new) && ll_new >= ll - 1e-12) break
    }
    conv <- max(abs(b_new - b)) < tol
    b <- b_new; ll <- ll_new
    if (conv) break
  }
  list(coef = b, loglik_pen = ll, loglik = pen_loglik(b, X, y, FALSE),
       iter = it, converged = conv,
       vcov = solve(crossprod(X * sqrt(plogis(drop(X %*% b)) * (1 - plogis(drop(X %*% b)))))))
}

# Profile CI bound for coefficient j in one direction (Inf if never crossed)
profile_bound <- function(fit, X, y, firth, j, dir, level = 0.95, limit = 20) {
  target <- fit$loglik_pen - qchisq(level, 1) / 2
  bh <- fit$coef[j]
  se <- sqrt(fit$vcov[j, j]); if (!is.finite(se) || se <= 0) se <- 1
  f <- function(v) fit_lr(X, y, firth, fix_idx = j, fix_val = v,
                          start = fit$coef)$loglik_pen - target
  step <- se; lo <- bh; hi <- bh + dir * step
  while (f(hi) > 0) {
    lo <- hi; step <- step * 2; hi <- bh + dir * step
    if (abs(hi - bh) > limit) return(dir * Inf)
  }
  uniroot(f, sort(c(lo, hi)), tol = 1e-7)$root
}

# Fit one model; return per-coefficient OR, profile CI, LR p
model_table <- function(formula, data, firth) {
  mf <- model.frame(formula, data)
  X  <- model.matrix(formula, mf)
  y  <- as.numeric(model.response(mf) == "Good")
  fit <- fit_lr(X, y, firth)
  if (!fit$converged) logmsg("  WARNING: no convergence for ", deparse(formula))
  res <- map_dfr(seq_len(ncol(X))[-1], function(j) {
    lo <- profile_bound(fit, X, y, firth, j, -1)
    hi <- profile_bound(fit, X, y, firth, j, +1)
    l0 <- fit_lr(X, y, firth, fix_idx = j, fix_val = 0, start = fit$coef)$loglik_pen
    tibble(term = colnames(X)[j], beta = fit$coef[j],
           or = exp(fit$coef[j]), lo = exp(lo), hi = exp(hi),
           p = pchisq(2 * (fit$loglik_pen - l0), 1, lower.tail = FALSE))
  })
  attr(res, "fit") <- fit; attr(res, "X") <- X; attr(res, "y") <- y
  res
}


# -----------------------------------------------------------------------------
# 7. Revised Tables 3 and 4: row (prevalence) percentages
# -----------------------------------------------------------------------------
logmsg("\n# 7. Tables 3/4 recomputed as row percentages")
desc_vars <- tribble(
  ~var,             ~label,
  "age4",           "Age (years)",
  "Sex",            "Sex",
  "dept",           "Department",
  "Family",         "Family history of cancer",
  "dx_self_cancer", "Personal history of cancer",
  "dgraduation",    "Years since graduation",
  "know_ca_scrn",   "General cancer-screening awareness",
  "att_ca_scrn",    "Perceived usefulness of screening (single item)"
)
lvl_label <- c("<=40" = "\u226440", ">40" = ">40", "41-50" = "41\u201350", "51-60" = "51\u201360",
               "60+" = ">60", "6-10" = "6\u201310", "Non-clinical" = "Non-clinical")

wilson <- function(x, n, z = 1.959964) {
  ph <- x / n; d <- 1 + z^2 / n
  c((ph + z^2 / (2 * n) - z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2))) / d,
    (ph + z^2 / (2 * n) + z * sqrt(ph * (1 - ph) / n + z^2 / (4 * n^2))) / d)
}

row_pct <- function(data, outcome) {
  map_dfr(seq_len(nrow(desc_vars)), function(i) {
    v <- desc_vars$var[i]
    data %>% count(level = .data[[v]], good = .data[[outcome]] == "Good") %>%
      group_by(level) %>% summarise(N = sum(n), x = sum(n[good]), .groups = "drop") %>%
      mutate(variable = desc_vars$label[i], var = v, outcome = outcome,
             row_pct = 100 * x / N,
             ci_lo = map2_dbl(x, N, ~ max(0, 100 * wilson(.x, .y)[1])),
             ci_hi = map2_dbl(x, N, ~ 100 * wilson(.x, .y)[2]),
             level = as.character(level))
  })
}
col_pct <- function(data, outcome) {         # what the submitted tables printed
  map_dfr(seq_len(nrow(desc_vars)), function(i) {
    v <- desc_vars$var[i]
    data %>% filter(.data[[outcome]] == "Good") %>% count(level = .data[[v]]) %>%
      mutate(col_pct = 100 * n / sum(n), var = v, outcome = outcome,
             level = as.character(level)) %>% rename(n_good_sub = n)
  })
}

rp <- map_dfr(outcome_info$outcome, ~ row_pct(an, .x))
locked_desc <- locked %>% rename(age4 = age) %>%
  mutate(dept = factor(str_replace(as.character(dept), "Non Clinical", "Non-clinical"),
                       levels = c("Non-clinical", "Clinical")))
cp <- map_dfr(outcome_info$outcome, ~ col_pct(locked_desc, .x))

pct_changes <- rp %>%
  left_join(cp, by = c("var", "level", "outcome")) %>%
  left_join(outcome_info %>% select(outcome, domain, cancer), by = "outcome") %>%
  transmute(table = ifelse(domain == "Knowledge", "Table 3", "Table 4"),
            cancer, variable, level,
            submitted_n_good = n_good_sub, submitted_column_pct = round(col_pct, 1),
            revised_n_good = x, revised_N_in_category = N,
            revised_row_pct = round(row_pct, 1),
            row_pct_95ci = sprintf("%.1f-%.1f", ci_lo, ci_hi),
            n_changed = ifelse(submitted_n_good != x, "yes (department reclassification)", ""))

ex <- filter(pct_changes, cancer == "Prostate", table == "Table 4", level == "<=40")
logmsg(sprintf("  Reviewer example (R1 §8): age <=40, good prostate practice: submitted %.1f%% (column), revised %d/%d = %.1f%% (row)",
               ex$submitted_column_pct, ex$revised_n_good, ex$revised_N_in_category, ex$revised_row_pct))

# --- Shared table style ------------------------------------------------------
# Booktabs-style rules in the Okabe-Ito blue, shaded header and variable rows,
# indented category rows, compact padding, footnotes small and grey.
# Estimates with p < 0.05 are bold on a light-blue fill. No red (client request).
col_rule   <- "#0072B2"
fill_head  <- "#E6F0F8"
fill_group <- "#F3F5F7"
fill_sig   <- "#D5E8F5"
fill_chg   <- "#FCEACB"          # light amber: "significance changed"
rule_thick <- officer::fp_border(color = col_rule, width = 1.5)
rule_thin  <- officer::fp_border(color = col_rule, width = 0.75)
rule_hair  <- officer::fp_border(color = "#BFCFDD", width = 0.5)

style_tab <- function(ft, group_rows = integer(0), indent_rows = integer(0),
                      body_size = 9, num_cols = NULL, widths = NULL) {
  ft <- ft %>%
    font(fontname = "Calibri", part = "all") %>%
    fontsize(size = body_size, part = "body") %>%
    fontsize(size = body_size, part = "header") %>%
    fontsize(size = 7.5, part = "footer") %>%
    color(color = "#4A4A4A", part = "footer") %>%
    bold(part = "header") %>%
    bg(bg = fill_head, part = "header") %>%
    padding(padding.top = 1.5, padding.bottom = 1.5, padding.left = 4,
            padding.right = 4, part = "all") %>%
    padding(padding.top = 1, padding.bottom = 1, part = "footer") %>%
    border_remove() %>%
    hline_top(border = rule_thick, part = "header") %>%
    hline_bottom(border = rule_thin, part = "header") %>%
    hline_bottom(border = rule_thick, part = "body") %>%
    valign(valign = "center", part = "all") %>%
    align(j = 1, align = "left", part = "all") %>%
    line_spacing(space = 1, part = "all") %>%
    height_all(height = 0.17, part = "all") %>% hrule(rule = "atleast", part = "all")
  if (!is.null(num_cols)) ft <- align(ft, j = num_cols, align = "center", part = "all")
  if (length(group_rows))
    ft <- ft %>% bg(i = group_rows, bg = fill_group, part = "body") %>%
      bold(i = group_rows, j = 1, part = "body") %>%
      hline(i = setdiff(group_rows - 1, 0), border = rule_hair, part = "body")
  if (length(indent_rows)) ft <- padding(ft, i = indent_rows, j = 1, padding.left = 14, part = "body")
  # Fixed widths (inches) sized to the A4 text block: 6.9 in portrait, up to 10.3 in landscape
  if (!is.null(widths)) return(ft %>% width(j = seq_along(widths), width = widths) %>%
                                 set_table_properties(layout = "fixed", align = "center"))
  set_table_properties(ft, layout = "autofit", width = 1)
}
# Highlight cells (rows i, columns j) that are significant
mark_sig <- function(ft, i, j) {
  if (length(i) == 0) return(ft)
  ft %>% bg(i = i, j = j, bg = fill_sig, part = "body") %>% bold(i = i, j = j, part = "body")
}

# Bivariable test for each characteristic, as the Methods describe it: Pearson
# chi-square without continuity correction, or Fisher's exact test when any
# expected count is below 5. (The submitted tables used R's default Yates
# correction on 2x2 tables and never Fisher; Section 5b.)
biv_test <- function(o, v) {
  t <- table(an[[v]], an[[o]])
  e <- suppressWarnings(chisq.test(t, correct = FALSE)$expected)
  if (any(e < 5)) list(p = fisher.test(t)$p.value, test = "Fisher")
  else list(p = suppressWarnings(chisq.test(t, correct = FALSE)$p.value), test = "Pearson")
}
biv <- expand_grid(outcome = outcome_info$outcome, var = desc_vars$var) %>%
  mutate(res = map2(outcome, var, biv_test), p = map_dbl(res, "p"), test = map_chr(res, "test")) %>%
  select(-res) %>% left_join(desc_vars, by = "var")
logmsg("  Bivariable p-values for revised Tables 3-4 (Fisher used for: ",
       paste(unique(desc_vars$label[desc_vars$var %in% biv$var[biv$test == "Fisher"]]), collapse = ", "), ")")
for (o in outcome_info$outcome) {
  b <- filter(biv, outcome == o)
  logmsg(sprintf("    %-14s %s", o, paste0(b$var, " ", fmt_p(b$p), collapse = "; ")))
}

make_prev_table <- function(domain_name, foot) {
  outs <- outcome_info %>% filter(domain == domain_name)
  # Three columns per cancer: n/N, % (95% CI) and the bivariable p-value
  wide <- rp %>% filter(outcome %in% outs$outcome) %>%
    mutate(nN = sprintf("%d/%d", x, N),
           pc = sprintf("%.1f (%.1f\u2013%.1f)", row_pct, ci_lo, ci_hi)) %>%
    select(variable, level, outcome, nN, pc) %>%
    pivot_wider(names_from = outcome, values_from = c(nN, pc))
  pw <- biv %>% filter(outcome %in% outs$outcome) %>%
    transmute(label, outcome, p = fmt_p(p)) %>%
    pivot_wider(names_from = outcome, values_from = p, names_prefix = "p_")
  rows <- map_dfr(desc_vars$label, function(lab) {
    bind_rows(tibble(variable = lab, level = lab, header = TRUE) %>%
                left_join(pw, by = c("variable" = "label")),
              wide %>% filter(variable == lab) %>% mutate(header = FALSE))
  }) %>%
    mutate(Characteristic = ifelse(header, level, recode(level, !!!lvl_label)))
  overall <- map(outs$outcome, function(o) {
    x <- sum(an[[o]] == "Good"); ci <- 100 * wilson(x, 414)
    c(sprintf("%d/414", x), sprintf("%.1f (%.1f\u2013%.1f)", 100 * x / 414, ci[1], ci[2]))
  })
  cols <- c(paste0(c("nN_", "pc_", "p_"), outs$outcome[1]), paste0(c("nN_", "pc_", "p_"), outs$outcome[2]))
  top <- tibble(Characteristic = "All physicians", header = TRUE)
  top[cols] <- as.list(c(overall[[1]], "", overall[[2]], ""))
  df <- bind_rows(top, rows %>% select(Characteristic, all_of(cols), header))
  hdr <- which(df$header)
  df <- df %>% select(-header) %>% mutate(across(everything(), ~ replace_na(.x, "")))
  flextable(df) %>%
    set_header_labels(values = setNames(c("Characteristic", rep(c("n/N", "% good (95% CI)", "p"), 2)),
                                        names(df))) %>%
    add_header_row(values = c("", paste(outs$cancer, "cancer")), colwidths = c(1, 3, 3)) %>%
    hline(i = 1, j = 2:7, border = rule_thin, part = "header") %>%
    add_footer_lines(foot) %>%
    style_tab(group_rows = hdr, indent_rows = setdiff(seq_len(nrow(df)), hdr), num_cols = 2:7,
              widths = c(2.05, 0.68, 1.27, 0.48, 0.68, 1.27, 0.48)) %>%
    { ft <- .; for (j in c(4, 7)) {
        pv <- df[[j]]; i <- which(pv == "<0.001" | suppressWarnings(as.numeric(pv)) < 0.05)
        ft <- mark_sig(ft, i, j) }
      ft }
}
foot_prev <- c(
  "Each row gives the prevalence of the good outcome within that group: n with good outcome / N physicians in the category, with the percentage and its Wilson score 95% CI. The submitted table showed column percentages instead (the share of all good-outcome physicians who fell in the category).",
  "Years since graduation (102 missing) and department (108 missing) include imputed values (multiple imputation by chained equations, single completed dataset). Department reclassified: Biochemistry, Community Medicine and Forensic Medicine are non-clinical (16 physicians were coded as clinical in the submitted tables).",
  "p: Pearson chi-square test without continuity correction, or Fisher's exact test when any expected count was below 5 (age, because only 7 physicians were older than 60), comparing the prevalence across the categories of each characteristic. The submitted p-values came from chi-square tests with Yates' continuity correction, and some could not be reproduced.",
  "Prostate and colorectal scores use different items and cut-offs; prevalences are not directly comparable across the two cancers.")
tab3 <- make_prev_table("Knowledge", foot_prev)
tab4 <- make_prev_table("Practice", foot_prev)
ttl3 <- "Prevalence of good prostate and colorectal cancer screening knowledge by physician characteristics (N = 414)"
ttl4 <- "Prevalence of good prostate and colorectal cancer screening practice by physician characteristics (N = 414)"

# --- Revised Table 1 (Section 5b found two problems in the submitted one) -----
# Department and years since graduation are shown as recorded, with a "not
# recorded" row, instead of the imputed values; department uses the corrected
# classification; relative's age at diagnosis no longer counts the 4 missing
# ages as <45. The submitted values are shown alongside for comparison.
pc1 <- function(n, d) sprintf("%d (%.1f)", n, 100 * n / d)
t1_rows <- function(label, tab, denom, submitted, missing = NULL) {
  lv <- recode(names(tab), !!!lvl_label)
  bind_rows(tibble(Characteristic = label, Revised = "", Submitted = "", header = TRUE),
            tibble(Characteristic = c(lv, if (!is.null(missing)) "Not recorded"),
                   Revised = c(pc1(as.vector(tab), denom), if (!is.null(missing)) as.character(missing)),
                   Submitted = c(submitted, if (!is.null(missing)) "\u2014"), header = FALSE))
}
n_dept_rec <- sum(!is.na(cov_raw$dept_obs_correct)); n_grad_rec <- sum(!is.na(cov_raw$dgrad_obs))
rel_tab <- table(rel_age3[cov_raw$Family == "Yes"])
t1 <- bind_rows(
  t1_rows("Age (years)", table(cov_raw$age4), 414, c("268 (64.7)", "104 (25.1)", "35 (8.5)", "7 (1.7)")),
  t1_rows("Sex", table(cov_raw$Sex), 414, c("264 (63.8)", "150 (36.2)")),
  t1_rows("Family history of cancer", table(cov_raw$Family)["Yes"], 414, "68 (16.4)"),
  t1_rows(sprintf("Relative's age at diagnosis, years (%% of the %d with age recorded)", sum(rel_tab)),
          rel_tab, sum(rel_tab), c("14 (20.6)", "35 (51.5)", "19 (27.9)"), missing = n_rel_na),
  t1_rows(sprintf("Department, corrected classification (%% of the %d recorded)", n_dept_rec),
          table(cov_raw$dept_obs_correct), n_dept_rec, c("66 (15.9)", "348 (84.1)"),
          missing = sum(is.na(cov_raw$dept_obs_correct))),
  t1_rows("Professional designation", table(desig3), 414, c("59 (14.3)", "86 (20.8)", "269 (65.0)")),
  t1_rows(sprintf("Years since graduation (%% of the %d recorded)", n_grad_rec),
          table(cov_raw$dgrad_obs), n_grad_rec, c("122 (29.5)", "124 (30.0)", "168 (40.6)"),
          missing = sum(is.na(cov_raw$dgrad_obs)))
) %>% mutate(Characteristic = recode(Characteristic, "Yes" = "Yes", "Senior" = "Senior physicians",
                                     "Mid-level" = "Mid-level physicians", "Junior" = "Junior physicians"),
             changed = !header & Revised != Submitted)
hdr1 <- which(t1$header)
tab1 <- t1 %>% select(Characteristic, Revised, Submitted) %>%
  flextable() %>%
  set_header_labels(Characteristic = "Characteristic", Revised = "n (%)",
                    Submitted = "Submitted Table 1 (comparison only)") %>%
  add_footer_lines(c(
    "Percentages are of all 414 physicians unless the row heading names another denominator.",
    sprintf("Relative's age at diagnosis: among the %d physicians with a family history of cancer, %d had no age recorded. The submitted table counted those %d as <45 years, which is why it showed 35/68 = 51.5%% for 45\u201355 years while the Results text gave 54.7%% (35/64, the correct figure).",
            sum(cov_raw$Family == "Yes"), n_rel_na, n_rel_na),
    sprintf("Department and years since graduation are shown as recorded. The submitted table showed the values after a single imputation (%d and %d missing entries filled in), without saying so; the regression models still use imputed values for those entries (Methods). Department: Biochemistry, Community Medicine and Forensic Medicine are non-clinical; 16 of their physicians were coded as clinical in the submitted analysis.",
            sum(is.na(cov_raw$dept_obs_correct)), sum(is.na(cov_raw$dgrad_obs))),
    "Senior: Professor, Associate Professor. Mid-level: Assistant Professor, Consultant. Junior: Registrar, Assistant Registrar, Medical Officer, RP/RS.",
    "Amber rows differ from the submitted Table 1. Drop the comparison column before publication.")) %>%
  style_tab(group_rows = hdr1, indent_rows = setdiff(seq_len(nrow(t1)), hdr1), num_cols = 2:3,
            widths = c(3.5, 1.5, 1.9)) %>%
  color(j = 3, color = "#6B6B6B", part = "body") %>%
  bg(i = which(t1$changed), bg = fill_chg, part = "body")
ttl1 <- "Sociodemographic and professional characteristics of participating physicians (N = 414)"


# -----------------------------------------------------------------------------
# 8. Revised regression models
#    Covariates are the same eight a priori variables as submitted (no change
#    to the variable set), with age collapsed to <=40 vs >40 and department
#    corrected. Knowledge: ML. Practice: Firth. Unadjusted = one covariate at a
#    time, same estimator as the adjusted model.
# -----------------------------------------------------------------------------
logmsg("\n# 8. Revised models")
covs <- c("age2", "Sex", "Family", "dgraduation", "dx_self_cancer",
          "know_ca_scrn", "att_ca_scrn", "dept")
term_map <- tribble(
  ~term,               ~variable,                              ~level,           ~ref,
  "age2>40",           "Age (years)",                          ">40",            "\u226440",
  "SexFemale",         "Sex",                                  "Female",         "Male",
  "FamilyYes",         "Family history of cancer",             "Yes",            "No",
  "dgraduation6-10",   "Years since graduation",               "6\u201310",      "<6",
  "dgraduation>10",    "Years since graduation",               ">10",            "<6",
  "dx_self_cancerYes", "Personal history of cancer",           "Yes",            "No",
  "know_ca_scrnYes",   "General cancer-screening awareness",   "Yes",            "No",
  "att_ca_scrnYes",    "Perceived usefulness of screening (single item)", "Yes", "No",
  "deptClinical",      "Department",                           "Clinical",       "Non-clinical"
)

run_models <- function(data, firth_practice = TRUE, firth_all = NULL) {
  map_dfr(outcome_info$outcome, function(o) {
    firth <- if (!is.null(firth_all)) firth_all else
      (firth_practice && startsWith(o, "prac"))
    adj <- model_table(as.formula(paste(o, "~", paste(covs, collapse = " + "))), data, firth)
    crude <- map_dfr(covs, ~ model_table(as.formula(paste(o, "~", .x)), data, firth))
    left_join(adj %>% select(term, aor = or, alo = lo, ahi = hi, ap = p),
              crude %>% select(term, cor = or, clo = lo, chi = hi, cp = p), by = "term") %>%
      mutate(outcome = o, method = ifelse(firth, "Firth", "ML"))
  })
}

rev_main <- run_models(an)                                  # Tables 5 and 6
rev_ml   <- run_models(an, firth_all = FALSE)               # Table S2 (ML)
an_cc    <- filter(an, !imputed_dgrad, !imputed_dept)
logmsg("  Complete-case sample (no imputed values): n = ", nrow(an_cc))
rev_cc   <- run_models(an_cc)                               # Table S3

# Validate the engine: ML branch against glm + profile confint
m_chk  <- glm(know_colon ~ age2 + Sex + Family + dgraduation + dx_self_cancer +
                know_ca_scrn + att_ca_scrn + dept, data = an, family = binomial)
ci_chk <- suppressMessages(confint(m_chk))
mine   <- filter(rev_ml, outcome == "know_colon")
logmsg(sprintf("  Engine check vs glm/confint (colorectal knowledge): max |diff| OR = %.1e, CI = %.1e",
               max(abs(exp(coef(m_chk)[-1]) - mine$aor)),
               max(abs(exp(ci_chk[-1, ]) - cbind(mine$alo, mine$ahi)))))
if (requireNamespace("logistf", quietly = TRUE)) {
  lf <- logistf::logistf(prac_colon ~ age2 + Sex + Family + dgraduation + dx_self_cancer +
                           know_ca_scrn + att_ca_scrn + dept, data = an)
  mine <- filter(rev_main, outcome == "prac_colon")
  logmsg(sprintf("  Engine check vs logistf (colorectal practice): max |diff| OR = %.1e, CI = %.1e, p = %.1e",
                 max(abs(exp(coef(lf)[-1]) - mine$aor)),
                 max(abs(cbind(exp(lf$ci.lower[-1]), exp(lf$ci.upper[-1])) - cbind(mine$alo, mine$ahi))),
                 max(abs(lf$prob[-1] - mine$ap))))
} else {
  logmsg("  logistf not installed here.")
}
# Independent check where available: brglm2 "AS_mean" adjusted scores equal
# Firth's penalized-likelihood estimates for logistic regression.
if (requireNamespace("brglm2", quietly = TRUE)) {
  for (o in c("prac_prostate", "prac_colon")) {
    bg <- glm(as.formula(paste(o, "~", paste(covs, collapse = " + "))), data = an,
              family = binomial, method = brglm2::brglmFit, type = "AS_mean")
    mine <- filter(rev_main, outcome == o)
    logmsg(sprintf("  Firth engine check vs brglm2 (%s): max |diff| in log-OR = %.1e",
                   o, max(abs(coef(bg)[-1] - log(mine$aor)))))
  }
}

# How much of each change comes from the department fix rather than from the
# method changes? Refit the revised specification with the submitted coding.
an_olddept <- mutate(an, dept = locked_dept)
rev_olddept <- run_models(an_olddept)
logmsg("  Attribution, department AOR (revised spec): submitted coding vs corrected coding")
for (o in outcome_info$outcome) {
  a <- filter(rev_olddept, outcome == o, term == "deptClinical")
  b <- filter(rev_main,    outcome == o, term == "deptClinical")
  logmsg(sprintf("    %-14s %s, p = %s  ->  %s, p = %s", o,
                 fmt_ci(a$aor, a$alo, a$ahi), fmt_p(a$ap), fmt_ci(b$aor, b$alo, b$ahi), fmt_p(b$ap)))
}
attr_chg <- left_join(rev_olddept %>% select(outcome, term, p_old = ap),
                      rev_main %>% select(outcome, term, p_new = ap), by = c("outcome", "term")) %>%
  filter((p_old < 0.05) != (p_new < 0.05))
logmsg("  Terms whose significance flips because of the department fix alone: ",
       if (nrow(attr_chg) == 0) "none" else paste(attr_chg$outcome, attr_chg$term, collapse = "; "))

# Flag CI/p disagreement (should be none now)
incons <- rev_main %>% filter((ap < 0.05) != (alo > 1 | ahi < 1))
logmsg("  CI-vs-p inconsistencies in revised adjusted estimates: ", nrow(incons))

reg_flex <- function(res, outs, foot) {
  o1 <- outs$outcome[1]; o2 <- outs$outcome[2]
  d <- res %>% filter(outcome %in% outs$outcome) %>%
    mutate(COR = fmt_ci(cor, clo, chi), cpf = fmt_p(cp),
           AOR = fmt_ci(aor, alo, ahi), apf = fmt_p(ap),
           csig = cp < 0.05, asig = ap < 0.05) %>%
    select(term, outcome, COR, cpf, AOR, apf, csig, asig) %>%
    pivot_wider(names_from = outcome, values_from = c(COR, cpf, AOR, apf, csig, asig))
  rows <- map_dfr(unique(term_map$variable), function(v) {
    tm <- filter(term_map, variable == v)
    # The reference category is named in the variable's header row (saves a row per variable)
    bind_rows(tibble(Characteristic = v, refname = tm$ref[1], header = TRUE, is_ref = FALSE),
              tm %>% select(-ref) %>% left_join(d, by = "term") %>%
                mutate(Characteristic = level, header = FALSE, is_ref = FALSE))
  })
  cols <- c(paste0(c("COR_", "cpf_", "AOR_", "apf_"), o1), paste0(c("COR_", "cpf_", "AOR_", "apf_"), o2))
  df <- rows %>%
    mutate(across(all_of(cols[startsWith(cols, "COR") | startsWith(cols, "AOR")]),
                  ~ ifelse(is_ref, "1.00", .x))) %>%
    mutate(across(all_of(cols), ~ replace_na(.x, "")))
  flags <- df
  hdr <- which(df$header); refs <- which(df$is_ref)
  df <- select(df, Characteristic, all_of(cols))
  ft <- flextable(df) %>%
    set_header_labels(values = setNames(
      c("Characteristic", rep(c("COR (95% CI)", "p", "AOR (95% CI)", "p"), 2)), names(df))) %>%
    add_header_row(values = c("", paste(outs$cancer, "cancer")), colwidths = c(1, 4, 4)) %>%
    hline(i = 1, j = 2:9, border = rule_thin, part = "header") %>%
    vline(j = c(1, 5), border = rule_hair, part = "all") %>%
    add_footer_lines(c("Bold on blue: p < 0.05. ref = reference category (odds ratio 1.00).", foot)) %>%
    style_tab(group_rows = hdr, indent_rows = setdiff(seq_len(nrow(df)), hdr), num_cols = 2:9,
              widths = c(2.6, rep(c(1.2, 0.5, 1.2, 0.5), 2)))
  for (i in hdr)
    ft <- compose(ft, i = i, j = 1, part = "body", value = as_paragraph(
      as_b(flags$Characteristic[i]),
      as_chunk(paste0("   ref: ", flags$refname[i]),
               props = fp_text_default(color = "#6B6B6B", italic = TRUE, font.size = 8,
                                       font.family = "Calibri"))))
  for (k in 1:2) {
    o <- outs$outcome[k]; off <- 1 + (k - 1) * 4
    ft <- mark_sig(ft, which(flags[[paste0("csig_", o)]] %in% TRUE), off + 1:2)
    ft <- mark_sig(ft, which(flags[[paste0("asig_", o)]] %in% TRUE), off + 3:4)
  }
  ft
}

epv <- map_dfr(outcome_info$outcome, function(o) {
  ev <- min(table(an[[o]])); tibble(outcome = o, events = ev,
  ev_lab = names(which.min(table(an[[o]]))), k = nrow(term_map), epv = ev / nrow(term_map))
})
foot_common <- c(
  "COR = crude (unadjusted) odds ratio, from a model containing that variable alone. AOR = adjusted odds ratio, from a model containing all eight variables listed.",
  "Age is grouped \u226440 vs >40 years because the 51\u201360 (n = 35) and >60 (n = 7) groups were too sparse to estimate (in the submitted model no physician aged >60 had good colorectal practice, giving a non-estimable OR of 0.00).",
  paste0("Years since graduation (102 missing) and department (108 missing) include imputed values; Table S3 repeats the models in the complete-case sample (n = ", nrow(an_cc), "). Department reclassified as in Table 3."),
  "General cancer-screening awareness is a single yes/no item asking whether the physician knows about cancer screening; it is not the disease-specific knowledge score. Perceived usefulness is a single yes/no item.",
  "No hospital-site identifier is available in the dataset, so estimates are not adjusted for site."
)
ttl5 <- "Factors associated with good prostate and colorectal cancer screening knowledge: unadjusted and adjusted logistic regression (N = 414)"
ttl6 <- "Factors associated with good prostate and colorectal cancer screening practice: unadjusted and adjusted Firth penalized logistic regression (N = 414)"
tab5 <- reg_flex(rev_main, filter(outcome_info, domain == "Knowledge"),
  c(foot_common,
    sprintf("Maximum-likelihood logistic regression; 95%% CIs are profile-likelihood intervals and p-values are likelihood-ratio tests, so a CI excludes 1 exactly when p < 0.05. Events (smaller outcome category): prostate %d (poor knowledge), colorectal %d (good knowledge); 9 estimated parameters (EPV %.1f and %.1f).",
            epv$events[1], epv$events[2], epv$epv[1], epv$epv[2]),
    "This is the model printed as 'Table 5 \u2013 practice' in the submitted manuscript; the submitted numbers were from this knowledge model."))
tab6 <- reg_flex(rev_main, filter(outcome_info, domain == "Practice"),
  c(foot_common,
    sprintf("Firth penalized-likelihood logistic regression (Heinze & Schemper 2002), used because events per parameter were below or close to 10 (prostate %d good-practice events, EPV %.1f; colorectal %d, EPV %.1f). 95%% CIs are profile penalized-likelihood intervals; p-values are penalized likelihood-ratio tests. Maximum-likelihood estimates are given in Table S2.",
            epv$events[3], epv$epv[3], epv$events[4], epv$epv[4]),
    "Wide intervals (e.g. general awareness for prostate practice) reflect few events in the reference group and should be read as imprecise."))


# -----------------------------------------------------------------------------
# 9. Model diagnostics (Table S1): EPV, Hosmer-Lemeshow, Nagelkerke R2, AUC, VIF
# -----------------------------------------------------------------------------
hosmer <- function(y, p, g = 10) {
  grp <- cut(p, unique(quantile(p, seq(0, 1, length.out = g + 1))), include.lowest = TRUE)
  o <- tapply(y, grp, sum); e <- tapply(p, grp, sum); n <- tapply(y, grp, length)
  stat <- sum((o - e)^2 / (e * (1 - e / n))); df <- length(o) - 2
  c(stat = stat, df = df, p = pchisq(stat, df, lower.tail = FALSE))
}
auc_ci <- function(y, p) {
  r <- rank(p); n1 <- sum(y); n0 <- sum(1 - y)
  a <- (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  q1 <- a / (2 - a); q2 <- 2 * a^2 / (1 + a)                 # Hanley & McNeil 1982
  se <- sqrt((a * (1 - a) + (n1 - 1) * (q1 - a^2) + (n0 - 1) * (q2 - a^2)) / (n1 * n0))
  c(a, a - 1.96 * se, a + 1.96 * se)
}
diag_tab <- map_dfr(outcome_info$outcome, function(o) {
  firth <- startsWith(o, "prac")
  f  <- as.formula(paste(o, "~", paste(covs, collapse = " + ")))
  mt <- model_table(f, an, firth); fit <- attr(mt, "fit")
  X <- attr(mt, "X"); y <- attr(mt, "y"); p <- plogis(drop(X %*% fit$coef))
  ll0 <- sum(dbinom(y, 1, mean(y), log = TRUE)); n <- length(y)
  r2 <- (1 - exp(2 * (ll0 - fit$loglik) / n)) / (1 - exp(2 * ll0 / n))
  hl <- hosmer(y, p); au <- auc_ci(y, p)
  gv <- car::vif(glm(f, data = an, family = binomial))
  maxvif <- max(gv[, "GVIF^(1/(2*Df))"]^2)
  e <- filter(epv, outcome == o)
  tibble(Outcome = filter(outcome_info, outcome == o)$label,
         Estimator = ifelse(firth, "Firth", "ML"),
         Events = sprintf("%d (%s)", e$events, tolower(e$ev_lab)),
         k = e$k, EPV = sprintf("%.1f", e$epv),
         HL = sprintf("%.2f (%d), %.3f", hl["stat"], hl["df"], hl["p"]),
         R2 = sprintf("%.3f", r2),
         AUC = sprintf("%.2f (%.2f\u2013%.2f)", au[1], au[2], au[3]),
         VIF = sprintf("%.2f", maxvif))
})
logmsg("\n# 9. Diagnostics"); for (i in seq_len(nrow(diag_tab)))
  logmsg("  ", paste(diag_tab[i, ], collapse = " | "))

names(diag_tab)[6:9] <- c("Hosmer\u2013Lemeshow \u03c7\u00b2 (df), p", "Nagelkerke R\u00b2",
                          "AUC (95% CI)", "Max VIF")
tabS1 <- flextable(diag_tab) %>%
  add_footer_lines(c("Events = smaller outcome category; k = estimated parameters (intercept excluded); EPV = events per parameter. The submitted models had k = 11 (age in four groups).",
                     "Nagelkerke R\u00b2 uses the unpenalized log-likelihood evaluated at the model estimates. AUC 95% CI by Hanley & McNeil. Max VIF = largest generalised VIF, GVIF^(1/(2\u00b7df)) squared, from the ML fit.")) %>%
  style_tab(num_cols = 2:9, widths = c(2.65, 0.7, 0.9, 0.35, 0.5, 1.5, 0.8, 1.3, 0.7))
ttlS1 <- "Events per parameter and fit of the four revised models"

sens_flex <- function(a, b, a_lab, b_lab, foot, outs) {
  d <- left_join(a %>% filter(outcome %in% outs) %>%
                   transmute(term, outcome, A = fmt_ci(aor, alo, ahi), pA = fmt_p(ap), sA = ap < 0.05),
                 b %>% filter(outcome %in% outs) %>%
                   transmute(term, outcome, B = fmt_ci(aor, alo, ahi), pB = fmt_p(ap), sB = ap < 0.05),
                 by = c("term", "outcome")) %>%
    left_join(term_map, by = "term") %>%
    left_join(outcome_info %>% select(outcome, label), by = "outcome")
  rows <- map_dfr(outs, function(o) {
    dd <- filter(d, outcome == o)
    bind_rows(tibble(Term = dd$label[1], header = TRUE),
              dd %>% transmute(Term = paste0(variable, ": ", level, " vs ", ref), A, pA, B, pB, sA, sB,
                               header = FALSE))
  })
  hdr <- which(rows$header)
  df <- rows %>% select(Term, A, pA, B, pB) %>% mutate(across(everything(), ~ replace_na(.x, "")))
  ft <- flextable(df) %>%
    set_header_labels(Term = "Outcome / term", A = "AOR (95% CI)", pA = "p", B = "AOR (95% CI)", pB = "p") %>%
    add_header_row(values = c("", a_lab, b_lab), colwidths = c(1, 2, 2)) %>%
    hline(i = 1, j = 2:5, border = rule_thin, part = "header") %>%
    vline(j = c(1, 3), border = rule_hair, part = "all") %>%
    add_footer_lines(c("Bold on blue: p < 0.05.", foot)) %>%
    style_tab(group_rows = hdr, indent_rows = setdiff(seq_len(nrow(df)), hdr), num_cols = 2:5,
              widths = c(2.9, 1.4, 0.6, 1.4, 0.6), body_size = 8.5)
  ft <- mark_sig(ft, which(rows$sA %in% TRUE), 2:3)
  mark_sig(ft, which(rows$sB %in% TRUE), 4:5)
}
ttlS2 <- "Practice models: Firth penalized vs maximum-likelihood adjusted odds ratios"
ttlS3 <- "Sensitivity analysis: adjusted odds ratios with and without imputed covariate values"
tabS2 <- sens_flex(rev_main, rev_ml, "Firth penalized (Table 6)", "Maximum likelihood",
  "Same specification as Table 6. Both columns use profile (penalized) likelihood CIs and likelihood-ratio p-values.",
  c("prac_prostate", "prac_colon"))
tabS3 <- sens_flex(rev_main, rev_cc, "Imputed data (N = 414)",
  sprintf("Complete cases (n = %d)", nrow(an_cc)),
  "Complete cases = physicians with observed years since graduation and department. Estimators as in Tables 5 (ML) and 6 (Firth).",
  outcome_info$outcome)


# -----------------------------------------------------------------------------
# 10. Changes vs the submitted tables
# -----------------------------------------------------------------------------
orig_term_map <- c("age41-50" = "age2>40", "age51-60" = "age2>40", "age60+" = "age2>40",
                   "deptClinical" = "deptClinical")
model_changes <- orig_fit %>%
  mutate(rev_term = coalesce(orig_term_map[term], term),
         submitted_table = case_when(
           startsWith(outcome, "know") ~ "Table 5 (titled 'practice'; numbers are the knowledge model)",
           TRUE ~ "Table 6 (practice)")) %>%
  left_join(rev_main %>% select(outcome, term, method, cor, clo, chi, cp, aor, alo, ahi, ap),
            by = c("outcome", "rev_term" = "term")) %>%
  left_join(outcome_info %>% select(outcome, label), by = "outcome") %>%
  transmute(submitted_table, correct_outcome = label, revised_table =
              ifelse(startsWith(outcome, "know"), "Table 5 (knowledge)", "Table 6 (practice, Firth)"),
            submitted_term = term, revised_term = rev_term,
            submitted_AOR = round(or, 2),
            submitted_CI = ifelse(is.na(lo) | hi > 1000, "not estimable (separation)", sprintf("%.2f-%.2f", lo, hi)),
            submitted_p_Wald = round(p_wald, 3),
            revised_COR = round(cor, 2), revised_COR_CI = sprintf("%.2f-%.2f", clo, chi), revised_COR_p = round(cp, 3),
            revised_AOR = round(aor, 2), revised_AOR_CI = sprintf("%.2f-%.2f", alo, ahi), revised_AOR_p = round(ap, 3),
            sig_submitted = ifelse(p_wald < 0.05, "p<0.05", "ns"),
            sig_revised = ifelse(ap < 0.05, "p<0.05", "ns"),
            significance_changed = ifelse(sig_submitted != sig_revised, "CHANGED", ""))

logmsg("\n# 10. Significance changes vs submitted (adjusted estimates)")
ch <- filter(model_changes, significance_changed == "CHANGED")
if (nrow(ch) == 0) logmsg("  none") else for (i in seq_len(nrow(ch)))
  logmsg(sprintf("  %s | %s: submitted %.2f (p=%.3f) -> revised %.2f (p=%.3f)",
                 ch$correct_outcome[i], ch$submitted_term[i], ch$submitted_AOR[i],
                 ch$submitted_p_Wald[i], ch$revised_AOR[i], ch$revised_AOR_p[i]))
logmsg("  Significant revised adjusted associations:")
sig <- rev_main %>% filter(ap < 0.05) %>% left_join(outcome_info, by = "outcome")
for (i in seq_len(nrow(sig)))
  logmsg(sprintf("    %s | %s: AOR %s, p = %s (%s)", sig$label[i], sig$term[i],
                 fmt_ci(sig$aor[i], sig$alo[i], sig$ahi[i]), fmt_p(sig$ap[i]), sig$method[i]))

orig_term_label <- c(
  "age41-50" = "Age 41\u201350 vs \u226440", "age51-60" = "Age 51\u201360 vs \u226440",
  "age60+" = "Age >60 vs \u226440", "SexFemale" = "Female vs male",
  "FamilyYes" = "Family history of cancer", "dgraduation6-10" = "Graduated 6\u201310 vs <6 years",
  "dgraduation>10" = "Graduated >10 vs <6 years", "dx_self_cancerYes" = "Personal history of cancer",
  "know_ca_scrnYes" = "General screening awareness", "att_ca_scrnYes" = "Perceived usefulness",
  "deptClinical" = "Clinical vs non-clinical department")
chg <- orig_fit %>%
  mutate(rev_term = coalesce(orig_term_map[term], term)) %>%
  left_join(rev_main %>% select(outcome, term, aor, alo, ahi, ap), by = c("outcome", "rev_term" = "term")) %>%
  left_join(outcome_info %>% select(outcome, label), by = "outcome") %>%
  mutate(grp = ifelse(startsWith(outcome, "know"),
                      paste0(label, ": submitted as Table 5 under a 'practice' title"),
                      paste0(label, ": submitted as Table 6")),
         Term = orig_term_label[term],
         Sub = ifelse(is.na(lo) | hi > 1000, sprintf("%.2f (not estimable)", or), fmt_ci(or, lo, hi)),
         pS = fmt_p(p_wald),
         Rev = ifelse(term %in% c("age51-60", "age60+"), "\u2033 (merged into >40)", fmt_ci(aor, alo, ahi)),
         pR = ifelse(term %in% c("age51-60", "age60+"), "", fmt_p(ap)),
         changed = (p_wald < 0.05) != (ap < 0.05) & !term %in% c("age51-60", "age60+"),
         Change = ifelse(changed, ifelse(ap < 0.05, "now p < 0.05", "now p \u2265 0.05"), ""))
chg_rows <- map_dfr(unique(chg$grp), function(g)
  bind_rows(tibble(Term = g, header = TRUE),
            filter(chg, grp == g) %>% select(Term, Sub, pS, Rev, pR, Change, changed) %>% mutate(header = FALSE)))
hdrA <- which(chg_rows$header)
chg_flex <- chg_rows %>% select(Term, Sub, pS, Rev, pR, Change) %>%
  mutate(across(everything(), ~ replace_na(.x, ""))) %>%
  flextable() %>%
  set_header_labels(Term = "Outcome / term", Sub = "AOR (95% CI)", pS = "Wald p",
                    Rev = "AOR (95% CI)", pR = "LR p", Change = "Significance") %>%
  add_header_row(values = c("", "Submitted", "Revised", ""), colwidths = c(1, 2, 2, 1)) %>%
  hline(i = 1, j = 2:5, border = rule_thin, part = "header") %>%
  vline(j = c(1, 3, 5), border = rule_hair, part = "all") %>%
  add_footer_lines(c("Amber rows: the term crosses p = 0.05 between the submitted and revised analyses.",
                     "Submitted: glm on the locked dataset, age in four groups, department as originally coded; profile CI with Wald p (as printed by gtsummary).",
                     "Revised: age \u226440 vs >40 (the three older age rows map to the single >40 row), corrected department, ML for knowledge and Firth for practice; profile CI with LR p.")) %>%
  style_tab(group_rows = hdrA, indent_rows = setdiff(seq_len(nrow(chg_rows)), hdrA), num_cols = 2:6,
            body_size = 8.5, widths = c(2.2, 1.35, 0.55, 1.35, 0.55, 0.9)) %>%
  bg(i = which(chg_rows$changed %in% TRUE), bg = fill_chg, part = "body") %>%
  bold(i = which(chg_rows$changed %in% TRUE), j = 6, part = "body")
ttlA <- "Submitted vs revised adjusted odds ratios, term by term"

# Appendix C: wide, one pair of columns per outcome
pb <- pct_changes %>%
  mutate(o = paste(table, cancer),
         Sub = sprintf("%.1f", submitted_column_pct),
         Rev = sprintf("%d/%d (%.1f)", revised_n_good, revised_N_in_category, revised_row_pct),
         lev = recode(level, !!!lvl_label)) %>%
  select(variable, lev, o, Sub, Rev) %>%
  pivot_wider(names_from = o, values_from = c(Sub, Rev))
ocols <- c("Table 3 Prostate", "Table 3 Colorectal", "Table 4 Prostate", "Table 4 Colorectal")
pcols <- as.vector(rbind(paste0("Sub_", ocols), paste0("Rev_", ocols)))
pb_rows <- map_dfr(desc_vars$label, function(lab)
  bind_rows(tibble(Characteristic = lab, header = TRUE),
            filter(pb, variable == lab) %>% mutate(Characteristic = lev, header = FALSE)))
hdrB <- which(pb_rows$header)
pct_flex <- pb_rows %>% select(Characteristic, all_of(pcols)) %>%
  mutate(across(everything(), ~ replace_na(.x, ""))) %>%
  flextable() %>%
  set_header_labels(values = setNames(c("Characteristic", rep(c("Submitted col %", "Revised n/N (row %)"), 4)),
                                      c("Characteristic", pcols))) %>%
  add_header_row(values = c("", "Prostate", "Colorectal", "Prostate", "Colorectal"),
                 colwidths = c(1, 2, 2, 2, 2)) %>%
  add_header_row(values = c("", "Table 3: knowledge", "Table 4: practice"), colwidths = c(1, 4, 4)) %>%
  hline(i = 1:2, j = 2:9, border = rule_thin, part = "header") %>%
  vline(j = c(1, 3, 5, 7), border = rule_hair, part = "all") %>%
  add_footer_lines("Submitted counts differ from revised counts only in the Department rows (16 physicians reclassified to non-clinical).") %>%
  style_tab(group_rows = hdrB, indent_rows = setdiff(seq_len(nrow(pb_rows)), hdrB), num_cols = 2:9,
            body_size = 8, widths = c(1.8, rep(c(0.7, 1.2), 4)))
ttlB <- "Tables 3 and 4: submitted column percentages vs revised row percentages"

# Appendix B: what the check against the submitted manuscript found (Section
# 5b). The same rows feed the "Submitted manuscript" section of the explainer.
fo <- function(o, t, d = orig_fit) with(filter(d, outcome == o, term == t), fmt_ci(or, lo, hi))
fr <- function(o, t) with(filter(rev_main, outcome == o, term == t),
                          sprintf("%s, p = %s", fmt_ci(aor, alo, ahi), fmt_p(ap)))
b_kc <- filter(ms_biv, outcome == "know_colon", var == "att_ca_scrn")
b_rev <- filter(biv, outcome == "know_colon", var == "att_ca_scrn")
obs_d <- table(cov_raw$dept_obs_correct); obs_g <- table(cov_raw$dgrad_obs)
n_f_dre <- sum(cov_raw$Sex == "Female" & yn(raw$do_dre_psa) == 1, na.rm = TRUE)
cramer_v <- function(t) sqrt(suppressWarnings(chisq.test(t, correct = FALSE)$statistic) /
                              (sum(t) * (min(dim(t)) - 1)))
ms_issues <- tribble(
  ~grp, ~id, ~where, ~submitted, ~found, ~action, ~link,
  "Reproduced", "C1", "Tables 5 and 6",
    "44 printed estimates (AOR, 95% CI, p)",
    sprintf("%d of %d reproduced by re-fitting the submitted specification to the locked dataset.", sum(ms_est$ok), nrow(ms_est)),
    "None: the \u2018submitted\u2019 values in Appendix A and on the explainer are exactly what the reviewer saw.", "1",
  "Reproduced", "C2", "Tables 1\u20134",
    "Counts in every cell",
    sprintf("%d of %d counts in Tables 3\u20134 match; Tables 1\u20132 match except the relative's-age row (C3). Every quotation in Reviewer 1's report matches the submitted copy.", n_cnt_ok, n_cnt),
    "None.", "",
  "Not raised by the reviewer", "C3", "Table 1, relative's age at diagnosis",
    "<45: 14 (20.6); 45\u201355: 35 (51.5); >55: 19 (27.9)",
    sprintf("The data have %d, %d and %d, with %d not recorded. The missing ages were counted as <45. The Results' 54.7%% (35/64) is right; Table 1 is wrong.",
            rel_tab[1], rel_tab[2], rel_tab[3], n_rel_na),
    "Use revised Table 1; keep 54.7% in the text and state n = 64.", "9",
  "Not raised by the reviewer", "C4", "Table 1, department and years since graduation",
    "Non-clinical 66 / clinical 348; <6: 122, 6\u201310: 124, >10: 168 (no missing)",
    sprintf("These are imputed values (%d and %d entries filled in), and the department split also carries the 16 misclassified physicians. As recorded: non-clinical %d, clinical %d, not recorded %d; years since graduation %d / %d / %d, not recorded %d.",
            sum(is.na(cov_raw$dept_obs_correct)), sum(is.na(cov_raw$dgrad_obs)), obs_d[1], obs_d[2],
            sum(is.na(cov_raw$dept_obs_correct)), obs_g[1], obs_g[2], obs_g[3], sum(is.na(cov_raw$dgrad_obs))),
    "Use revised Table 1; disclose the imputation in the Methods.", "N2",
  "Not raised by the reviewer", "C5", "Methods 2.5, colorectal knowledge",
    "\u201cfive items \u2026 scores ranging from 0 to 5\u201d",
    "The score has six items (0\u20136): awareness of screening, starting age \u226545, screening interval, belief in early detection, colonoscopy/stool test as the screening test, and its interval.",
    "Describe the six items and the cut-off (\u22653 of 6).", "3",
  "Not raised by the reviewer", "C6", "Methods 2.5 and 2.8; Discussion",
    "\u201cwhere scores indicated good knowledge\u201d; \u201ca p-value in bivariable analyses\u201d; \u201csignificance set at .\u201d; \u201c(AOR = 1.96, 95% CI: 0.99\u20133.92; )\u201d",
    "The thresholds are blank in the submitted PDF (probably equation objects lost on conversion). The analysis used \u226550% of the maximum score (\u22652/4, \u22653/6, \u22653/6, \u22652/4) and \u03b1 = 0.05. \u201cModified Bloom's cut-off\u201d usually means 60% or 80%.",
    "Type the values as plain text; cite a 50% rule or drop the Bloom reference.", "3",
  "Not raised by the reviewer", "C7", "Methods 2.5, practice",
    "\u201cProfessional practice \u2026 excluding personal screening behavior\u201d",
    sprintf("The prostate practice score includes \u201cdo DRE or PSA as screening test\u201d and its interval, which the scoring document calls \u201cunderwent\u201d (personal). %d of %d female physicians answered yes, so respondents read it as performing the test. The colorectal knowledge score likewise contains the colonoscopy/stool-test item.",
            n_f_dre, sum(cov_raw$Sex == "Female")),
    "Authors: state what the item asked and whether it is personal or professional.", "4",
  "Not raised by the reviewer", "C8", "Methods 2.8, software",
    "\u201cIBM SPSS Statistics version 27.0\u201d",
    "The submitted tables were produced in R (glm with profile-likelihood CIs; chisq.test). SPSS prints Wald CIs, which would differ.",
    "Name R and its version; the revision uses Firth penalized logistic regression (logistf-equivalent).", "N4",
  "Not raised by the reviewer", "C9", "Methods 2.8 vs Tables 3\u20134",
    "\u201cPearson's chi-square test or Fisher's exact test\u201d",
    sprintf("%d of %d printed p-values are chi-square with Yates' correction (R's default); Fisher was never used, even for age (expected counts < 5); %d match no standard test. Colorectal knowledge by perceived usefulness: printed %s, data give %s (Pearson), %s (Fisher).",
            sum(ms_biv$ok_yates), nrow(ms_biv), sum(!ms_biv$ok_any), b_kc$printed, fmt_p(b_kc$pearson), fmt_p(b_kc$fisher)),
    "Revised Tables 3\u20134 now print p-values from the stated tests; quote those in the Results.", "N3",
  "Not raised by the reviewer", "C10", "Methods 2.7\u20132.8, covariates",
    "Selection by clinical relevance or bivariable p; professional designation listed as an independent variable",
    sprintf("All four models use the same eight covariates whatever their bivariable p, and designation is in none of them. It overlaps strongly with age (Cram\u00e9r's V = %.2f; %d of %d junior physicians are aged \u226440).",
            cramer_v(table(desig3, cov_raw$age4)), sum(desig3 == "Junior" & cov_raw$age4 == "<=40"), sum(desig3 == "Junior")),
    "Say the covariates were prespecified; explain why designation is left out.", "6",
  "Not raised by the reviewer", "C11", "Results and Table titles 5\u20136",
    "Table 5 \u201csociodemographic and professional factors\u201d (first model); Table 6 \u201cknowledge and perception factors\u201d (second model)",
    "Both tables hold the same eight covariates. They differ in outcome (knowledge vs practice), not in covariate set.",
    "Retitle as in revised Tables 5\u20136 and rewrite the two Results paragraphs.", "1",
  "Not raised by the reviewer", "C12", "Discussion",
    sprintf("Perceived usefulness and practice: AOR %s and %s; \u201cawareness \u2026 not independently associated with professional screening practice\u201d",
            fo("know_prostate", "att_ca_scrnYes"), fo("know_colon", "att_ca_scrnYes")),
    sprintf("Both AORs are from the knowledge models (Table 5). Awareness is associated with prostate practice in the submitted Table 6 (%s) and in the revision (%s).",
            fo("prac_prostate", "know_ca_scrnYes"), fr("prac_prostate", "know_ca_scrnYes")),
    "Rewrite against revised Table 6.", "10",
  "Not raised by the reviewer", "C13", "Abstract vs Discussion",
    "Good prostate practice 16.0% (Abstract), 15.9% (Discussion); \u201cKnowledge was linked\u201d (Abstract) vs \u201cAwareness\u201d (Conclusion)",
    sprintf("%d/414 = %.1f%%. The predictor is general screening awareness.", sum(an$prac_prostate == "Good"), 100 * mean(an$prac_prostate == "Good")),
    "Use 15.9% and \u201cgeneral screening awareness\u201d throughout.", "2",
  "Not raised by the reviewer", "C14", "Tables 3\u20134, percentages",
    "\u201c62.0\u201d, \u201c59.0\u201d, \u201c69.0\u201d",
    "Column percentages were rounded to whole numbers and printed with \u201c.0\u201d (158/254 = 62.2%, 39/66 = 59.1%).",
    "Revised tables print one decimal of the row percentage.", "8",
  "Not raised by the reviewer", "C15", "Figure 1",
    "Axis \u201cOdds ratio\u201d; label \u201cPercieved Usefullness\u201d; no age rows; caption names no table",
    "It plots the submitted Table 6 (ML) estimates without the age terms.",
    "Replace with revised Figure 1.", "11",
  "Not raised by the reviewer", "C16", "Methods 2.9 and ethics certificate",
    "\u201cERC-Rpme/2024/2339-C\u201d; data collected January\u2013December 2025",
    "The certificate reads ERC-Rpmc/2024/2339-C, dated 24/09/2024, duration one year, so it would lapse in September 2025.",
    "Correct the number; confirm an extension covered October\u2013December 2025, or correct the dates.", "11",
  "Not raised by the reviewer", "C17", "CRediT statements",
    "Main document and submission system: no Conceptualization for Arnab Saha or Rakibul Islam",
    "The title page lists Conceptualization for both.",
    "Authors decide which is right and make all three agree.", "11",
  "Not raised by the reviewer", "C18", "Tables 1 and 3\u20136, age groups",
    "\u201c51\u201360\u201d and \u201c\u226560\u201d",
    "The two labels overlap at 60. In the data the top group is >60.",
    "Moot after age is grouped \u226440 vs >40; otherwise label it >60.", "11"
)
mc_rows <- map_dfr(unique(ms_issues$grp), function(g)
  bind_rows(tibble(id = if (g == "Reproduced") "Printed numbers reproduced from the data"
                        else "Problems in the submitted copy that Reviewer 1 did not raise", header = TRUE),
            filter(ms_issues, grp == g) %>% select(id, where, submitted, found, action) %>%
              mutate(header = FALSE)))
hdrC <- which(mc_rows$header)
mc_flex <- mc_rows %>% select(-header) %>%
  mutate(across(everything(), ~ replace_na(.x, ""))) %>%
  flextable() %>%
  set_header_labels(id = "", where = "Where", submitted = "As submitted",
                    found = "What the data show", action = "Action") %>%
  merge_h_range(i = hdrC, j1 = 1, j2 = 5, part = "body") %>%
  add_footer_lines(c("Checked against Review/Submitted_Manuscript.pdf, the copy Reviewer 1 read. Printed values were typed from the PDF; everything they are compared with is computed in Section 5b of fix_reviewer1_issues.R.",
                     "The explainer page links each row to the reviewer comment it belongs to.")) %>%
  style_tab(group_rows = hdrC, indent_rows = integer(0), body_size = 8,
            widths = c(0.38, 1.17, 1.55, 2.4, 1.4)) %>%
  valign(valign = "top", part = "body") %>%
  bold(j = 1, part = "body") %>% color(j = 1, color = col_rule, part = "body")
ttlC <- "Check against the submitted manuscript: what reproduces, and what the reviewer did not raise"


# -----------------------------------------------------------------------------
# 11. Revised Figure 1: practice models (Firth AORs)
#     Okabe-Ito palette, no red (client request).
# -----------------------------------------------------------------------------
fig_dat <- rev_main %>% filter(startsWith(outcome, "prac")) %>%
  left_join(term_map, by = "term") %>% left_join(outcome_info, by = "outcome") %>%
  mutate(lab = paste0(variable, ": ", level, " (vs ", ref, ")"),
         lab = factor(lab, levels = rev(unique(paste0(term_map$variable, ": ", term_map$level,
                                                      " (vs ", term_map$ref, ")")))),
         sig = ifelse(ap < 0.05, "p < 0.05", "p \u2265 0.05"),
         facet = paste(cancer, "cancer screening practice"))
fig <- ggplot(fig_dat, aes(x = aor, y = lab, colour = sig)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey55") +
  geom_errorbarh(aes(xmin = alo, xmax = ahi), height = 0.25, linewidth = 0.7) +
  geom_point(size = 2.4) +
  facet_wrap(~ facet) +
  scale_x_log10() +
  scale_colour_manual(values = c("p < 0.05" = "#0072B2", "p \u2265 0.05" = "#E69F00"), name = NULL) +
  labs(x = "Adjusted odds ratio (95% profile penalized-likelihood CI, log scale)", y = NULL,
       caption = "Firth penalized logistic regression (Table 6). Reference categories in brackets. Age grouped \u226440 vs >40 years.") +
  theme_bw(base_size = 11) + theme(legend.position = "bottom")


# -----------------------------------------------------------------------------
# 12. Write outputs
# -----------------------------------------------------------------------------
logmsg("\n# 12. Outputs")
docx_path <- file.path(out_dir, "Reviewer1_corrected_tables.docx")
fig_path <- file.path(out_dir, "Figure1_revised_practice_models.png")
safe_write(ggsave(fig_path, fig, width = 10, height = 5.5, dpi = 300), fig_path)

# --- Document helpers --------------------------------------------------------
tx  <- function(x, size = 10.5, bold = FALSE, italic = FALSE, color = "#1F1F1F")
  ftext(x, fp_text(font.family = "Calibri", font.size = size, bold = bold, italic = italic, color = color))
par_ <- function(..., pb = 4, pt = 0, align = "left", kwn = FALSE, shade = NULL, bl = NULL)
  fpar(..., fp_p = fp_par(text.align = align, padding.bottom = pb, padding.top = pt, line_spacing = 1.05,
                          keep_with_next = kwn, shading.color = if (is.null(shade)) "transparent" else shade,
                          border.left = if (is.null(bl)) fp_border(width = 0) else bl,
                          padding.left = if (is.null(bl)) 0 else 8))
bullet <- function(doc, ..., shade = NULL, bl = NULL)
  body_add_fpar(doc, par_(tx("\u25AA  ", color = col_rule, bold = TRUE), ..., pb = 3, shade = shade, bl = bl))
caption <- function(doc, num, title)
  body_add_fpar(doc, par_(tx(paste0(num, "  "), size = 11.5, bold = TRUE, color = col_rule),
                          tx(title, size = 11.5, bold = TRUE), pb = 6, kwn = TRUE))
footer_blk <- block_list(fpar(
  ftext("Project 9 \u00b7 Prostate and colorectal screening KAP \u00b7 Reviewer 1 corrected results \u00b7 page ",
        fp_text(font.family = "Calibri", font.size = 8, color = "#7A7A7A")),
  run_word_field("PAGE", prop = fp_text(font.family = "Calibri", font.size = 8, color = "#7A7A7A")),
  fp_p = fp_par(text.align = "right")))
sect_props <- function(orient) prop_section(
  page_size = page_size(orient = orient),
  page_margins = page_mar(top = 0.75, bottom = 0.75, left = 0.68, right = 0.68, header = 0.4, footer = 0.4),
  type = "nextPage", footer_default = footer_blk)
sect <- function(orient) block_section(prop_section(
  page_size = page_size(orient = orient),
  page_margins = page_mar(top = 0.75, bottom = 0.75, left = 0.68, right = 0.68, header = 0.4, footer = 0.4),
  type = "nextPage", footer_default = footer_blk))

# --- Key numbers for the cover page -------------------------------------------
fh_k <- filter(orig_fit, outcome == "know_colon", term == "FamilyYes")
fh_p <- filter(orig_fit, outcome == "prac_colon", term == "FamilyYes")
n_chg <- sum(chg$changed, na.rm = TRUE)
sig_lines <- sig %>% left_join(term_map %>% select(term, variable, level, ref), by = "term") %>%
  mutate(txt = sprintf("%s: %s (%s vs %s), AOR %s", label, variable, level, ref, fmt_ci(aor, alo, ahi)))

doc <- read_docx() %>%
  body_add_fpar(par_(tx("PROJECT 9 \u00b7 REVIEWER 1 RESPONSE", size = 9, bold = TRUE, color = col_rule), pb = 2, pt = 0)) %>%
  body_add_fpar(par_(tx("Corrected results tables", size = 24, bold = TRUE), pb = 2, pt = 10)) %>%
  body_add_fpar(par_(tx("Knowledge and practice of prostate and colorectal cancer screening among physicians, Rangpur, Bangladesh (N = 414)",
                        size = 12, color = "#4A4A4A"), pb = 4)) %>%
  body_add_fpar(par_(tx(paste0("Generated by Review/fix_reviewer1_issues.R on ", format(Sys.Date(), "%d %B %Y"),
                               ". Every number is recomputed from Data/Knownledge_data2.dta."),
                        size = 9, italic = TRUE, color = "#7A7A7A"), pb = 10)) %>%
  body_add_fpar(par_(tx("What changed", size = 13, bold = TRUE, color = col_rule), pb = 6, kwn = TRUE)) %>%
  bullet(tx("Checked against the submitted manuscript. ", bold = TRUE),
         tx(sprintf("All %d printed estimates (Tables 5\u20136) and %d counts (Tables 3\u20134) reproduce from the data, so every \u2018submitted\u2019 value here is what the reviewer read. %d problems the reviewer did not raise are listed in Appendix B; two are in Table 1, which is now revised.",
                    nrow(ms_est), n_cnt, sum(ms_issues$grp != "Reproduced")))) %>%
  bullet(tx("Table 5 was the knowledge model under a practice title. ", bold = TRUE),
         tx(sprintf("Colorectal family history %.2f (%.2f\u2013%.2f) is a knowledge estimate; the practice estimate is %.2f (%.2f\u2013%.2f). Table 5 now reports knowledge and Table 6 practice.",
                    fh_k$or, fh_k$lo, fh_k$hi, fh_p$or, fh_p$lo, fh_p$hi))) %>%
  bullet(tx("Tables 3 and 4 now show prevalence (row) percentages. ", bold = TRUE),
         tx(sprintf("Example: good prostate practice among physicians aged \u226440 was printed as %.1f%%; the prevalence is %d/%d = %.1f%%.",
                    ex$submitted_column_pct, ex$revised_n_good, ex$revised_N_in_category, ex$revised_row_pct))) %>%
  bullet(tx("Sparse data handled. ", bold = TRUE),
         tx("Age grouped \u226440 vs >40 (removes the non-estimable 0.00 for >60), Firth penalized regression for the practice outcomes, and crude and adjusted odds ratios side by side.")) %>%
  bullet(tx("CIs and p-values now agree. ", bold = TRUE),
         tx("Both come from the same likelihood (profile CIs, likelihood-ratio p). Tables 3\u20134 p-values now use the tests the Methods name.")) %>%
  bullet(tx("Department coding corrected. ", bold = TRUE),
         tx(sprintf("16 physicians in Biochemistry, Community Medicine and Forensic Medicine had been coded as clinical. This alone changes three colorectal-practice results; in all, %d adjusted estimates cross p = 0.05 (amber rows in Appendix A).", n_chg)),
         shade = fill_chg) %>%
  body_add_fpar(par_(tx("Revised associations with p < 0.05", size = 13, bold = TRUE, color = col_rule),
                     pb = 6, pt = 10, kwn = TRUE))
for (l in sig_lines$txt) doc <- bullet(doc, tx(l))
doc <- doc %>%
  body_add_fpar(par_(tx("Contents", size = 13, bold = TRUE, color = col_rule), pb = 6, pt = 10, kwn = TRUE))
contents <- c("Table 1" = "Physician characteristics (revised: relative's age, recorded department and graduation)",
              "Table 3" = "Prevalence of good knowledge, with bivariable p-values",
              "Table 4" = "Prevalence of good practice, with bivariable p-values",
              "Table 5" = "Knowledge models: unadjusted and adjusted odds ratios",
              "Table 6" = "Practice models (Firth): unadjusted and adjusted odds ratios",
              "Figure 1" = "Adjusted odds ratios for good screening practice (Firth)",
              "Table S1" = "Events per parameter and model fit",
              "Table S2" = "Practice models: Firth vs maximum likelihood",
              "Table S3" = "Sensitivity analysis: imputed vs complete-case data",
              "Appendix A" = "Submitted vs revised adjusted odds ratios, term by term",
              "Appendix B" = "Check against the submitted manuscript",
              "Appendix C" = "Submitted column % vs revised row %")
for (k in names(contents))
  doc <- body_add_fpar(doc, par_(tx(paste0(k, "   "), size = 9.5, bold = TRUE, color = col_rule),
                                 tx(contents[[k]], size = 9.5), pb = 2))
doc <- doc %>%
  body_add_fpar(par_(tx("How to read the tables. ", size = 9, bold = TRUE),
                     tx("Shaded rows name a variable, indented rows its categories; p < 0.05 is bold on light blue; amber marks a change. Replace manuscript Tables 1 and 3\u20136 and Figure 1 (Table 2 is unchanged); S1\u2013S3 are supplementary; Appendices A\u2013C are for the authors and the response letter only.",
                        size = 9), pb = 4, pt = 12, shade = "#F3F5F7", bl = fp_border(color = col_rule, width = 3))) %>%
  body_end_block_section(sect("portrait")) %>%
  # Tables 1, 3, 4 (portrait)
  caption("Table 1", ttl1) %>% body_add_flextable(tab1, keepnext = TRUE) %>% body_add_break() %>%
  caption("Table 3", ttl3) %>% body_add_flextable(tab3, keepnext = TRUE) %>% body_add_break() %>%
  caption("Table 4", ttl4) %>% body_add_flextable(tab4, keepnext = TRUE) %>%
  body_end_block_section(sect("portrait")) %>%
  # Tables 5-6, Figure 1, S1 (landscape)
  caption("Table 5", ttl5) %>% body_add_flextable(tab5, keepnext = TRUE) %>% body_add_break() %>%
  caption("Table 6", ttl6) %>% body_add_flextable(tab6, keepnext = TRUE) %>% body_add_break() %>%
  caption("Figure 1", "Adjusted odds ratios for good prostate and colorectal cancer screening practice (Firth penalized logistic regression, Table 6)") %>%
  body_add_img(fig_path, width = 9.2, height = 5.06) %>%
  body_add_fpar(par_(tx("Points: adjusted odds ratios; bars: 95% profile penalized-likelihood CIs; log scale. Blue: p < 0.05; amber: p \u2265 0.05. Reference categories in brackets; age grouped \u226440 vs >40 years, so no age-category estimate is omitted.",
                        size = 8, color = "#4A4A4A"), pt = 4)) %>%
  body_add_break() %>%
  caption("Table S1", ttlS1) %>% body_add_flextable(tabS1, keepnext = TRUE) %>%
  body_end_block_section(sect("landscape")) %>%
  # S2, S3, Appendix A (portrait)
  caption("Table S2", ttlS2) %>% body_add_flextable(tabS2, keepnext = TRUE) %>% body_add_break() %>%
  caption("Table S3", ttlS3) %>% body_add_flextable(tabS3) %>% body_add_break() %>%
  caption("Appendix A", ttlA) %>% body_add_flextable(chg_flex) %>% body_add_break() %>%
  caption("Appendix B", ttlC) %>% body_add_flextable(mc_flex) %>%
  body_end_block_section(sect("portrait")) %>%
  # Appendix C (landscape)
  caption("Appendix C", ttlB) %>% body_add_flextable(pct_flex, keepnext = TRUE) %>%
  # The last section is the document default (ending it explicitly adds a blank page)
  body_set_default_section(sect_props("landscape"))
safe_write(print(doc, target = docx_path), docx_path)

safe_write(write.csv(model_changes, file.path(out_dir, "reviewer1_model_changes.csv"), row.names = FALSE),
           file.path(out_dir, "reviewer1_model_changes.csv"))
safe_write(write.csv(pct_changes, file.path(out_dir, "reviewer1_percentage_changes.csv"), row.names = FALSE),
           file.path(out_dir, "reviewer1_percentage_changes.csv"))
# -----------------------------------------------------------------------------
# 13. Interactive explainer (HTML)
#     reviewer1_explainer_template.html holds the page; this step injects the
#     numbers computed above as JSON, so the page never carries a hand-typed
#     estimate. Output: Reviewer1_response_explainer.html (self-contained).
# -----------------------------------------------------------------------------
tpl_path  <- file.path(out_dir, "reviewer1_explainer_template.html")
html_path <- file.path(out_dir, "Reviewer1_response_explainer.html")
if (file.exists(tpl_path)) {
  est <- function(res, series) res %>%
    transmute(outcome, term, series = series, or = aor, lo = alo, hi = ahi, p = ap)
  sub_age <- orig_fit %>% filter(startsWith(term, "age")) %>%
    transmute(outcome, term, series = "submitted", or, lo, hi, p = p_wald)
  sub_main <- orig_fit %>% filter(!startsWith(term, "age")) %>%
    transmute(outcome, term, series = "submitted", or, lo, hi, p = p_wald)
  clean <- function(df) df %>% mutate(across(c(or, lo, hi), ~ ifelse(is.finite(.x) & .x < 1e4 & .x > 1e-4, .x, NA)))
  estimates <- bind_rows(clean(sub_main), clean(sub_age),
                         est(rev_main, "revised"), est(rev_ml, "revised_ml"),
                         est(rev_cc, "complete_case"), est(rev_olddept, "old_dept"),
                         rev_main %>% transmute(outcome, term, series = "crude", or = cor, lo = clo, hi = chi, p = cp))
  dept_tab <- tibble(dept = dept_lab) %>% filter(!is.na(dept)) %>% count(dept) %>%
    mutate(submitted = ifelse(dept %in% non_clinical_submitted, "Non-clinical", "Clinical"),
           corrected = ifelse(dept %in% non_clinical_correct, "Non-clinical", "Clinical"))
  age_sep <- an %>% count(age4, prac_colon) %>% pivot_wider(names_from = prac_colon, values_from = n, values_fill = 0)
  fam <- map_dfr(c("know_colon", "prac_colon", "know_prostate", "prac_prostate"), function(o) {
    t <- table(an$Family, an[[o]])
    tibble(outcome = o, yes_good = t["Yes", "Good"], yes_poor = t["Yes", "Poor"],
           no_good = t["No", "Good"], no_poor = t["No", "Poor"])
  })
  payload <- list(
    generated = format(Sys.Date(), "%d %B %Y"),
    outcomes = outcome_info,
    terms = bind_rows(term_map %>% mutate(order = row_number()),
                      tibble(term = c("age41-50", "age51-60", "age60+"), variable = "Age (years)",
                             level = c("41\u201350", "51\u201360", ">60"), ref = "\u226440", order = 0.5)),
    estimates = estimates,
    pct = pct_changes,
    epv = epv, diagnostics = diag_tab %>% setNames(c("outcome", "estimator", "events", "k", "epv",
                                                       "hl", "r2", "auc", "vif")),
    dept = dept_tab, age_sep = age_sep, family = fam,
    n_cc = nrow(an_cc),
    phi = list(prostate = phi(an$know_ca_scrn, yn(raw$know_prost_scrn)),
               colorectal = phi(an$know_ca_scrn, yn(raw$know_colon_ca))),
    example = list(submitted = ex$submitted_column_pct, n = ex$revised_n_good,
                   N = ex$revised_N_in_category, row = ex$revised_row_pct),
    rel_age = list(n4555 = n_4555, n_nonmiss = n_age_rel, lt45 = as.vector(rel_tab[1]),
                   gt55 = as.vector(rel_tab[3]), lt45_printed = 14),
    # Section 5b: the check against the submitted manuscript
    ms = list(issues = ms_issues,
              n_est = nrow(ms_est), n_est_ok = sum(ms_est$ok),
              n_cnt = n_cnt, n_cnt_ok = n_cnt_ok,
              n_p = nrow(ms_biv), n_p_yates = sum(ms_biv$ok_yates), n_p_none = sum(!ms_biv$ok_any),
              biv_sub = ms_biv %>% select(outcome, var, printed, yates, pearson, fisher, ok_yates, ok_any),
              biv_rev = biv %>% select(outcome, var, label, p, test),
              n_female = sum(cov_raw$Sex == "Female"), n_female_dre = n_f_dre,
              dept_obs = list(nc = as.vector(obs_d[1]), cl = as.vector(obs_d[2]),
                              na = sum(is.na(cov_raw$dept_obs_correct))),
              grad_na = sum(is.na(cov_raw$dgrad_obs)))
  )
  json <- jsonlite::toJSON(payload, dataframe = "rows", na = "null", digits = 6, auto_unbox = TRUE)
  tpl  <- paste(readLines(tpl_path, encoding = "UTF-8"), collapse = "\n")
  html <- sub("/*__DATA__*/null", json, tpl, fixed = TRUE)
  safe_write(writeLines(html, html_path, useBytes = TRUE), html_path)
} else logmsg("  (no explainer template found; skipped the HTML)")

writeLines(log_lines, log_file)
cat("Log written to", log_file, "\n")
