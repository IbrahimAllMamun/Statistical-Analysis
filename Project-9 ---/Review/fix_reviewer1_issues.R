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
#                                     Appendices A-B (wide tables in landscape)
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
#      missing). The reviewer divided by 68. This needs a stated denominator,
#      not a different number.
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

make_prev_table <- function(domain_name, foot) {
  outs <- outcome_info %>% filter(domain == domain_name)
  # Two columns per cancer: n/N and % (95% CI)
  wide <- rp %>% filter(outcome %in% outs$outcome) %>%
    mutate(nN = sprintf("%d/%d", x, N),
           pc = sprintf("%.1f (%.1f\u2013%.1f)", row_pct, ci_lo, ci_hi)) %>%
    select(variable, level, outcome, nN, pc) %>%
    pivot_wider(names_from = outcome, values_from = c(nN, pc))
  rows <- map_dfr(desc_vars$label, function(lab) {
    bind_rows(tibble(variable = lab, level = lab, header = TRUE),
              wide %>% filter(variable == lab) %>% mutate(header = FALSE))
  }) %>%
    mutate(Characteristic = ifelse(header, level, recode(level, !!!lvl_label)))
  overall <- map(outs$outcome, function(o) {
    x <- sum(an[[o]] == "Good"); ci <- 100 * wilson(x, 414)
    c(sprintf("%d/414", x), sprintf("%.1f (%.1f\u2013%.1f)", 100 * x / 414, ci[1], ci[2]))
  })
  cols <- c(paste0(c("nN_", "pc_"), outs$outcome[1]), paste0(c("nN_", "pc_"), outs$outcome[2]))
  top <- tibble(Characteristic = "All physicians", header = TRUE)
  top[cols] <- as.list(c(overall[[1]], overall[[2]]))
  df <- bind_rows(top, rows %>% select(Characteristic, all_of(cols), header))
  hdr <- which(df$header)
  df <- df %>% select(-header) %>% mutate(across(everything(), ~ replace_na(.x, "")))
  flextable(df) %>%
    set_header_labels(values = setNames(c("Characteristic", rep(c("n/N", "% good (95% CI)"), 2)),
                                        names(df))) %>%
    add_header_row(values = c("", paste(outs$cancer, "cancer")), colwidths = c(1, 2, 2)) %>%
    hline(i = 1, j = 2:5, border = rule_thin, part = "header") %>%
    add_footer_lines(foot) %>%
    style_tab(group_rows = hdr, indent_rows = setdiff(seq_len(nrow(df)), hdr), num_cols = 2:5,
              widths = c(2.3, 0.85, 1.45, 0.85, 1.45))
}
foot_prev <- c(
  "Each row gives the prevalence of the good outcome within that group: n with good outcome / N physicians in the category, with the percentage and its Wilson score 95% CI. The submitted table showed column percentages instead (the share of all good-outcome physicians who fell in the category).",
  "Years since graduation (102 missing) and department (108 missing) include imputed values (multiple imputation by chained equations, single completed dataset). Department reclassified: Biochemistry, Community Medicine and Forensic Medicine are non-clinical (16 physicians were coded as clinical in the submitted tables).",
  "Prostate and colorectal scores use different items and cut-offs; prevalences are not directly comparable across the two cancers.")
tab3 <- make_prev_table("Knowledge", foot_prev)
tab4 <- make_prev_table("Practice", foot_prev)
ttl3 <- "Prevalence of good prostate and colorectal cancer screening knowledge by physician characteristics (N = 414)"
ttl4 <- "Prevalence of good prostate and colorectal cancer screening practice by physician characteristics (N = 414)"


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

# Appendix B: wide, one pair of columns per outcome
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
  bullet(tx("Table 5 was the knowledge model under a practice title. ", bold = TRUE),
         tx(sprintf("Colorectal family history %.2f (%.2f\u2013%.2f) is a knowledge estimate; the practice estimate is %.2f (%.2f\u2013%.2f). Table 5 now reports knowledge and Table 6 practice.",
                    fh_k$or, fh_k$lo, fh_k$hi, fh_p$or, fh_p$lo, fh_p$hi))) %>%
  bullet(tx("Tables 3 and 4 now show prevalence (row) percentages. ", bold = TRUE),
         tx(sprintf("Example: good prostate practice among physicians aged \u226440 was printed as %.1f%%; the prevalence is %d/%d = %.1f%%.",
                    ex$submitted_column_pct, ex$revised_n_good, ex$revised_N_in_category, ex$revised_row_pct))) %>%
  bullet(tx("Sparse data handled. ", bold = TRUE),
         tx("Age grouped \u226440 vs >40 (removes the non-estimable 0.00 for >60), Firth penalized regression for the practice outcomes, and crude and adjusted odds ratios side by side.")) %>%
  bullet(tx("CIs and p-values now agree. ", bold = TRUE),
         tx("Both come from the same (penalized) likelihood: profile CIs with likelihood-ratio p-values.")) %>%
  bullet(tx("Department coding corrected. ", bold = TRUE),
         tx("16 physicians in Biochemistry, Community Medicine and Forensic Medicine had been coded as clinical. This alone changes three colorectal-practice results."),
         shade = fill_chg) %>%
  bullet(tx(sprintf("%d adjusted estimates cross p = 0.05 ", n_chg), bold = TRUE),
         tx("between the submitted and revised analyses (amber rows in Appendix A).")) %>%
  body_add_fpar(par_(tx("Revised associations with p < 0.05", size = 13, bold = TRUE, color = col_rule),
                     pb = 6, pt = 10, kwn = TRUE))
for (l in sig_lines$txt) doc <- bullet(doc, tx(l))
doc <- doc %>%
  body_add_fpar(par_(tx("Contents", size = 13, bold = TRUE, color = col_rule), pb = 6, pt = 10, kwn = TRUE))
contents <- c("Table 3" = ttl3, "Table 4" = ttl4, "Table 5" = ttl5, "Table 6" = ttl6,
              "Figure 1" = "Adjusted odds ratios for good screening practice (Firth)",
              "Table S1" = ttlS1, "Table S2" = ttlS2, "Table S3" = ttlS3,
              "Appendix A" = ttlA, "Appendix B" = ttlB)
for (k in names(contents))
  doc <- body_add_fpar(doc, par_(tx(paste0(k, "   "), size = 9.5, bold = TRUE, color = col_rule),
                                 tx(contents[[k]], size = 9.5), pb = 2))
doc <- doc %>%
  body_add_fpar(par_(tx("How to read the tables. ", size = 9, bold = TRUE),
                     tx("Shaded rows name a variable; indented rows are its categories. Estimates with p < 0.05 are bold on light blue. Amber marks a change in significance. Replace manuscript Tables 3\u20136 and Figure 1 with the versions here; S1\u2013S3 are supplementary. Appendices A\u2013B are for the authors and the response letter only.",
                        size = 9), pb = 4, pt = 12, shade = "#F3F5F7", bl = fp_border(color = col_rule, width = 3))) %>%
  body_end_block_section(sect("portrait")) %>%
  # Tables 3-4 (portrait)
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
  caption("Appendix A", ttlA) %>% body_add_flextable(chg_flex) %>%
  body_end_block_section(sect("portrait")) %>%
  # Appendix B (landscape)
  caption("Appendix B", ttlB) %>% body_add_flextable(pct_flex, keepnext = TRUE) %>%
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
    rel_age = list(n4555 = n_4555, n_nonmiss = n_age_rel)
  )
  json <- jsonlite::toJSON(payload, dataframe = "rows", na = "null", digits = 6, auto_unbox = TRUE)
  tpl  <- paste(readLines(tpl_path, encoding = "UTF-8"), collapse = "\n")
  html <- sub("/*__DATA__*/null", json, tpl, fixed = TRUE)
  safe_write(writeLines(html, html_path, useBytes = TRUE), html_path)
} else logmsg("  (no explainer template found; skipped the HTML)")

writeLines(log_lines, log_file)
cat("Log written to", log_file, "\n")
