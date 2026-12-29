# =============================================================================
# Project 9 -- Prostate & colorectal cancer screening knowledge and practice
#              among physicians (Rangpur, Bangladesh; N = 414)
# fix_reviewer1_issues.R : final dataset, revised tables and explainer page
# -----------------------------------------------------------------------------
# Run from the project folder (paths are relative to it):
#   cd "Project-9 ---" && Rscript Review/fix_reviewer1_issues.R
# (needs a UTF-8 locale; on Linux: LC_ALL=C.UTF-8)
#
# DATA SOURCES
#   Data/Knownledge_data2.dta  raw questionnaire data (414 x 58)
#   Data/model_data.RDS        completed (imputed) dataset written by
#                              data_clean.R; also used to refit the submitted
#                              models for the "submitted vs revised" comparison
#   Data/data_with_score.RDS   cleaned names of self-reported cancers (Table 2)
#
# OUTPUTS (all in Review/)
#   Final_Dataset.xlsx                   the dataset behind every revised table;
#                                        this script writes it, reads it back
#                                        and computes every table from it
#   Reviewer1_corrected_tables.docx      summary, Tables 1, 3-6, Figure 1, S1-S2
#   Reviewer1_response_explainer.html    plain-language page with draft replies,
#                                        built from reviewer1_explainer_template.html
#   Figure1_revised_practice_models.png  revised Figure 1
#   reviewer1_model_changes.csv          submitted vs revised odds ratios
#   reviewer1_percentage_changes.csv     submitted column % vs revised row %
#   fix_reviewer1_log.txt                running log
#   (notes.md, written by hand, is the analyst's internal record)
#
# ANALYTIC DECISIONS
#   1. IMPUTED DATA ARE THE MAIN DATA. Years since graduation (102 blank) and
#      department (108 blank) take their values from the completed dataset made
#      by data_clean.R (mice, seed 123, completed dataset 5 of 5). No other
#      analysis variable has missing values. The log also records a
#      complete-case check; it is not part of the docx or the page.
#   2. DEPARTMENT GROUPING (R1 §5 asks what "non-clinical" means). data_clean.R
#      spells three departments differently from the data labels, so 16
#      physicians in Biochemistry, Community Medicine and Forensic Medicine
#      were counted as clinical. They are non-clinical here (82, was 66).
#   3. TABLE 5 (R1 §1). The submitted "practice" Table 5 is the knowledge model
#      under the wrong title. Table 5 = knowledge, Table 6 = practice.
#   4. PERCENTAGES (R1 §8). Tables 3-4 show n good / N in the group (row %).
#   5. SPARSE DATA (R1 §6). Age is grouped <=40 vs >40 (no physician over 60 had
#      good colorectal practice, so that odds ratio could not be estimated).
#      Practice models use Firth's penalized likelihood (Heinze & Schemper
#      2002); knowledge models have enough events and use ordinary logistic
#      regression.
#   6. CI AND P-VALUE (R1 §7). Both now come from the same likelihood (profile
#      CI and likelihood-ratio p), so they always agree.
#   7. TABLE 1 (R1 §9). 4 relatives with no recorded age had been counted as
#      <45 years; they now have their own row.
#
# Firth fits use a self-contained implementation (Section 6), so logistf is not
# required. Section 8 checks it against logistf or brglm2 when installed.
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
# 2. Score points, scores and outcomes from the questionnaire items
#    Rules = Materials/Colon_Prostate_Scoring_Method.docx (same as
#    data_clean.R). A blank interval or starting age scores 0.
# -----------------------------------------------------------------------------
pt <- function(cond) as.integer(!is.na(cond) & cond)
points <- tibble(
  pk_awareness         = pt(yn(raw$know_prost_scrn) == 1),
  pk_start_age         = pt(raw$ageproscs >= 50),
  pk_interval          = pt(raw$interproscs %in% 1),
  pk_early_detection   = pt(yn(raw$att_prost_scrn) == 1),
  ck_awareness         = pt(yn(raw$know_colon_ca) == 1),
  ck_start_age         = pt(raw$age_colon_ca >= 45),
  ck_interval          = pt(raw$intecolocas %in% 3),
  ck_early_detection   = pt(yn(raw$att_colon_ca) == 1),
  ck_test              = pt(yn(raw$do_colonoscopy) == 1),
  ck_test_interval     = pt(raw$intercolonos %in% 3),
  pp_test              = pt(yn(raw$do_dre_psa) == 1),
  pp_test_interval     = pt(raw$interpsadre %in% c(1, 2)),
  pp_family            = pt(yn(raw$pros_scrn_family) == 1),
  pp_family_interval   = pt(raw$iprosf %in% c(1, 2)),
  pp_patients          = pt(yn(raw$pros_scrn_patient) == 1),
  pp_patients_interval = pt(raw$interprospt %in% c(1, 2)),
  cp_family            = pt(yn(raw$colon_scrn_family) == 1),
  cp_family_interval   = pt(raw$intercolonfamil %in% 3),
  cp_patients          = pt(yn(raw$colon_scrn_patient) == 1),
  cp_patients_interval = pt(raw$intercolonspt %in% 3)
)
# cut = lowest score counted as good (half of the maximum), as in data_clean.R
score_info <- tribble(
  ~prefix, ~outcome,        ~score_label,           ~max, ~cut,
  "pk",    "know_prostate", "Prostate knowledge",   4,    2,
  "ck",    "know_colon",    "Colorectal knowledge", 6,    3,
  "pp",    "prac_prostate", "Prostate practice",    6,    3,
  "cp",    "prac_colon",    "Colorectal practice",  4,    2)
item_info <- tribble(
  ~item,                  ~question,                                                        ~rule,
  "pk_awareness",         "Knows about prostate cancer screening",                          "Yes",
  "pk_start_age",         "Age to start screening",                                         "50 years or older",
  "pk_interval",          "Screening interval",                                             "1 year",
  "pk_early_detection",   "Thinks prostate cancer can be found early by screening",         "Yes",
  "ck_awareness",         "Knows about colorectal cancer screening",                        "Yes",
  "ck_start_age",         "Age to start screening",                                         "45 years or older",
  "ck_interval",          "Screening interval",                                             "3 years",
  "ck_early_detection",   "Thinks colorectal cancer can be found early by screening",       "Yes",
  "ck_test",              "Colonoscopy, stool DNA or fecal immunochemical test as screening test", "Yes",
  "ck_test_interval",     "Interval of that test",                                          "3 years",
  "pp_test",              "DRE or PSA as screening test",                                   "Yes",
  "pp_test_interval",     "Interval of DRE or PSA",                                         "2 years or less",
  "pp_family",            "Advises family members to be screened",                          "Yes",
  "pp_family_interval",   "Interval advised to family members",                             "2 years or less",
  "pp_patients",          "Advises patients to be screened",                                "Yes",
  "pp_patients_interval", "Interval advised to patients",                                   "2 years or less",
  "cp_family",            "Advises family members to be screened",                          "Yes",
  "cp_family_interval",   "Interval advised to family members",                             "3 years",
  "cp_patients",          "Advises patients to be screened",                                "Yes",
  "cp_patients_interval", "Interval advised to patients",                                   "3 years") %>%
  mutate(prefix = substr(item, 1, 2)) %>% left_join(score_info, by = "prefix")
stopifnot(identical(item_info$item, names(points)))

scores <- map_dfc(set_names(score_info$prefix, paste0(score_info$outcome, "_score")),
                  ~ as.numeric(rowSums(points[startsWith(names(points), .x)])))
outcomes <- map2_dfc(set_names(paste0(score_info$outcome, "_score"), score_info$outcome), score_info$cut,
                     ~ factor(ifelse(scores[[.x]] >= .y, "Good", "Poor"), levels = c("Poor", "Good")))
outcome_info <- tribble(
  ~outcome,        ~label,                                      ~domain,     ~cancer,
  "know_prostate", "Good prostate cancer screening knowledge",  "Knowledge", "Prostate",
  "know_colon",    "Good colorectal cancer screening knowledge","Knowledge", "Colorectal",
  "prac_prostate", "Good prostate cancer screening practice",   "Practice",  "Prostate",
  "prac_colon",    "Good colorectal cancer screening practice", "Practice",  "Colorectal"
)
logmsg("\n# 2. Outcomes from the questionnaire items")
for (o in outcome_info$outcome)
  logmsg(sprintf("  %-14s good = %3d / 414 (%.1f%%)", o, sum(outcomes[[o]] == "Good"),
                 100 * mean(outcomes[[o]] == "Good")))


# -----------------------------------------------------------------------------
# 3. Characteristics from the raw data
# -----------------------------------------------------------------------------
# Spellings as stored in the .dta value labels (decision 2)
non_clinical_correct <- c("Anatomy", "Physiology", "Biochemstry", "Community Medicine",
                          "Forensic Medicine", "Pharmacology", "Pathology", "Microbiology")
yes_no <- function(x) ifelse(yn(x) == 1, "Yes", "No")

desig <- as.character(as_factor(raw$post))
cov_raw <- tibble(
  age_years   = as.numeric(raw$age),
  age4        = as.character(cut(raw$age, c(-Inf, 40, 50, 60, Inf),
                                 labels = c("<=40", "41-50", "51-60", "60+"))),
  Sex         = ifelse(yn(raw$Sex) == 1, "Male", "Female"),
  desig3      = case_when(desig %in% c("Professor", "Associate Professor") ~ "Senior",
                          desig %in% c("Assistant Professor", "Consulttant", "Consultant") ~ "Mid-level",
                          !is.na(desig) ~ "Junior"),
  Family      = yes_no(raw$Family),
  dx_self_cancer = yes_no(raw$dx_self_cancer),
  know_ca_scrn   = yes_no(raw$know_ca_scrn),
  att_ca_scrn    = yes_no(raw$att_ca_scrn),
  dgrad_obs   = as.character(cut(raw$dgraduation, c(-Inf, 5, 10, Inf), labels = c("<6", "6-10", ">10"))),
  dept_obs    = ifelse(is.na(dept_lab), NA,
                       ifelse(dept_lab %in% non_clinical_correct, "Non-clinical", "Clinical"))
)


# -----------------------------------------------------------------------------
# 4. Final dataset: check against the completed dataset, build, write, read back
# -----------------------------------------------------------------------------
locked <- readRDS("Data/model_data.RDS")
logmsg("\n# 4. Final dataset")
chk <- function(name, a, b) {
  ok <- identical(as.character(a), as.character(b))
  logmsg(sprintf("  %-46s %s", name, if (ok) "identical" else "MISMATCH")); ok
}
g_ok <- !is.na(cov_raw$dgrad_obs)
ok <- c(chk("prostate knowledge vs model_data.RDS", outcomes$know_prostate, locked$know_prostate),
        chk("colorectal knowledge", outcomes$know_colon,    locked$know_colon),
        chk("prostate practice",    outcomes$prac_prostate, locked$prac_prostate),
        chk("colorectal practice",  outcomes$prac_colon,    locked$prac_colon),
        chk("age group (row alignment)", cov_raw$age4, locked$age),
        chk("sex", cov_raw$Sex, locked$Sex),
        chk("family history", cov_raw$Family, locked$Family),
        chk("years since graduation, observed rows", cov_raw$dgrad_obs[g_ok], locked$dgraduation[g_ok]))
if (!all(ok)) stop("Raw re-derivation does not reproduce model_data.RDS; stop and inspect.")

locked_dept <- str_replace(as.character(locked$dept), "Non Clinical", "Non-clinical")
self <- readRDS("Data/data_with_score.RDS")                 # same row order as raw
stopifnot(identical(as.character(self$Sex), cov_raw$Sex))
type_grp <- c(Breast = "Female reproductive", Cervix = "Female reproductive", Ovarian = "Female reproductive",
              prostate = "Male reproductive/genitourinary", urinary = "Male reproductive/genitourinary",
              colon = "Gastrointestinal/hepatobiliary", liver = "Gastrointestinal/hepatobiliary",
              HCC = "Gastrointestinal/hepatobiliary", Lung = "Respiratory/head-neck",
              Larynx = "Respiratory/head-neck", CML = "Haematological")
yrs <- function(x) paste(x, "years")

final <- tibble(
  id                     = seq_len(nrow(raw)),
  age_years              = cov_raw$age_years,
  age_group              = yrs(recode(cov_raw$age4, "60+" = ">60")),
  age_group_model        = yrs(ifelse(cov_raw$age_years <= 40, "<=40", ">40")),
  sex                    = cov_raw$Sex,
  designation            = cov_raw$desig3,
  department             = coalesce(cov_raw$dept_obs, locked_dept),
  years_since_graduation = yrs(coalesce(cov_raw$dgrad_obs, as.character(locked$dgraduation))),
  family_history         = cov_raw$Family,
  relative_age_at_diagnosis = case_when(cov_raw$Family == "No" ~ "Not applicable",
                                        is.na(raw$agecancer)   ~ "Not recorded",
                                        raw$agecancer < 45     ~ "<45 years",
                                        raw$agecancer <= 55    ~ "45-55 years",
                                        TRUE                   ~ ">55 years"),
  personal_history       = cov_raw$dx_self_cancer,
  personal_cancer_type   = coalesce(unname(type_grp[as.character(self$nameselfcan)]), "Not applicable"),
  personal_cancer_duration = coalesce(yrs(ifelse(is.na(self$durationscan), NA, as.character(self$durationscan))) %>%
                                        na_if("NA years"), "Not applicable"),
  screening_awareness    = cov_raw$know_ca_scrn,
  perceived_usefulness   = cov_raw$att_ca_scrn
) %>%
  bind_cols(points) %>%
  bind_cols(scores %>% rename_with(~ sub("^(know|prac)_(.*)_score$", "\\1_\\2_score", .x))) %>%
  bind_cols(outcomes %>% mutate(across(everything(), as.character)))
stopifnot(!anyNA(final), nrow(final) == 414)

guide <- bind_rows(
  tribble(
    ~Variable, ~Meaning, ~Values,
    "id", "Row number of the physician", "1-414",
    "age_years", "Age in years", "Number",
    "age_group", "Age group used in Tables 1, 3 and 4", "<=40, 41-50, 51-60, >60 years",
    "age_group_model", "Age group used in the regression models (Tables 5 and 6)", "<=40, >40 years",
    "sex", "Sex", "Male, Female",
    "designation", "Professional level", "Senior = Professor, Associate Professor; Mid-level = Assistant Professor, Consultant; Junior = Registrar, Assistant Registrar, Medical Officer, RP/RS",
    "department", "Department group", "Non-clinical = Anatomy, Physiology, Biochemistry, Community Medicine, Forensic Medicine, Pharmacology, Pathology, Microbiology; Clinical = all others",
    "years_since_graduation", "Years since graduation", "<6, 6-10, >10 years",
    "family_history", "Family history of cancer", "Yes, No",
    "relative_age_at_diagnosis", "Relative's age when cancer was diagnosed", "<45, 45-55, >55 years; Not recorded; Not applicable = no family history",
    "personal_history", "Physician ever diagnosed with cancer", "Yes, No",
    "personal_cancer_type", "Type of the physician's own cancer (groups of Table 2)", "Five groups; Not applicable = no personal history",
    "personal_cancer_duration", "Years since the physician's own diagnosis", "<5, 5-10, >10 years; Not applicable = no personal history",
    "screening_awareness", "Knows about cancer screening in general (one question)", "Yes, No",
    "perceived_usefulness", "Thinks cancer screening is useful (one question)", "Yes, No"),
  item_info %>% transmute(Variable = item, Meaning = paste0(score_label, ": ", question),
                          Values = paste0("1 = ", rule, "; 0 = otherwise")),
  score_info %>% transmute(Variable = paste0(outcome, "_score"), Meaning = paste(score_label, "score (sum of its points)"),
                           Values = paste0("0-", max)),
  score_info %>% transmute(Variable = outcome, Meaning = paste0(score_label, ", good or poor"),
                           Values = paste0("Good = score of ", cut, " or more out of ", max, "; Poor = lower score")))
stopifnot(identical(guide$Variable, names(final)))

xlsx_path <- file.path(out_dir, "Final_Dataset.xlsx")
wb <- openxlsx::createWorkbook()
hs <- openxlsx::createStyle(fontName = "Calibri", fontSize = 11, textDecoration = "bold", fgFill = "#E6F0F8",
                            border = "bottom", borderColour = "#0072B2", valign = "center", wrapText = TRUE)
openxlsx::addWorksheet(wb, "Final data")
openxlsx::writeData(wb, 1, final, headerStyle = hs, withFilter = TRUE)
openxlsx::freezePane(wb, 1, firstActiveRow = 2, firstActiveCol = 2)
openxlsx::setColWidths(wb, 1, seq_along(final), pmin(32, pmax(nchar(names(final)) + 4,
                       map_int(final, ~ max(nchar(as.character(.x)))) + 2)))
openxlsx::addWorksheet(wb, "Variable guide")
openxlsx::writeData(wb, 2, guide, headerStyle = hs)
openxlsx::addStyle(wb, 2, openxlsx::createStyle(wrapText = TRUE, valign = "top"),
                   rows = seq_len(nrow(guide)) + 1, cols = 1:3, gridExpand = TRUE)
openxlsx::setColWidths(wb, 2, 1:3, c(28, 62, 80)); openxlsx::freezePane(wb, 2, firstRow = TRUE)
# openxlsx leaves links to drawings that do not exist, which stops some readers
# (e.g. Python) from opening the file. Remove those links before saving.
save_xlsx <- function(wb, path) {
  d <- tempfile("xlsx"); dir.create(d); f0 <- file.path(d, "raw.xlsx"); x <- file.path(d, "x")
  openxlsx::saveWorkbook(wb, f0, overwrite = TRUE); utils::unzip(f0, exdir = x)
  strip <- function(f, pattern) { p <- file.path(x, f)
    writeLines(gsub(pattern, "", paste(readLines(p, warn = FALSE), collapse = "\n")), p, useBytes = TRUE) }
  for (f in list.files(file.path(x, "xl/worksheets/_rels")))
    strip(file.path("xl/worksheets/_rels", f), "<Relationship [^>]*rawings/[^>]*/>")
  strip("[Content_Types].xml", "<Override [^>]*/drawings/[^>]*/>")
  z <- file.path(d, "clean.xlsx")
  zip::zip(z, list.files(x, all.files = TRUE, recursive = TRUE), root = x)
  if (!file.copy(z, path, overwrite = TRUE)) stop("file is locked")
}
safe_write(save_xlsx(wb, xlsx_path), xlsx_path)

# Everything from here on uses the file that was just written.
fd <- as_tibble(openxlsx::read.xlsx(xlsx_path, sheet = "Final data"))
stopifnot(isTRUE(all.equal(as.data.frame(fd), as.data.frame(final), check.attributes = FALSE)))
no_yrs <- function(x) str_remove(x, " years$")
yn_f   <- function(x) factor(x, levels = c("No", "Yes"))
gp_f   <- function(x) factor(x, levels = c("Poor", "Good"))
an <- fd %>% transmute(
  age4 = factor(no_yrs(age_group), levels = c("<=40", "41-50", "51-60", ">60")),
  age2 = factor(no_yrs(age_group_model), levels = c("<=40", ">40")),
  Sex  = factor(sex, levels = c("Male", "Female")),
  desig3 = factor(designation, levels = c("Senior", "Mid-level", "Junior")),
  Family = yn_f(family_history), rel_age = no_yrs(relative_age_at_diagnosis),
  dgraduation = factor(no_yrs(years_since_graduation), levels = c("<6", "6-10", ">10")),
  dx_self_cancer = yn_f(personal_history),
  know_ca_scrn = yn_f(screening_awareness), att_ca_scrn = yn_f(perceived_usefulness),
  dept = factor(department, levels = c("Non-clinical", "Clinical")),
  know_prostate = gp_f(know_prostate), know_colon = gp_f(know_colon),
  prac_prostate = gp_f(prac_prostate), prac_colon = gp_f(prac_colon))
logmsg("  Final dataset: ", nrow(fd), " physicians x ", ncol(fd), " variables, no blank cells; read back identical")
logmsg("  Imputed values used: years since graduation ", sum(!g_ok), ", department ", sum(is.na(cov_raw$dept_obs)))
logmsg("  Department Non-clinical/Clinical = ", paste(table(an$dept), collapse = "/"),
       " (submitted ", paste(table(locked_dept)[c("Non-clinical", "Clinical")], collapse = "/"), "); ",
       sum(as.character(an$dept) != locked_dept), " physicians regrouped (decision 2)")
logmsg("  Table 2 (unchanged) check, cancer types: ", paste(names(table(fd$personal_cancer_type)),
       table(fd$personal_cancer_type), collapse = "; "))

rel_n <- table(factor(an$rel_age, levels = c("<45", "45-55", ">55", "Not recorded")))
n_age_rel <- sum(rel_n[1:3]); n_rel_na <- rel_n[["Not recorded"]]
phi <- function(a, b) cor(as.numeric(a == "Yes"), b)
phi_p <- phi(an$know_ca_scrn, fd$pk_awareness); phi_c <- phi(an$know_ca_scrn, fd$ck_awareness)
logmsg(sprintf("  Relative's age 45-55: %d/%d = %.1f%%; %d not recorded", rel_n[["45-55"]], n_age_rel,
               100 * rel_n[["45-55"]] / n_age_rel, n_rel_na))
logmsg(sprintf("  General awareness vs disease-specific awareness item: phi = %.2f (prostate), %.2f (colorectal)", phi_p, phi_c))


# -----------------------------------------------------------------------------
# 5. Refit the submitted models, for the "submitted vs revised" comparison only
#    (age in 4 groups, submitted department grouping, profile CI + Wald p)
# -----------------------------------------------------------------------------
covs_orig <- "age + Sex + Family + dgraduation + dx_self_cancer + know_ca_scrn + att_ca_scrn + dept"
locked_mod <- locked %>% mutate(across(c(Family, dx_self_cancer, know_ca_scrn, att_ca_scrn),
                                       ~ relevel(factor(.x), ref = "No")))
orig_fit <- map_dfr(outcome_info$outcome, function(o) {
  m  <- suppressWarnings(glm(as.formula(paste(o, "~", covs_orig)), data = locked_mod, family = binomial))
  ci <- suppressMessages(suppressWarnings(confint(m)))
  sm <- summary(m)$coefficients
  tibble(outcome = o, term = rownames(sm)[-1], or = exp(sm[-1, 1]), lo = exp(ci[-1, 1]),
         hi = exp(ci[-1, 2]), p_wald = sm[-1, 4])
})
crude2x2 <- function(o) {
  t <- table(an$Family, an[[o]])
  (t["Yes", "Good"] / t["Yes", "Poor"]) / (t["No", "Good"] / t["No", "Poor"])
}
logmsg("\n# 5. Table 5 check: colorectal family history")
fh_k <- filter(orig_fit, outcome == "know_colon", term == "FamilyYes")
fh_p <- filter(orig_fit, outcome == "prac_colon", term == "FamilyYes")
logmsg("  knowledge model ", fmt_ci(fh_k$or, fh_k$lo, fh_k$hi), " = printed in the 'practice' Table 5; practice model ",
       fmt_ci(fh_p$or, fh_p$lo, fh_p$hi))
logmsg(sprintf("  simple odds ratios: knowledge %.2f, practice %.2f", crude2x2("know_colon"), crude2x2("prac_colon")))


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
# 7. Tables 1, 3 and 4
# -----------------------------------------------------------------------------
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
               "6-10" = "6\u201310", "45-55" = "45\u201355", "Non-clinical" = "Non-clinical")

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
  mutate(age4 = recode(age4, "60+" = ">60"), dept = factor(str_replace(as.character(dept), "Non Clinical", "Non-clinical"),
                       levels = c("Non-clinical", "Clinical")))
cp <- map_dfr(outcome_info$outcome, ~ col_pct(locked_desc, .x))

pct_changes <- rp %>%
  left_join(cp, by = c("var", "level", "outcome")) %>%
  mutate(across(c(n_good_sub, col_pct), ~ replace_na(.x, 0))) %>%
  left_join(outcome_info %>% select(outcome, domain, cancer), by = "outcome") %>%
  transmute(table = ifelse(domain == "Knowledge", "Table 3", "Table 4"),
            cancer, variable, level,
            submitted_n_good = n_good_sub, submitted_column_pct = round(col_pct, 1),
            revised_n_good = x, revised_N_in_category = N,
            revised_row_pct = round(row_pct, 1),
            row_pct_95ci = sprintf("%.1f-%.1f", ci_lo, ci_hi),
            n_changed = ifelse(submitted_n_good != x, "yes (department grouping)", ""))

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

ex <- filter(pct_changes, cancer == "Prostate", table == "Table 4", level == "<=40")
logmsg("\n# 7. Tables 3-4")
logmsg(sprintf("  Reviewer's example: age <=40, good prostate practice: submitted %.1f%% (column), revised %d/%d = %.1f%% (row)",
               ex$submitted_column_pct, ex$revised_n_good, ex$revised_N_in_category, ex$revised_row_pct))

# Test for each characteristic, as the Methods describe it: Pearson chi-square,
# or Fisher's exact test when any expected count is below 5.
biv_test <- function(o, v) {
  t <- table(an[[v]], an[[o]])
  e <- suppressWarnings(chisq.test(t, correct = FALSE)$expected)
  if (any(e < 5)) fisher.test(t)$p.value else suppressWarnings(chisq.test(t, correct = FALSE)$p.value)
}
biv <- expand_grid(outcome = outcome_info$outcome, var = desc_vars$var) %>%
  mutate(p = map2_dbl(outcome, var, biv_test)) %>% left_join(desc_vars, by = "var")
for (o in outcome_info$outcome) with(filter(biv, outcome == o),
  logmsg(sprintf("    p-values %-14s %s", o, paste0(var, " ", fmt_p(p), collapse = "; "))))

make_prev_table <- function(domain_name) {
  outs <- outcome_info %>% filter(domain == domain_name)
  wide <- rp %>% filter(outcome %in% outs$outcome) %>%
    mutate(nN = sprintf("%d/%d", x, N),
           pc = sprintf("%.1f (%.1f\u2013%.1f)", row_pct, ci_lo, ci_hi)) %>%
    select(variable, level, outcome, nN, pc) %>%
    pivot_wider(names_from = outcome, values_from = c(nN, pc))
  pw <- biv %>% filter(outcome %in% outs$outcome) %>% transmute(label, outcome, p = fmt_p(p)) %>%
    pivot_wider(names_from = outcome, values_from = p, names_prefix = "p_")
  rows <- map_dfr(desc_vars$label, function(lab)
    bind_rows(tibble(variable = lab, level = lab, header = TRUE) %>% left_join(pw, by = c("variable" = "label")),
              wide %>% filter(variable == lab) %>% mutate(header = FALSE))) %>%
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
  ft <- flextable(df) %>%
    set_header_labels(values = setNames(c("Characteristic", rep(c("n/N", "% good (95% CI)", "p"), 2)), names(df))) %>%
    add_header_row(values = c("", paste(outs$cancer, "cancer")), colwidths = c(1, 3, 3)) %>%
    hline(i = 1, j = 2:7, border = rule_thin, part = "header") %>%
    add_footer_lines(c(
      "n/N = physicians with a good score / all physicians in that row. The percentage is n divided by N. CI = confidence interval (Wilson).",
      "p: Pearson chi-square test, or Fisher's exact test when an expected count was below 5 (age). Bold on blue: p < 0.05.",
      paste0("Good ", tolower(domain_name), ": at least ", score_info$cut[score_info$outcome == outs$outcome[1]], " of ",
             score_info$max[score_info$outcome == outs$outcome[1]], " points (prostate) and ",
             score_info$cut[score_info$outcome == outs$outcome[2]], " of ", score_info$max[score_info$outcome == outs$outcome[2]],
             " points (colorectal). The two scores use different questions, so do not compare the two cancers."))) %>%
    style_tab(group_rows = hdr, indent_rows = setdiff(seq_len(nrow(df)), hdr), num_cols = 2:7,
              widths = c(2.05, 0.68, 1.27, 0.48, 0.68, 1.27, 0.48))
  for (j in c(4, 7)) {
    pv <- df[[j]]; ft <- mark_sig(ft, which(pv == "<0.001" | suppressWarnings(as.numeric(pv)) < 0.05), j)
  }
  ft
}
tab3 <- make_prev_table("Knowledge"); tab4 <- make_prev_table("Practice")
ttl3 <- "Good prostate and colorectal cancer screening knowledge by physician characteristics (N = 414)"
ttl4 <- "Good prostate and colorectal cancer screening practice by physician characteristics (N = 414)"

# --- Table 1 -------------------------------------------------------------------
pc1 <- function(n, d) sprintf("%d (%.1f)", n, 100 * n / d)
t1_rows <- function(label, tab, denom, extra = NULL)
  bind_rows(tibble(Characteristic = label, Value = "", header = TRUE),
            tibble(Characteristic = recode(names(tab), !!!lvl_label), Value = pc1(as.vector(tab), denom), header = FALSE),
            if (!is.null(extra)) tibble(Characteristic = "Not recorded", Value = as.character(extra), header = FALSE))
t1 <- bind_rows(
  t1_rows("Age (years)", table(an$age4), 414),
  t1_rows("Sex", table(an$Sex), 414),
  t1_rows("Family history of cancer", table(an$Family)["Yes"], 414),
  t1_rows(sprintf("Relative's age at diagnosis (years), n = %d", n_age_rel), rel_n[1:3], n_age_rel, extra = n_rel_na),
  t1_rows("Department", table(an$dept), 414),
  t1_rows("Professional designation", table(an$desig3), 414),
  t1_rows("Years since graduation", table(an$dgraduation), 414)) %>%
  mutate(Characteristic = recode(Characteristic, "Senior" = "Senior physicians", "Mid-level" = "Mid-level physicians",
                                 "Junior" = "Junior physicians"))
hdr1 <- which(t1$header)
tab1 <- t1 %>% select(-header) %>% flextable() %>%
  set_header_labels(Characteristic = "Characteristic", Value = "n (%)") %>%
  add_footer_lines(c(
    "Percentages are of all 414 physicians, except relative's age at diagnosis.",
    sprintf("Relative's age at diagnosis: %d physicians had a family history of cancer; the age was recorded for %d, and percentages use these %d.",
            sum(an$Family == "Yes"), n_age_rel, n_age_rel),
    "Non-clinical: Anatomy, Physiology, Biochemistry, Community Medicine, Forensic Medicine, Pharmacology, Pathology and Microbiology. Clinical: all other departments.",
    "Senior: Professor, Associate Professor. Mid-level: Assistant Professor, Consultant. Junior: Registrar, Assistant Registrar, Medical Officer, RP/RS.")) %>%
  style_tab(group_rows = hdr1, indent_rows = setdiff(seq_len(nrow(t1)), hdr1), num_cols = 2, widths = c(4.2, 1.7))
ttl1 <- "Characteristics of participating physicians (N = 414)"


# -----------------------------------------------------------------------------
# 8. Regression models (Tables 5 and 6)
#    The same eight variables as submitted. Knowledge: ordinary (ML) logistic
#    regression. Practice: Firth. Unadjusted = one variable at a time.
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

rev_main <- run_models(an)
rev_ml   <- run_models(an, firth_all = FALSE)               # engine check only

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

# For the record (log only): effect of the department grouping, and the same
# models without imputed values.
log_flips <- function(res, what) {
  d <- left_join(rev_main %>% select(outcome, term, p_main = ap, aor, alo, ahi),
                 res %>% select(outcome, term, p2 = ap, a2 = aor, l2 = alo, h2 = ahi), by = c("outcome", "term")) %>%
    filter((p_main < 0.05) != (p2 < 0.05))
  logmsg("  ", what)
  for (i in seq_len(nrow(d))) with(d[i, ], logmsg(sprintf("    %-14s %-18s main %s, p = %s | here %s, p = %s", outcome, term,
    fmt_ci(aor, alo, ahi), fmt_p(p_main), fmt_ci(a2, l2, h2), fmt_p(p2))))
}
log_flips(run_models(mutate(an, dept = factor(locked_dept, levels = levels(an$dept)))),
          "Submitted department grouping: terms that cross p = 0.05")
cc <- g_ok & !is.na(cov_raw$dept_obs)
log_flips(run_models(an[cc, ]), sprintf("Complete cases only (n = %d): terms that cross p = 0.05", sum(cc)))
logmsg("  CI-vs-p disagreements in the revised models: ",
       sum((rev_main$ap < 0.05) != (rev_main$alo > 1 | rev_main$ahi < 1)))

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
  "COR = crude odds ratio (one variable at a time). AOR = adjusted odds ratio (all eight variables together). CI = confidence interval. An odds ratio above 1 means a good score is more likely than in the reference group; below 1, less likely.",
  "Age has two groups because very few physicians were over 50 (35 aged 51\u201360 and 7 over 60).",
  "General cancer-screening awareness and perceived usefulness are single yes/no questions, not scores.")
ttl5 <- "Factors associated with good prostate and colorectal cancer screening knowledge (N = 414)"
ttl6 <- "Factors associated with good prostate and colorectal cancer screening practice (N = 414)"
tab5 <- reg_flex(rev_main, filter(outcome_info, domain == "Knowledge"), c(foot_common,
  "Logistic regression with profile-likelihood 95% CIs and likelihood-ratio p-values."))
tab6 <- reg_flex(rev_main, filter(outcome_info, domain == "Practice"), c(foot_common,
  sprintf("Firth penalized logistic regression, suited to outcomes with few events (good practice: %d prostate, %d colorectal), with profile penalized-likelihood 95%% CIs and penalized likelihood-ratio p-values.",
          epv$events[3], epv$events[4]),
  "Wide intervals, such as awareness for prostate practice, mean the size of the association is uncertain."))


# -----------------------------------------------------------------------------
# 9. Supplementary tables: S1 model fit, S2 score questions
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

names(diag_tab)[6:9] <- c("Hosmer\u2013Lemeshow \u03c7\u00b2 (df), p", "Nagelkerke R\u00b2", "AUC (95% CI)", "Max VIF")
tabS1 <- diag_tab %>% mutate(Estimator = recode(Estimator, ML = "Logistic")) %>% flextable() %>%
  set_header_labels(Estimator = "Model") %>%
  add_footer_lines(c("Events = physicians in the smaller outcome group. k = number of estimated odds ratios (11 in the submitted models). EPV = events per estimated odds ratio; about 10 or more is usually preferred.",
                     "Hosmer\u2013Lemeshow p > 0.05: no sign of poor fit. AUC: 0.5 = no better than chance, 1 = perfect. VIF = variance inflation factor; values below 5 mean the variables do not overlap too much.")) %>%
  style_tab(num_cols = 2:9, widths = c(2.65, 0.7, 0.9, 0.35, 0.5, 1.5, 0.8, 1.3, 0.7))
ttlS1 <- "Number of events and fit of the four models"

s2 <- map_dfr(seq_len(nrow(score_info)), function(i) {
  s <- score_info[i, ]; v <- fd[[paste0(s$outcome, "_score")]]; q <- quantile(v, c(.25, .5, .75))
  bind_rows(
    tibble(a = sprintf("%s (0\u2013%d points; good = %d or more)", s$score_label, s$max, s$cut), b = "", c = "", kind = "h"),
    item_info %>% filter(prefix == s$prefix) %>%
      transmute(a = question, b = rule, c = pc1(map_int(item, ~ sum(fd[[.x]])), 414), kind = "i"),
    tibble(a = "Total score", b = sprintf("Mean %.1f (SD %.1f)", mean(v), sd(v)),
           c = sprintf("Median %g (IQR %g\u2013%g)", q[2], q[1], q[3]), kind = "s"))
})
tabS2 <- s2 %>% select(-kind) %>% flextable() %>%
  set_header_labels(a = "Question", b = "Answer that scores 1 point", c = "Physicians scoring the point, n (%)") %>%
  add_footer_lines(c("Every other answer, and a blank starting age or interval, scored 0. Good = at least half of the maximum score.",
                     "SD = standard deviation. IQR = interquartile range. DRE = digital rectal examination. PSA = prostate-specific antigen.")) %>%
  style_tab(group_rows = which(s2$kind == "h"), indent_rows = which(s2$kind != "h"), num_cols = 2:3,
            widths = c(3.7, 1.6, 1.6)) %>%
  italic(i = which(s2$kind == "s"), part = "body")
ttlS2 <- "Questions, scoring rules and results for the knowledge and practice scores (N = 414)"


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


# Main results at a glance: every term with p < 0.05 in the submitted or the
# revised models. Shown on the first page of the docx and on the explainer.
glance <- tribble(
  ~outcome,        ~term,             ~factor,                                    ~meaning,
  "know_prostate", "att_ca_scrnYes",  "Finds screening useful",                   "Good knowledge was more common in physicians who find screening useful.",
  "know_colon",    "FamilyYes",       "Family history of cancer",                 "Good knowledge was less common in physicians with a family history.",
  "prac_prostate", "know_ca_scrnYes", "Aware of cancer screening",                "Good practice was more common in physicians aware of screening. The range is wide, so the size is uncertain.",
  "prac_colon",    "dgraduation6-10", "6\u201310 years since graduation (vs <6)", "Good practice was more common 6\u201310 years after graduation.",
  "prac_colon",    "dgraduation>10",  ">10 years since graduation (vs <6)",       "No longer a clear difference.",
  "prac_colon",    "know_ca_scrnYes", "Aware of cancer screening",                "Good practice was more common in physicians aware of screening.",
  "prac_colon",    "deptClinical",    "Clinical department",                      "Good practice was more common in clinical departments.") %>%
  left_join(orig_fit %>% select(outcome, term, so = or, slo = lo, shi = hi, sp = p_wald), by = c("outcome", "term")) %>%
  left_join(rev_main %>% select(outcome, term, ro = aor, rlo = alo, rhi = ahi, rp = ap), by = c("outcome", "term")) %>%
  mutate(sub = fmt_ci(so, slo, shi), sub_p = fmt_p(sp), rev = fmt_ci(ro, rlo, rhi), rev_p = fmt_p(rp),
         changed = (sp < 0.05) != (rp < 0.05),
         outcome_label = sub("cancer screening ", "", sub("^Good ", "Good ", outcome_info$label[match(outcome, outcome_info$outcome)])))
stopifnot(setequal(paste(glance$outcome, glance$term),
                   c(with(filter(rev_main, ap < 0.05), paste(outcome, term)),
                     with(filter(orig_fit, p_wald < 0.05), paste(outcome, term)))))
gl_rows <- map_dfr(unique(glance$outcome_label), ~ bind_rows(
  tibble(factor = .x, header = TRUE),
  filter(glance, outcome_label == .x) %>% select(factor, sub, sub_p, rev, rev_p, meaning, changed) %>% mutate(header = FALSE)))
tabG <- gl_rows %>% select(factor, sub, sub_p, rev, rev_p, meaning) %>%
  mutate(across(everything(), ~ replace_na(.x, ""))) %>% flextable() %>%
  set_header_labels(factor = "Factor", sub = "AOR (95% CI)", sub_p = "p", rev = "AOR (95% CI)", rev_p = "p", meaning = "In plain words") %>%
  add_header_row(values = c("", "Submitted", "Revised", ""), colwidths = c(1, 2, 2, 1)) %>%
  hline(i = 1, j = 2:5, border = rule_thin, part = "header") %>%
  add_footer_lines(c("AOR = adjusted odds ratio. Amber: the result moved across p = 0.05. Family history was not associated with practice for either cancer.",
                     "The three colorectal-practice changes come from the corrected department grouping (comment 5); the prostate-knowledge change comes from the new age groups and p-value method.")) %>%
  style_tab(group_rows = which(gl_rows$header), indent_rows = which(!gl_rows$header), num_cols = 2:5,
            widths = c(1.65, 1.2, 0.5, 1.2, 0.55, 1.8)) %>%
  bg(i = which(gl_rows$changed %in% TRUE), bg = fill_chg, part = "body") %>%
  bold(i = which(!gl_rows$header), j = 4, part = "body")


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
         facet = factor(paste(cancer, "cancer screening practice"),
                        levels = paste(c("Prostate", "Colorectal"), "cancer screening practice")))
fig <- ggplot(fig_dat, aes(x = aor, y = lab, colour = sig)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey55") +
  geom_errorbarh(aes(xmin = alo, xmax = ahi), height = 0.25, linewidth = 0.7) +
  geom_point(size = 2.4) +
  facet_wrap(~ facet) +
  scale_x_log10() +
  scale_colour_manual(values = c("p < 0.05" = "#0072B2", "p \u2265 0.05" = "#E69F00"), name = NULL) +
  labs(x = "Adjusted odds ratio (95% CI, log scale)", y = NULL,
       caption = "Comparison group in brackets.") +
  theme_bw(base_size = 11) + theme(legend.position = "bottom")


# -----------------------------------------------------------------------------
# 12. Word document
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

h_ <- function(doc, x) body_add_fpar(doc, par_(tx(x, size = 13, bold = TRUE, color = col_rule), pb = 6, pt = 10, kwn = TRUE))
did <- function(doc, num, lead, txt) bullet(doc, tx(paste0(num, ". ", lead, " "), bold = TRUE), tx(txt))
note <- function(doc, x) body_add_fpar(doc, par_(tx(x, size = 8, color = "#4A4A4A"), pt = 4))

doc <- read_docx() %>%
  body_add_fpar(par_(tx("REVIEWER 1", size = 9, bold = TRUE, color = col_rule), pb = 2)) %>%
  body_add_fpar(par_(tx("Corrected tables and figure", size = 24, bold = TRUE), pb = 2, pt = 6)) %>%
  body_add_fpar(par_(tx("Prostate and colorectal cancer screening among physicians, Rangpur, Bangladesh (N = 414)",
                        size = 12, color = "#4A4A4A"), pb = 4)) %>%
  body_add_fpar(par_(tx("Use Tables 1 and 3\u20136 and Figure 1 to replace those in the manuscript. Table 2 does not change. Tables S1 and S2 are supplementary. All revised numbers come from Final_Dataset.xlsx.",
                        size = 10), pb = 4)) %>%
  h_("What was corrected (numbers are the reviewer's comments)") %>%
  did(1, "Table 5 had the wrong title.", "It showed the knowledge results under a practice title. Table 5 is now knowledge and Table 6 is practice.") %>%
  did(3, "Scoring rules are now shown.", "Table S2 lists every question, the answer that scores a point, and the cut-offs.") %>%
  did(5, "\u201cNon-clinical\u201d is now defined.", sprintf("Biochemistry, Community Medicine and Forensic Medicine had been counted as clinical (16 physicians). Non-clinical is now %d physicians, not 66.", sum(an$dept == "Non-clinical"))) %>%
  did(6, "Small groups were handled.", "Age now has two groups (\u226440 and >40), and the practice models use a method made for few events (Firth). Crude and adjusted odds ratios are side by side.") %>%
  did(7, "Confidence intervals and p-values now agree.", "Both come from the same method.") %>%
  did(8, "Percentages now use the right total.", sprintf("Example: of %d physicians aged \u226440, %d had good prostate practice, which is %.1f%% (it was printed as 59.0%%).",
                                                          ex$revised_N_in_category, ex$revised_n_good, ex$revised_row_pct)) %>%
  did(9, "Relative's age at diagnosis was corrected in Table 1.", sprintf("Four relatives with no recorded age had been counted as under 45. The 54.7%% in the text is right: %d of %d.", rel_n[["45-55"]], n_age_rel)) %>%
  did(11, "Figure 1 was redrawn.", "It now matches Table 6, shows every group and names the comparison group.") %>%
  body_end_block_section(sect("portrait")) %>%
  caption("Main results", "Submitted and revised, side by side") %>% body_add_flextable(tabG, keepnext = TRUE) %>% body_add_break() %>%
  caption("Table 1", ttl1) %>% body_add_flextable(tab1, keepnext = TRUE) %>% body_add_break() %>%
  caption("Table 3", ttl3) %>% body_add_flextable(tab3, keepnext = TRUE) %>% body_add_break() %>%
  caption("Table 4", ttl4) %>% body_add_flextable(tab4, keepnext = TRUE) %>%
  body_end_block_section(sect("portrait")) %>%
  caption("Table 5", ttl5) %>% body_add_flextable(tab5, keepnext = TRUE) %>% body_add_break() %>%
  caption("Table 6", ttl6) %>% body_add_flextable(tab6, keepnext = TRUE) %>% body_add_break() %>%
  caption("Figure 1", "Factors associated with good prostate and colorectal cancer screening practice (Table 6)") %>%
  body_add_img(fig_path, width = 9.2, height = 5.06) %>%
  note("Dots are adjusted odds ratios and bars are 95% confidence intervals, from Firth penalized logistic regression. Right of the dashed line: good practice more likely than in the comparison group (in brackets). Blue: p < 0.05. Amber: p \u2265 0.05.") %>%
  body_add_break() %>%
  caption("Table S1", ttlS1) %>% body_add_flextable(tabS1, keepnext = TRUE) %>%
  body_end_block_section(sect("landscape")) %>%
  caption("Table S2", ttlS2) %>% body_add_flextable(tabS2, keepnext = TRUE) %>%
  body_set_default_section(sect_props("portrait"))
safe_write(print(doc, target = docx_path), docx_path)
safe_write(write.csv(model_changes, file.path(out_dir, "reviewer1_model_changes.csv"), row.names = FALSE, na = ""),
           "Review/reviewer1_model_changes.csv")
safe_write(write.csv(pct_changes, file.path(out_dir, "reviewer1_percentage_changes.csv"), row.names = FALSE, na = ""),
           "Review/reviewer1_percentage_changes.csv")


# -----------------------------------------------------------------------------
# 13. Explainer page (HTML)
# -----------------------------------------------------------------------------
tpl_path  <- file.path(out_dir, "reviewer1_explainer_template.html")
html_path <- file.path(out_dir, "Reviewer1_response_explainer.html")
payload <- list(
  generated = format(Sys.Date(), "%d %B %Y"),
  glance = glance %>% select(outcome_label, factor, sub, sub_p, rev, rev_p, changed, meaning),
  est = rev_main %>% transmute(outcome, term, txt = paste0("AOR ", fmt_ci(aor, alo, ahi), ", p ", ifelse(ap < 0.001, "< 0.001", paste("=", fmt_p(ap))))),
  sub_use = with(filter(orig_fit, outcome == "prac_colon", term == "att_ca_scrnYes"), list(ci = fmt_ci(or, lo, hi), p = fmt_p(p_wald))),
  family = list(printed = fmt_or(fh_k$or), know = fmt_or(crude2x2("know_colon")), prac = fmt_or(crude2x2("prac_colon"))),
  example = list(n = ex$revised_n_good, N = ex$revised_N_in_category, good = sum(an$prac_prostate == "Good"),
                 col = ex$submitted_column_pct, row = ex$revised_row_pct),
  rel = list(n = rel_n[["45-55"]], N = n_age_rel, lt45 = rel_n[["<45"]], gt55 = rel_n[[">55"]], nr = n_rel_na),
  epv = round(epv$epv, 1), vif = max(as.numeric(diag_tab[["Max VIF"]])), phi = c(phi_p, phi_c),
  nonclin = sum(an$dept == "Non-clinical"))
html <- sub("/*__DATA__*/null", jsonlite::toJSON(payload, dataframe = "rows", digits = 6, auto_unbox = TRUE),
            paste(readLines(tpl_path, encoding = "UTF-8"), collapse = "\n"), fixed = TRUE)
safe_write(writeLines(html, html_path, useBytes = TRUE), html_path)

writeLines(log_lines, log_file)
cat("Log written to", log_file, "\n")
