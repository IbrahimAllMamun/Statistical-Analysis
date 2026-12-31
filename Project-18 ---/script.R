# =============================================================================
# Project 17 - Comparison of blood pressure measured with mercury, aneroid and
#              automated (electronic) sphygmomanometers, Rangpur, Bangladesh
# -----------------------------------------------------------------------------
# Data   : Data/BP measurement  with different devices.sav  (n = 1000, 34 vars)
#          Data/data.xlsx  - same records, with family history pre-split into
#          dummies (Family_1 ... Family_7). Used only as a cross-check: its DM
#          dummy misses 4 participants coded "1,2,4,5" in the .sav, so family
#          history is parsed from the .sav string instead.
# Design : doc/BP_Device_Comparison_IRB_Protocol_Rangpur.docx (protocol)
#          doc/questionare.docx (case report form)
#
# Produces
#   doc/BP_Device_Comparison_Results.docx   - report with all tables + figures
#   doc/cleaning_log.txt                    - data-quality log
#   Graph/Fig1-Fig4 *.png                   - figures
#   Data/bp_clean.rds                       - analysis dataset
#
# Analytic decisions (all follow protocol section 14 unless stated)
#   * Population: protocol inclusion is age >= 18 years. Six participants aged
#     15-17 are excluded from the primary analysis (n = 994); the key agreement
#     estimates are repeated on all 1000 as a sensitivity analysis.
#   * Device mean = arithmetic mean of the two readings of that device, re-
#     derived from the raw readings. The hand-entered mean columns in the file
#     disagree with the readings in 118 cells (one electronic DBP mean is 0.53)
#     and are NOT used. Disagreements are listed in the cleaning log.
#   * Per the questionnaire, reading 1 of every device is the RIGHT arm and
#     reading 2 the LEFT arm (protocol said "same arm"). The device mean is
#     therefore a two-arm average; a right-arm-only sensitivity analysis and an
#     inter-arm difference table are added.
#   * Implausible values set to missing (flagged, not guessed): mercury reading
#     2 SBP = 12 mmHg (id 758; device mean uses the remaining right-arm value)
#     and BMI = 2.22 kg/m2 (id 513; BMI is descriptive only). One missing sex
#     (id 73) is left missing.
#   * Comparisons are paired: aneroid - mercury, electronic - mercury,
#     electronic - aneroid. Repeated-measures ANOVA with Greenhouse-Geisser
#     correction (sphericity checked with Mauchly's test) + Friedman test;
#     pairwise paired t-tests (and Wilcoxon signed-rank) with Holm adjustment.
#   * Agreement: Bland-Altman bias and 95% limits of agreement (LoA), with
#     approximate 95% CIs for the LoA (Bland & Altman 1999: SE = sqrt(3 s^2/n));
#     proportional bias = slope of difference on pair mean; heteroscedasticity
#     = Spearman rho of |difference| with pair mean. ICC(A,1) (two-way, absolute
#     agreement, single measure) and Lin's concordance correlation are given as
#     secondary indices; correlation alone is not interpreted as agreement.
#   * Difference bands (within 5/10/15 mmHg) are descriptive only and are not
#     ISO 81060-2 validation criteria (protocol section 14).
#   * Subgroups: age group, sex, BMI (WHO Asian cut-offs), BP category (by the
#     mercury reference) and device-sequence group. Arm circumference / cuff
#     size, named in the protocol, was NOT recorded in the dataset, so BMI is
#     reported as the closest available proxy.
#   * Hypertension classification agreement: >=140/90 (protocol referral
#     threshold) and >=130/80 (ACC/AHA 2017) per device; Cohen's kappa and
#     McNemar test versus mercury.
#   * gtsummary is not used because it is not installable in this environment;
#     all tables are built manually into flextable.
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(forcats)
  library(ggplot2)
  library(patchwork)
  library(flextable)
  library(officer)
})
select <- dplyr::select
# Ensure UTF-8 text (±, –, ≥, κ) is written correctly when R runs in a C locale
invisible(suppressWarnings(try(Sys.setlocale("LC_CTYPE", "C.UTF-8"), silent = TRUE)))

dir.create("Graph", showWarnings = FALSE)

# Okabe-Ito, no red (client request)
col_blue  <- "#0072B2"
col_amber <- "#E69F00"
col_green <- "#009E73"
dev_cols  <- c(Mercury = col_blue, Aneroid = col_amber, Electronic = col_green)

# ---- Cleaning log -----------------------------------------------------------
log_file <- "doc/cleaning_log.txt"
log_lines <- character()
logit <- function(...) {
  txt <- paste0(...)
  log_lines <<- c(log_lines, txt)
  cat(txt, "\n")
}

# Windows locks files open in Word; warn rather than abort half-way
safe_write <- function(expr, file) {
  tryCatch(expr, error = function(e)
    warning("Could not write ", file, " (open in another program?): ",
            conditionMessage(e), call. = FALSE))
}

# ---- Formatting helpers -----------------------------------------------------
f1 <- function(x, d = 1) formatC(round(x, d), format = "f", digits = d)
fp <- function(p) ifelse(is.na(p), "",
                  ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3)))
mean_sd   <- function(x, d = 1) paste0(f1(mean(x, na.rm = TRUE), d), " ± ",
                                       f1(sd(x, na.rm = TRUE), d))
med_iqr   <- function(x, d = 1) {
  q <- quantile(x, c(.5, .25, .75), na.rm = TRUE)
  paste0(f1(q[1], d), " (", f1(q[2], d), "–", f1(q[3], d), ")")
}
ci_txt    <- function(est, lo, hi, d = 1) paste0(f1(est, d), " (", f1(lo, d), " to ", f1(hi, d), ")")
n_pct     <- function(n, N, d = 1) paste0(n, " (", f1(100 * n / N, d), ")")
wilson    <- function(x, n, z = 1.96) {
  p <- x / n
  den <- 1 + z^2 / n
  ctr <- (p + z^2 / (2 * n)) / den
  hw  <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  c(p = p, lo = ctr - hw, hi = ctr + hw)
}

# =============================================================================
# 1. Read
# =============================================================================
raw  <- read_sav("Data/BP measurement  with different devices.sav")
xlsx <- read_excel("Data/data.xlsx")

stopifnot(nrow(raw) == nrow(xlsx))
logit("PROJECT 17 - BP DEVICE COMPARISON: CLEANING LOG")
logit("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M"))
logit(strrep("=", 70))
logit("1. Read: .sav has ", nrow(raw), " rows x ", ncol(raw), " columns; ",
      "data.xlsx has ", nrow(xlsx), " rows x ", ncol(xlsx), " columns.")

# The two files must be the same records before the xlsx dummies are borrowed
num_check <- c("age", "bmi", "waisthip", "m1sbp", "m1dbp", "m2sbp", "m2dbp",
               "e1SBP", "e1dbp", "e2sbp", "e2dbp", "ane1sb", "ane1dbp",
               "ane2sbp", "ane2dbp")
n_disagree <- sum(sapply(num_check, function(v) sum(raw[[v]] != xlsx[[v]], na.rm = TRUE)))
logit("   .sav vs .xlsx numeric cells that disagree: ", n_disagree,
      " (files are the same records).")
stopifnot(n_disagree == 0)

d0 <- raw %>% zap_labels() %>% mutate(id = row_number(), .before = 1)

# =============================================================================
# 2. Clean
# =============================================================================
logit("")
logit("2. Clean")
logit(strrep("-", 70))

# ---- 2a. Re-derive device means and log the hand-entered disagreements ------
logit("2a. Hand-entered device means vs mean of the two raw readings")
mean_pairs <- list(
  c("m1sbp",  "m2sbp",   "meanmsbp",   "Mercury SBP"),
  c("m1dbp",  "m2dbp",   "meanmdbp",   "Mercury DBP"),
  c("ane1sb", "ane2sbp", "anemeansbp", "Aneroid SBP"),
  c("ane1dbp","ane2dbp", "anemeandbp", "Aneroid DBP"),
  c("e1SBP",  "e2sbp",   "meanesbp",   "Electronic SBP"),
  c("e1dbp",  "e2dbp",   "meanedbp",   "Electronic DBP"))
n_bad_mean <- 0
for (p in mean_pairs) {
  der <- (d0[[p[1]]] + d0[[p[2]]]) / 2
  w <- which(abs(der - d0[[p[3]]]) > 0.01)
  n_bad_mean <- n_bad_mean + length(w)
  logit(sprintf("   %-15s %3d disagreements", p[4], length(w)))
  if (length(w))
    logit("      id(reading1, reading2 -> entered vs derived): ",
          paste0(d0$id[w], "(", d0[[p[1]]][w], ",", d0[[p[2]]][w], "->",
                 d0[[p[3]]][w], " vs ", der[w], ")", collapse = "; "))
}
logit("   Total: ", n_bad_mean, " hand-entered means disagree with the readings.",
      " All device means are re-derived; the entered columns are discarded.")

# ---- 2b. Implausible values -------------------------------------------------
logit("2b. Implausible values (set to missing, not guessed)")
logit("   id 758: mercury reading 2 (left arm) SBP = 12 mmHg (DBP 90). Set to NA;",
      " mercury SBP mean for id 758 = right-arm reading only (120).")
logit("   id 513: BMI = 2.22 kg/m2 (likely 22.22). Set to NA; BMI is descriptive only.")
d0 <- d0 %>%
  mutate(m2sbp = if_else(id == 758 & m2sbp == 12, NA_real_, m2sbp),
         bmi   = if_else(id == 513 & bmi < 5, NA_real_, bmi))

# Range screen on every reading after the fixes
rd <- c("m1sbp", "m2sbp", "ane1sb", "ane2sbp", "e1SBP", "e2sbp",
        "m1dbp", "m2dbp", "ane1dbp", "ane2dbp", "e1dbp", "e2dbp")
rng <- sapply(rd, function(v) range(d0[[v]], na.rm = TRUE))
logit("   Reading ranges after fixes (min-max): ",
      paste0(rd, " ", rng[1, ], "-", rng[2, ], collapse = "; "))
pp_pairs <- list(c("m1sbp","m1dbp"), c("m2sbp","m2dbp"), c("ane1sb","ane1dbp"),
                 c("ane2sbp","ane2dbp"), c("e1SBP","e1dbp"), c("e2sbp","e2dbp"))
for (p in pp_pairs) {
  w <- which(d0[[p[1]]] - d0[[p[2]]] < 20)
  if (length(w)) logit("   Pulse pressure < 20 mmHg (kept, flagged) ", p[1], "/", p[2],
                       ": ", paste0("id ", d0$id[w], " (", d0[[p[1]]][w], "/",
                                    d0[[p[2]]][w], ")", collapse = "; "))
}

# ---- 2c. Inclusion criteria ---------------------------------------------------
under18 <- d0 %>% filter(age < 18)
logit("2c. Inclusion criteria")
logit("   Age range ", min(d0$age), "-", max(d0$age), " years. ", nrow(under18),
      " participants are below the protocol minimum of 18 years: ",
      paste0("id ", under18$id, " (", under18$age, " y)", collapse = ", "),
      ". Excluded from the primary analysis; included in a sensitivity analysis.")
logit("   ", sum(raw$drugs == "1"), " participants report antihypertensive drug use and ",
      sum(raw$awarness == "1"), " report known hypertension, although the protocol",
      " recruits 'apparently healthy' attendants. Kept (protocol: high BP is not an",
      " exclusion); a sensitivity analysis excludes drug users.")
logit("   Missing sex: id ", paste(d0$id[d0$sex == ""], collapse = ", "),
      " (left missing; excluded only from sex subgroup analyses).")

# ---- 2d. Recode -------------------------------------------------------------
# Family history: parse the .sav string ("1,5", "1,2.4.5", ...) into dummies
# and cross-check against the dummies pre-computed in data.xlsx
fam_names <- c("fh_htn", "fh_cvd", "fh_mi", "fh_sudden", "fh_dm", "fh_other", "fh_none")
fam <- sapply(1:7, function(k)
  as.integer(str_detect(raw$family, paste0("(^|[,.])", k, "($|[,. ])"))))
colnames(fam) <- fam_names
fam <- as_tibble(fam)
fam_x <- as.matrix(xlsx %>% select(starts_with("Family_")))
bad <- which(as.matrix(fam) != fam_x, arr.ind = TRUE)
logit("2d. Family history parsed from the .sav string. data.xlsx dummies disagree in ",
      nrow(bad), " cells: ", paste0("id ", bad[, 1], " (", raw$family[bad[, 1]], ", ",
                                    fam_names[bad[, 2]], " = 0 in xlsx)", collapse = "; "),
      ". The .sav string is used.")

d <- d0 %>%
  bind_cols(fam) %>%
  mutate(
    seq_group = factor(group, levels = c("1", "2"),
                       labels = c("Electronic first", "Mercury first")),
    sex       = factor(na_if(sex, ""), levels = c("1", "2"), labels = c("Male", "Female")),
    age_grp   = cut(age, c(-Inf, 24, 34, Inf), labels = c("18–24", "25–34", "≥35")),
    smoking   = factor(smoking, levels = c("3", "2", "1"),
                       labels = c("Never", "Ex-smoker", "Current")),
    slt       = factor(slt, levels = c("2", "1"), labels = c("No", "Yes")),
    awareness = factor(awarness, levels = c("1", "2", "3"),
                       labels = c("Yes", "No", "Not applicable")),
    exercise  = factor(exercise, levels = c("1", "2", "3"),
                       labels = c("Regular", "Irregular", "None")),
    sedentary = factor(sedentary, levels = c("2", "1"), labels = c("No", "Yes")),
    bmi_cat   = cut(bmi, c(-Inf, 18.5, 23, 25, Inf), right = FALSE,
                    labels = c("Underweight (<18.5)", "Normal (18.5–22.9)",
                               "Overweight (23.0–24.9)", "Obese (≥25.0)")),
    drugs     = factor(drugs, levels = c("2", "1"), labels = c("No", "Yes")),
    adherence = factor(na_if(dr, ""), levels = c("1", "2"), labels = c("Regular", "Irregular")),
    # Device means, re-derived (rowMeans with na.rm: id 758 mercury SBP = right arm)
    M_sbp = rowMeans(cbind(m1sbp, m2sbp), na.rm = TRUE),
    M_dbp = rowMeans(cbind(m1dbp, m2dbp), na.rm = TRUE),
    A_sbp = rowMeans(cbind(ane1sb, ane2sbp), na.rm = TRUE),
    A_dbp = rowMeans(cbind(ane1dbp, ane2dbp), na.rm = TRUE),
    E_sbp = rowMeans(cbind(e1SBP, e2sbp), na.rm = TRUE),
    E_dbp = rowMeans(cbind(e1dbp, e2dbp), na.rm = TRUE),
    # BP category by the mercury (reference) device
    bp_cat = factor(case_when(
      M_sbp >= 140 | M_dbp >= 90 ~ "Hypertensive (≥140/90)",
      M_sbp >= 120 | M_dbp >= 80 ~ "High-normal (120–139/80–89)",
      TRUE                       ~ "Normal (<120/80)"),
      levels = c("Normal (<120/80)", "High-normal (120–139/80–89)", "Hypertensive (≥140/90)"))
  )

d_all <- d                                # all 1000, for sensitivity
d     <- d %>% filter(age >= 18)          # primary analysis population
N     <- nrow(d)
logit("   Primary analysis population: n = ", N, ".")
safe_write(saveRDS(d_all, "Data/bp_clean.rds"), "Data/bp_clean.rds")

# Pair definitions used throughout: first minus second
pairs <- tibble(
  key   = c("AM", "EM", "EA"),
  label = c("Aneroid − Mercury", "Electronic − Mercury", "Electronic − Aneroid"),
  a     = c("A", "E", "E"),
  b     = c("M", "M", "A"))
bp_types <- c(sbp = "Systolic BP", dbp = "Diastolic BP")

# =============================================================================
# 3. Participant characteristics (Table 1)
# =============================================================================
cat_rows <- function(data, var, label, groups) {
  x <- data[[var]]
  tab_all <- table(x)
  lev <- names(tab_all)
  p <- tryCatch({
    tt <- table(x, data$seq_group)
    if (any(suppressWarnings(chisq.test(tt))$expected < 5))
      fisher.test(tt, simulate.p.value = TRUE, B = 1e4)$p.value
    else chisq.test(tt)$p.value
  }, error = function(e) NA)
  hdr <- tibble(Characteristic = label, Overall = "",
                g1 = "", g2 = "", p = fp(p))
  body <- tibble(
    Characteristic = paste0("   ", lev),
    Overall = n_pct(as.integer(tab_all), sum(tab_all)),
    g1 = sapply(lev, function(l) n_pct(sum(x[data$seq_group == groups[1]] == l, na.rm = TRUE),
                                       sum(!is.na(x[data$seq_group == groups[1]])))),
    g2 = sapply(lev, function(l) n_pct(sum(x[data$seq_group == groups[2]] == l, na.rm = TRUE),
                                       sum(!is.na(x[data$seq_group == groups[2]])))),
    p = "")
  bind_rows(hdr, body)
}
cont_rows <- function(data, var, label, groups, stat = c("mean", "median"), d = 1) {
  x <- data[[var]]; g <- data$seq_group
  stat <- match.arg(stat)
  fn <- if (stat == "mean") function(v) mean_sd(v, d) else function(v) med_iqr(v, d)
  p <- if (stat == "mean") t.test(x ~ g)$p.value else wilcox.test(x ~ g, exact = FALSE)$p.value
  tibble(Characteristic = label, Overall = fn(x),
         g1 = fn(x[g == groups[1]]), g2 = fn(x[g == groups[2]]), p = fp(p))
}
bin_row <- function(data, var, label, groups) {
  x <- data[[var]]; g <- data$seq_group
  p <- chisq.test(table(x, g))$p.value
  tibble(Characteristic = paste0("   ", label),
         Overall = n_pct(sum(x == 1), length(x)),
         g1 = n_pct(sum(x[g == groups[1]] == 1), sum(g == groups[1])),
         g2 = n_pct(sum(x[g == groups[2]] == 1), sum(g == groups[2])),
         p = fp(p))
}

grp <- levels(d$seq_group)
smk <- d %>% filter(smoking != "Never")
t1 <- bind_rows(
  cont_rows(d, "age", "Age (years), mean ± SD", grp, "mean"),
  cont_rows(d, "age", "Age (years), median (IQR)", grp, "median"),
  cat_rows(d, "age_grp", "Age group (years)", grp),
  cat_rows(d, "sex", "Sex", grp),
  cat_rows(d, "smoking", "Smoking status", grp),
  cont_rows(smk, "dusmo", "Smoking duration (years), median (IQR)†", grp, "median"),
  cat_rows(d, "slt", "Smokeless tobacco use", grp),
  cat_rows(d, "awareness", "Aware of own hypertension", grp),
  tibble(Characteristic = "Family history‡", Overall = "", g1 = "", g2 = "", p = ""),
  bin_row(d, "fh_htn", "Hypertension", grp),
  bin_row(d, "fh_cvd", "Cardiovascular disease", grp),
  bin_row(d, "fh_mi", "Myocardial infarction", grp),
  bin_row(d, "fh_sudden", "Sudden death", grp),
  bin_row(d, "fh_dm", "Diabetes mellitus", grp),
  bin_row(d, "fh_other", "Other", grp),
  bin_row(d, "fh_none", "None", grp),
  cat_rows(d, "exercise", "30-min walking exercise", grp),
  cat_rows(d, "sedentary", "Sedentary lifestyle", grp),
  cont_rows(d, "bmi", "BMI (kg/m²), mean ± SD", grp, "mean"),
  cat_rows(d, "bmi_cat", "BMI category (WHO Asian)", grp),
  cont_rows(d, "waisthip", "Waist–hip ratio, mean ± SD", grp, "mean", d = 2),
  cat_rows(d, "drugs", "Antihypertensive drug use", grp),
  cat_rows(d %>% filter(drugs == "Yes"), "adherence", "   Adherence (among users)", grp)
)
n_g <- table(d$seq_group)
names(t1) <- c("Characteristic", paste0("Overall\n(n = ", N, ")"),
               paste0(grp[1], "\n(n = ", n_g[1], ")"),
               paste0(grp[2], "\n(n = ", n_g[2], ")"), "p-value*")

# =============================================================================
# 4. BP by device + overall comparison (Table 2)
# =============================================================================
rm_anova <- function(mat) {
  # one-way repeated-measures ANOVA, Greenhouse-Geisser / Huynh-Feldt
  mat <- mat[complete.cases(mat), ]
  n <- nrow(mat); k <- ncol(mat)
  gm <- mean(mat)
  ss_dev  <- n * sum((colMeans(mat) - gm)^2)
  ss_subj <- k * sum((rowMeans(mat) - gm)^2)
  ss_tot  <- sum((mat - gm)^2)
  ss_err  <- ss_tot - ss_dev - ss_subj
  df1 <- k - 1; df2 <- (k - 1) * (n - 1)
  Fv <- (ss_dev / df1) / (ss_err / df2)
  # GG epsilon from orthonormal contrasts
  C <- contr.helmert(k); C <- sweep(C, 2, sqrt(colSums(C^2)), "/")
  S <- t(C) %*% cov(mat) %*% C
  lam <- eigen(S, only.values = TRUE)$values
  eps_gg <- sum(lam)^2 / (df1 * sum(lam^2))
  mau <- mauchly.test(lm(mat ~ 1), X = ~1)$p.value
  list(n = n, F = Fv, df1 = df1, df2 = df2, eps = eps_gg, p_mauchly = mau,
       p_gg = pf(Fv, df1 * eps_gg, df2 * eps_gg, lower.tail = FALSE),
       eta_p = ss_dev / (ss_dev + ss_err))
}

dev_lab  <- c(M = "Mercury", A = "Aneroid", E = "Electronic")
read_var <- list(
  sbp = list(M = c("m1sbp", "m2sbp"), A = c("ane1sb", "ane2sbp"), E = c("e1SBP", "e2sbp")),
  dbp = list(M = c("m1dbp", "m2dbp"), A = c("ane1dbp", "ane2dbp"), E = c("e1dbp", "e2dbp")))

t2 <- list(); omni <- list()
for (bp in names(bp_types)) {
  mat <- as.matrix(d[, paste0(c("M", "A", "E"), "_", bp)])
  ra  <- rm_anova(mat)
  fr  <- friedman.test(mat)
  omni[[bp]] <- list(ra = ra, fr = fr)
  rows <- lapply(c("M", "A", "E"), function(dv) {
    r1 <- d[[read_var[[bp]][[dv]][1]]]; r2 <- d[[read_var[[bp]][[dv]][2]]]
    mn <- d[[paste0(dv, "_", bp)]]
    tibble(BP = bp_types[bp], Device = dev_lab[dv],
           `Reading 1 (right arm)\nmean ± SD` = mean_sd(r1),
           `Reading 2 (left arm)\nmean ± SD` = mean_sd(r2),
           `Device mean\nmean ± SD` = mean_sd(mn),
           `Device mean\nmedian (IQR)` = med_iqr(mn),
           `Range` = paste0(f1(min(mn), 1), "–", f1(max(mn), 1)))
  })
  t2[[bp]] <- bind_rows(rows) %>%
    mutate(`Overall test§` = c(
      sprintf("RM-ANOVA F(%.2f, %.0f) = %.1f, p %s",
              ra$df1 * ra$eps, ra$df2 * ra$eps, ra$F,
              ifelse(ra$p_gg < 0.001, "<0.001", paste("=", fp(ra$p_gg)))),
      sprintf("Partial η² = %.3f; GG ε = %.3f", ra$eta_p, ra$eps),
      sprintf("Friedman χ²(2) = %.1f, p %s", fr$statistic,
              ifelse(fr$p.value < 0.001, "<0.001", paste("=", fp(fr$p.value))))))
}
t2 <- bind_rows(t2)

# =============================================================================
# 5. Pairwise differences (Table 3) + Bland-Altman agreement (Table 4)
#    + difference bands (Table 5)
# =============================================================================
lin_ccc <- function(x, y) {
  n <- length(x); mx <- mean(x); my <- mean(y)
  sx2 <- var(x) * (n - 1) / n; sy2 <- var(y) * (n - 1) / n
  sxy <- cov(x, y) * (n - 1) / n
  rc <- 2 * sxy / (sx2 + sy2 + (mx - my)^2)
  r  <- cor(x, y); u <- (mx - my) / (sx2 * sy2)^0.25
  # Lin (1989) asymptotic SE on the Fisher-z scale
  v <- (1 / (n - 2)) * ((1 - r^2) * rc^2 / ((1 - rc^2) * r^2) +
        2 * rc^3 * (1 - rc) * u^2 / (r * (1 - rc^2)^2) -
        rc^4 * u^4 / (2 * r^2 * (1 - rc^2)^2))
  z <- atanh(rc)
  c(est = rc, lo = tanh(z - 1.96 * sqrt(v)), hi = tanh(z + 1.96 * sqrt(v)))
}
icc_a1 <- function(x, y) {
  r <- suppressMessages(suppressWarnings(psych::ICC(cbind(x, y), lmer = FALSE)))$results
  r <- r[r$type == "ICC2", ]
  c(est = r$ICC, lo = r$`lower bound`, hi = r$`upper bound`)
}

agree <- list()
for (bp in names(bp_types)) for (i in seq_len(nrow(pairs))) {
  pr <- pairs[i, ]
  x  <- d[[paste0(pr$a, "_", bp)]]; y <- d[[paste0(pr$b, "_", bp)]]
  df <- x - y; mn <- (x + y) / 2; n <- length(df)
  s  <- sd(df); bias <- mean(df)
  tt <- t.test(x, y, paired = TRUE)
  wx <- wilcox.test(x, y, paired = TRUE, exact = FALSE)
  se_loa <- sqrt(3 * s^2 / n); tq <- qt(.975, n - 1)
  pb <- summary(lm(df ~ mn))$coefficients
  pbci <- confint(lm(df ~ mn))[2, ]
  het <- cor.test(abs(df), mn, method = "spearman", exact = FALSE)
  ad  <- abs(df)
  bands <- sapply(c(5, 10, 15), function(k) sum(ad <= k))
  agree[[paste(bp, pr$key)]] <- tibble(
    bp = bp, key = pr$key, label = pr$label, n = n,
    mean_a = mean(x), mean_b = mean(y),
    bias = bias, bias_lo = tt$conf.int[1], bias_hi = tt$conf.int[2],
    sd = s, dz = bias / s, p_t = tt$p.value, p_w = wx$p.value,
    loa_lo = bias - 1.96 * s, loa_hi = bias + 1.96 * s,
    loa_lo_lo = bias - 1.96 * s - tq * se_loa, loa_lo_hi = bias - 1.96 * s + tq * se_loa,
    loa_hi_lo = bias + 1.96 * s - tq * se_loa, loa_hi_hi = bias + 1.96 * s + tq * se_loa,
    pb_slope = pb[2, 1], pb_lo = pbci[1], pb_hi = pbci[2], pb_p = pb[2, 4],
    het_rho = unname(het$estimate), het_p = het$p.value,
    mad = mean(ad), mad_sd = sd(ad),
    w5 = bands[1], w10 = bands[2], w15 = bands[3],
    gt10 = sum(ad > 10),
    icc = list(icc_a1(x, y)), ccc = list(lin_ccc(x, y)), r = cor(x, y))
}
agree <- bind_rows(agree) %>%
  group_by(bp) %>%
  mutate(p_t_holm = p.adjust(p_t, "holm"), p_w_holm = p.adjust(p_w, "holm")) %>%
  ungroup()

t3 <- agree %>% transmute(
  BP = bp_types[bp], Comparison = label,
  `Mean of first device` = f1(mean_a), `Mean of second device` = f1(mean_b),
  `Mean difference (95% CI)` = ci_txt(bias, bias_lo, bias_hi),
  `SD of difference` = f1(sd),
  `Effect size dz` = f1(dz, 2),
  `p (paired t, Holm)` = fp(p_t_holm),
  `p (Wilcoxon, Holm)` = fp(p_w_holm))

t4 <- agree %>% rowwise() %>% transmute(
  BP = bp_types[bp], Comparison = label,
  `Bias (95% CI)` = ci_txt(bias, bias_lo, bias_hi),
  `Lower LoA (95% CI)` = ci_txt(loa_lo, loa_lo_lo, loa_lo_hi),
  `Upper LoA (95% CI)` = ci_txt(loa_hi, loa_hi_lo, loa_hi_hi),
  `LoA width` = f1(loa_hi - loa_lo),
  `Proportional bias slope (95% CI); p` =
    paste0(ci_txt(pb_slope, pb_lo, pb_hi, 2), "; ", fp(pb_p)),
  `Heterosced. ρ; p` = paste0(f1(het_rho, 2), "; ", fp(het_p)),
  `ICC(A,1) (95% CI)` = ci_txt(icc[["est"]], icc[["lo"]], icc[["hi"]], 2),
  `Lin's CCC (95% CI)` = ci_txt(ccc[["est"]], ccc[["lo"]], ccc[["hi"]], 2)) %>%
  ungroup()

band_txt <- function(x, n) { w <- wilson(x, n); paste0(x, " (", f1(100 * w["p"]), "; ",
                                                       f1(100 * w["lo"]), "–", f1(100 * w["hi"]), ")") }
t5 <- agree %>% rowwise() %>% transmute(
  BP = bp_types[bp], Comparison = label,
  `Mean absolute difference ± SD` = paste0(f1(mad), " ± ", f1(mad_sd)),
  `≤5 mmHg` = band_txt(w5, n), `≤10 mmHg` = band_txt(w10, n),
  `≤15 mmHg` = band_txt(w15, n), `>10 mmHg` = band_txt(gt10, n)) %>%
  ungroup()

# =============================================================================
# 6. Subgroups (Table 6) and multivariable model of the differences (Table 7)
# =============================================================================
for (bp in names(bp_types)) for (i in seq_len(nrow(pairs))) {
  pr <- pairs[i, ]
  d[[paste0("d_", pr$key, "_", bp)]] <- d[[paste0(pr$a, "_", bp)]] - d[[paste0(pr$b, "_", bp)]]
}
d <- d %>% mutate(level_sbp = (M_sbp + A_sbp + E_sbp) / 3,
                  level_dbp = (M_dbp + A_dbp + E_dbp) / 3)

sub_vars <- c(age_grp = "Age group (years)", sex = "Sex",
              bmi_cat = "BMI category", bp_cat = "BP category (mercury)",
              seq_group = "Device sequence")
sub_tab <- function(bp) {
  out <- list()
  for (v in names(sub_vars)) {
    dd <- d %>% filter(!is.na(.data[[v]]))
    hdr <- tibble(Subgroup = sub_vars[v], n = "")
    lv  <- levels(droplevels(dd[[v]]))
    body <- tibble(Subgroup = paste0("   ", lv),
                   n = as.character(as.integer(table(droplevels(dd[[v]])))))
    for (k in pairs$key) {
      y <- dd[[paste0("d_", k, "_", bp)]]
      p <- anova(lm(y ~ dd[[v]]))$`Pr(>F)`[1]
      hdr[[pairs$label[pairs$key == k]]] <- ifelse(p < 0.001, "p <0.001", paste0("p = ", fp(p)))
      body[[pairs$label[pairs$key == k]]] <- sapply(lv, function(l) mean_sd(y[dd[[v]] == l]))
    }
    out[[v]] <- bind_rows(hdr, body)
  }
  bind_rows(out)
}
t6 <- lapply(names(bp_types), sub_tab) %>% setNames(names(bp_types))

mv_tab <- function(bp) {
  lev <- paste0("level_", bp)
  res <- list()
  for (k in pairs$key) {
    f <- as.formula(paste0("d_", k, "_", bp, " ~ I(age/10) + sex + I(bmi/5) + I(", lev,
                           "/10) + seq_group"))
    m  <- lm(f, data = d)
    co <- summary(m)$coefficients[-1, , drop = FALSE]
    ci <- confint(m)[-1, , drop = FALSE]
    res[[k]] <- tibble(term = rownames(co),
                       val = paste0(ci_txt(co[, 1], ci[, 1], ci[, 2], 2), "; p ", fp(co[, 4])),
                       n = nobs(m), r2 = summary(m)$r.squared)
  }
  terms <- c("I(age/10)" = "Age (per 10 years)", "sexFemale" = "Female (vs male)",
             "I(bmi/5)" = "BMI (per 5 kg/m²)",
             setNames(paste0("Mean ", toupper(bp), " of 3 devices (per 10 mmHg)"),
                      paste0("I(", lev, "/10)")),
             "seq_groupMercury first" = "Mercury first (vs electronic first)")
  tab <- tibble(Predictor = unname(terms))
  for (k in pairs$key) {
    r <- res[[k]]
    tab[[pairs$label[pairs$key == k]]] <- r$val[match(names(terms), r$term)]
  }
  bind_rows(tab, tibble(Predictor = "n / R²",
    !!!setNames(lapply(pairs$key, function(k) paste0(res[[k]]$n[1], " / ", f1(res[[k]]$r2[1], 3))),
                pairs$label)))
}
t7 <- lapply(names(bp_types), mv_tab) %>% setNames(names(bp_types))

# =============================================================================
# 7. Hypertension classification agreement (Table 8)
# =============================================================================
kappa_ci <- function(a, b) {
  tab <- table(factor(a, c(FALSE, TRUE)), factor(b, c(FALSE, TRUE)))
  n <- sum(tab); po <- sum(diag(tab)) / n
  pe <- sum(rowSums(tab) * colSums(tab)) / n^2
  k  <- (po - pe) / (1 - pe)
  se <- sqrt(po * (1 - po) / (n * (1 - pe)^2))
  c(k = k, lo = k - 1.96 * se, hi = k + 1.96 * se)
}
thr <- list(`≥140/90 mmHg` = c(140, 90), `≥130/80 mmHg` = c(130, 80))
t8 <- list()
for (th in names(thr)) {
  cls <- sapply(c("M", "A", "E"), function(dv)
    d[[paste0(dv, "_sbp")]] >= thr[[th]][1] | d[[paste0(dv, "_dbp")]] >= thr[[th]][2])
  for (dv in c("M", "A", "E")) {
    if (dv == "M") {
      t8[[paste(th, dv)]] <- tibble(Threshold = th, Device = dev_lab[dv],
        `Classified high, n (%)` = n_pct(sum(cls[, dv]), N),
        `Agreement with mercury, %` = "Reference", `Cohen's κ (95% CI)` = "—",
        `Discordant (dev+/Hg−, dev−/Hg+)` = "—", `McNemar p` = "—")
    } else {
      kc <- kappa_ci(cls[, dv], cls[, "M"])
      mc <- mcnemar.test(table(factor(cls[, dv], c(FALSE, TRUE)), factor(cls[, "M"], c(FALSE, TRUE))))
      t8[[paste(th, dv)]] <- tibble(Threshold = th, Device = dev_lab[dv],
        `Classified high, n (%)` = n_pct(sum(cls[, dv]), N),
        `Agreement with mercury, %` = f1(100 * mean(cls[, dv] == cls[, "M"])),
        `Cohen's κ (95% CI)` = ci_txt(kc["k"], kc["lo"], kc["hi"], 2),
        `Discordant (dev+/Hg−, dev−/Hg+)` = paste0(sum(cls[, dv] & !cls[, "M"]), " / ",
                                                   sum(!cls[, dv] & cls[, "M"])),
        `McNemar p` = fp(mc$p.value))
    }
  }
}
t8 <- bind_rows(t8)

# =============================================================================
# 8. Inter-arm differences (Table 9) and terminal-digit preference (Table 10)
# =============================================================================
t9 <- list()
for (bp in names(bp_types)) for (dv in c("M", "A", "E")) {
  r1 <- d[[read_var[[bp]][[dv]][1]]]; r2 <- d[[read_var[[bp]][[dv]][2]]]
  ok <- !is.na(r1) & !is.na(r2)
  df <- r1[ok] - r2[ok]
  tt <- t.test(df)
  t9[[paste(bp, dv)]] <- tibble(BP = bp_types[bp], Device = dev_lab[dv], n = sum(ok),
    `Right − left, mean (95% CI)` = ci_txt(mean(df), tt$conf.int[1], tt$conf.int[2]),
    `SD` = f1(sd(df)), `p (paired t)` = fp(tt$p.value),
    `Mean |right − left| ± SD` = paste0(f1(mean(abs(df))), " ± ", f1(sd(abs(df)))),
    `|Difference| ≥10 mmHg, n (%)` = n_pct(sum(abs(df) >= 10), sum(ok)))
}
t9 <- bind_rows(t9)

digits_long <- d %>%
  select(id, all_of(rd)) %>%
  pivot_longer(-id, values_to = "val", names_to = "var") %>%
  filter(!is.na(val)) %>%
  mutate(Device = case_when(str_starts(var, "m") ~ "Mercury",
                            str_starts(var, "ane") ~ "Aneroid",
                            TRUE ~ "Electronic"),
         Device = factor(Device, levels = c("Mercury", "Aneroid", "Electronic")),
         digit = val %% 10)
t10 <- digits_long %>% group_by(Device) %>%
  summarise(`Readings, n` = as.character(n()),
            `Ending in 0, %` = f1(100 * mean(digit == 0)),
            `Ending in 5, %` = f1(100 * mean(digit == 5)),
            `Ending in 0 or 5, %` = f1(100 * mean(digit %in% c(0, 5))),
            `Odd final digit, %` = f1(100 * mean(digit %% 2 == 1)),
            `χ² uniform digits (df 9); p` = {
              ch <- chisq.test(table(factor(digit, 0:9)))
              paste0(f1(ch$statistic, 0), "; ", fp(ch$p.value))
            }, .groups = "drop") %>%
  mutate(Device = as.character(Device))

# =============================================================================
# 9. Sensitivity analyses (Table 11)
# =============================================================================
bias_loa <- function(data, a, b, bp) {
  x <- data[[paste0(a, "_", bp)]]; y <- data[[paste0(b, "_", bp)]]
  ok <- !is.na(x) & !is.na(y); df <- x[ok] - y[ok]
  tt <- t.test(df); s <- sd(df)
  paste0(f1(mean(df)), " (", f1(tt$conf.int[1]), " to ", f1(tt$conf.int[2]), ")\n[",
         f1(mean(df) - 1.96 * s), ", ", f1(mean(df) + 1.96 * s), "]")
}
right_arm <- d %>% mutate(M_sbp = m1sbp, M_dbp = m1dbp, A_sbp = ane1sb, A_dbp = ane1dbp,
                          E_sbp = e1SBP, E_dbp = e1dbp)
left_arm  <- d %>% mutate(M_sbp = m2sbp, M_dbp = m2dbp, A_sbp = ane2sbp, A_dbp = ane2dbp,
                          E_sbp = e2sbp, E_dbp = e2dbp)
sens_sets <- list(
  "Primary (age ≥18, two-arm mean)" = d,
  "All participants incl. age <18" = d_all,
  "Excluding antihypertensive users" = d %>% filter(drugs == "No"),
  "Right arm only (reading 1)" = right_arm,
  "Left arm only (reading 2)" = left_arm)
t11 <- list()
for (bp in names(bp_types)) for (nm in names(sens_sets)) {
  ds <- sens_sets[[nm]]
  row <- tibble(BP = bp_types[bp], Analysis = nm, n = as.character(nrow(ds)))
  for (i in seq_len(nrow(pairs)))
    row[[pairs$label[i]]] <- bias_loa(ds, pairs$a[i], pairs$b[i], bp)
  t11[[paste(bp, nm)]] <- row
}
t11 <- bind_rows(t11)

# =============================================================================
# 10. Figures
# =============================================================================
theme_set(theme_minimal(base_size = 10) +
          theme(panel.grid.minor = element_blank(),
                plot.title = element_text(face = "bold", size = 10),
                strip.text = element_text(face = "bold")))

ba_plot <- function(bp, key) {
  pr <- pairs[pairs$key == key, ]
  a  <- agree %>% filter(bp == !!bp, key == !!key)
  x  <- d[[paste0(pr$a, "_", bp)]]; y <- d[[paste0(pr$b, "_", bp)]]
  dd <- tibble(mn = (x + y) / 2, df = x - y)
  ggplot(dd, aes(mn, df)) +
    geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
    geom_point(alpha = 0.3, size = 0.9, colour = col_blue,
               position = position_jitter(width = 0.25, height = 0.25, seed = 1)) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = col_green,
                linewidth = 0.6) +
    geom_hline(yintercept = a$bias, colour = "black", linewidth = 0.6) +
    geom_hline(yintercept = c(a$loa_lo, a$loa_hi), colour = col_amber,
               linetype = "dashed", linewidth = 0.6) +
    annotate("text", x = Inf, y = c(a$bias, a$loa_lo, a$loa_hi), hjust = 1.05,
             vjust = -0.4, size = 2.7,
             label = c(paste0("Bias ", f1(a$bias)),
                       paste0("−1.96 SD ", f1(a$loa_lo)),
                       paste0("+1.96 SD ", f1(a$loa_hi)))) +
    labs(title = paste0(pr$label, ", ", bp_types[bp]),
         x = paste0("Mean of the two devices (mmHg)"),
         y = "Difference (mmHg)")
}
fig1 <- (ba_plot("sbp", "AM") | ba_plot("dbp", "AM")) /
        (ba_plot("sbp", "EM") | ba_plot("dbp", "EM")) /
        (ba_plot("sbp", "EA") | ba_plot("dbp", "EA")) +
  plot_annotation(caption = paste0(
    "Solid black: mean bias; dashed amber: 95% limits of agreement; green: regression of difference on mean ",
    "(proportional bias).\nPoints jittered by ±0.25 mmHg to show overlapping values."))
safe_write(ggsave("Graph/Fig1_Bland_Altman.png", fig1, width = 9, height = 11, dpi = 300, bg = "white"),
           "Graph/Fig1_Bland_Altman.png")

long_dev <- d %>%
  select(id, M_sbp:E_dbp) %>%
  pivot_longer(-id, names_to = c("dev", "bp"), names_sep = "_") %>%
  mutate(Device = factor(dev_lab[dev], levels = dev_lab),
         BP = factor(bp_types[bp], levels = bp_types))
fig2 <- ggplot(long_dev, aes(Device, value, fill = Device)) +
  geom_violin(alpha = 0.35, colour = NA, scale = "width") +
  geom_boxplot(width = 0.22, outlier.size = 0.6, outlier.alpha = 0.4, alpha = 0.9) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2.2, fill = "white") +
  facet_wrap(~BP, scales = "free_y") +
  scale_fill_manual(values = dev_cols, guide = "none") +
  labs(x = NULL, y = "Blood pressure (mmHg)",
       caption = "Box: median and IQR; diamond: mean; violin: distribution of participant device means.")
safe_write(ggsave("Graph/Fig2_BP_by_device.png", fig2, width = 8, height = 4.5, dpi = 300, bg = "white"),
           "Graph/Fig2_BP_by_device.png")

band_long <- agree %>%
  select(bp, label, n, w5, w10, w15) %>%
  pivot_longer(w5:w15, names_to = "band", values_to = "x") %>%
  mutate(band = factor(band, c("w5", "w10", "w15"), c("≤5 mmHg", "≤10 mmHg", "≤15 mmHg")),
         pct = 100 * x / n,
         label = factor(label, pairs$label),
         BP = factor(bp_types[bp], levels = bp_types))
fig3 <- ggplot(band_long, aes(label, pct, fill = band)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_text(aes(label = f1(pct, 0)), position = position_dodge(0.8), vjust = -0.3, size = 2.7) +
  facet_wrap(~BP) +
  scale_fill_manual(values = c(col_blue, col_amber, col_green), name = "Absolute difference") +
  scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 20)) +
  labs(x = NULL, y = "Participants (%)") +
  theme(axis.text.x = element_text(angle = 20, hjust = 1), legend.position = "top")
safe_write(ggsave("Graph/Fig3_Difference_bands.png", fig3, width = 8, height = 4.5, dpi = 300, bg = "white"),
           "Graph/Fig3_Difference_bands.png")

fig4 <- digits_long %>% count(Device, digit) %>% group_by(Device) %>%
  mutate(pct = 100 * n / sum(n)) %>%
  ggplot(aes(factor(digit), pct, fill = Device)) +
  geom_col(width = 0.75) +
  geom_hline(yintercept = 10, linetype = "dashed", colour = "grey30") +
  facet_wrap(~Device) +
  scale_fill_manual(values = dev_cols, guide = "none") +
  labs(x = "Terminal digit of recorded reading", y = "Readings (%)",
       caption = "Dashed line: 10% expected for each digit if no rounding preference. All SBP and DBP readings, both arms.")
safe_write(ggsave("Graph/Fig4_Terminal_digit.png", fig4, width = 8, height = 3.5, dpi = 300, bg = "white"),
           "Graph/Fig4_Terminal_digit.png")

# =============================================================================
# 11. Word report
# =============================================================================
set_flextable_defaults(font.family = "Calibri", font.size = 9, padding = 2)

ft_make <- function(df, group_col = NULL, font = 9, bold_hdr_rows = NULL, max_w = 6.5) {
  if (!is.null(group_col)) {
    df <- as_grouped_data(df, groups = group_col)
    gi <- which(!is.na(df[[group_col]]))
    ft <- as_flextable(df, hide_grouplabel = TRUE) %>%
      bold(i = gi, bold = TRUE) %>%
      bg(i = gi, bg = "#EAF2F8")
  } else {
    ft <- flextable(df)
  }
  ft <- ft %>% theme_booktabs() %>% bold(part = "header") %>%
    fontsize(size = font, part = "all") %>%
    align(j = 1, align = "left", part = "all") %>%
    align(j = -1, align = "center", part = "all") %>%
    valign(valign = "center", part = "header") %>%
    autofit() %>%
    fit_to_width(max_width = max_w) %>%
    set_table_properties(layout = "fixed")
  if (!is.null(bold_hdr_rows)) ft <- bold(ft, i = bold_hdr_rows, j = 1)
  ft
}
foot <- function(doc, txt) body_add_fpar(doc, fpar(ftext(txt, fp_text(font.size = 8, italic = FALSE,
                                                                       font.family = "Calibri"))))
cap  <- function(doc, txt) body_add_fpar(doc, fpar(ftext(txt, fp_text(font.size = 10.5, bold = TRUE,
                                                                       font.family = "Calibri")),
                                                   fp_p = fp_par(padding.top = 10, padding.bottom = 4)))
para <- function(doc, txt) body_add_fpar(doc, fpar(ftext(txt, fp_text(font.size = 10.5, font.family = "Calibri")),
                                                   fp_p = fp_par(padding.bottom = 6, text.align = "justify")))
# Headings as formatted paragraphs: the default template auto-numbers its heading styles
head1 <- function(doc, txt) body_add_fpar(doc, fpar(ftext(txt, fp_text(font.size = 15, bold = TRUE,
                              font.family = "Calibri", color = "#1F3864")), fp_p = fp_par(padding.bottom = 6)))
head2 <- function(doc, txt) body_add_fpar(doc, fpar(ftext(txt, fp_text(font.size = 12.5, bold = TRUE,
                              font.family = "Calibri", color = "#1F3864")), fp_p = fp_par(padding.top = 10, padding.bottom = 4)))
landscape_end <- function(doc) body_end_block_section(doc, block_section(
  prop_section(page_size = page_size(orient = "landscape"), type = "nextPage")))
portrait_end  <- function(doc) body_end_block_section(doc, block_section(
  prop_section(page_size = page_size(orient = "portrait"), type = "nextPage")))

# ---- Key numbers for the narrative ------------------------------------------
g <- function(bp, key) agree %>% filter(bp == !!bp, key == !!key)
hdr_rows <- function(df) which(!str_starts(df[[1]], "   "))
mean_by  <- function(dv, bp) mean(d[[paste0(dv, "_", bp)]])
ra_s <- omni$sbp$ra; ra_d <- omni$dbp$ra
seq_m <- function(bp, gname) mean(d[[paste0("d_EM_", bp)]][d$seq_group == gname])
seq_adj <- coef(lm(d_EM_sbp ~ I(age/10) + sex + I(bmi/5) + I(level_sbp/10) + seq_group, data = d))[["seq_groupMercury first"]]
hi140 <- sapply(c("M", "A", "E"), function(dv) d[[paste0(dv, "_sbp")]] >= 140 | d[[paste0(dv, "_dbp")]] >= 90)
htn  <- colMeans(hi140)
disc <- t(sapply(c("A", "E"), function(dv) c(sum(hi140[, dv] & !hi140[, "M"]), sum(!hi140[, dv] & hi140[, "M"]))))
kap  <- sapply(c("A", "E"), function(dv) kappa_ci(hi140[, dv], hi140[, "M"])["k"])
names(kap) <- c("A", "E")
digit05 <- digits_long %>% group_by(Device) %>% summarise(p = 100 * mean(digit %in% c(0, 5)))
p05 <- setNames(digit05$p, digit05$Device)

res_txt <- c(
  sprintf(paste0(
    "Of 1,000 participants enrolled, %d were aged below the protocol minimum of 18 years and were excluded, leaving %d ",
    "in the primary analysis. Participants were young (median age %s years) and predominantly male (%s%%); %s%% were ",
    "measured with the electronic device first and %s%% with the mercury device first. %s"),
    nrow(under18), N, f1(median(d$age), 0), f1(100 * mean(d$sex == "Male", na.rm = TRUE)),
    f1(100 * mean(d$seq_group == grp[1])), f1(100 * mean(d$seq_group == grp[2])),
    {
      sig <- t1[[1]][suppressWarnings(as.numeric(sub("<", "", t1[["p-value*"]]))) < 0.05 & t1[["p-value*"]] != ""]
      sig <- ifelse(str_starts(sig, "   "), "family history", str_squish(sub(",.*|\\(.*", "", sig)))
      sig <- str_remove(sig, "[†‡*]")
      if (length(sig) == 0) "Participant characteristics did not differ significantly between the two sequence groups (Table 1)."
      else if (length(unique(sig)) > 5)
        paste0("The two sequence groups differed in most characteristics (", length(unique(sig)),
               " of the variables in Table 1, including age, sex, smoking, physical activity, BMI and antihypertensive ",
               "drug use), so device sequence is included as a covariate in the multivariable model (Table 7).")
      else paste0("The two sequence groups differed in ", paste(unique(sig), collapse = ", "),
                  " (Table 1), so device sequence is included as a covariate in the multivariable model (Table 7).")
    }),
  sprintf(paste0(
    "Mean systolic BP was %s mmHg with the mercury, %s mmHg with the aneroid and %s mmHg with the electronic device; ",
    "the corresponding diastolic means were %s, %s and %s mmHg. The device means differed significantly for both SBP ",
    "(Greenhouse–Geisser corrected F = %.1f, p < 0.001, partial η² = %.2f) and DBP (F = %.1f, p < 0.001, partial η² = %.2f), ",
    "%s"),
    f1(mean_by("M", "sbp")), f1(mean_by("A", "sbp")), f1(mean_by("E", "sbp")),
    f1(mean_by("M", "dbp")), f1(mean_by("A", "dbp")), f1(mean_by("E", "dbp")),
    ra_s$F, ra_s$eta_p, ra_d$F, ra_d$eta_p,
    if (omni$sbp$fr$p.value < 0.05 && omni$dbp$fr$p.value < 0.05) "and the Friedman test agreed."
    else "but the Friedman test did not agree for both outcomes (Table 2)."),
  sprintf(paste0(
    "For SBP, the electronic device read higher than mercury by %s mmHg (95%% CI %s to %s) and higher than the aneroid by ",
    "%s mmHg (%s to %s), while the aneroid read lower than mercury by %s mmHg (%s to %s). For DBP the differences were ",
    "smaller: aneroid − mercury %s mmHg, electronic − mercury %s mmHg and electronic − aneroid %s mmHg. %s"),
    f1(g("sbp", "EM")$bias), f1(g("sbp", "EM")$bias_lo), f1(g("sbp", "EM")$bias_hi),
    f1(g("sbp", "EA")$bias), f1(g("sbp", "EA")$bias_lo), f1(g("sbp", "EA")$bias_hi),
    f1(abs(g("sbp", "AM")$bias)), f1(g("sbp", "AM")$bias_lo), f1(g("sbp", "AM")$bias_hi),
    f1(g("dbp", "AM")$bias), f1(g("dbp", "EM")$bias), f1(g("dbp", "EA")$bias),
    if (all(agree$p_t_holm < 0.05))
      paste0("All six pairwise differences were significant after Holm adjustment (largest adjusted p = ",
             fp(max(agree$p_t_holm)), "), although the electronic − mercury DBP difference is too small to matter clinically.")
    else paste0("After Holm adjustment, ", sum(agree$p_t_holm >= 0.05), " of six differences were not significant (Table 3).")),
  sprintf(paste0(
    "The 95%% limits of agreement were wide for every pair. For SBP they spanned %s to %s mmHg for electronic vs mercury, ",
    "%s to %s mmHg for aneroid vs mercury and %s to %s mmHg for electronic vs aneroid. Only %s%% of participants had an ",
    "electronic–mercury SBP difference within 5 mmHg, %s%% within 10 mmHg and %s%% within 15 mmHg; the aneroid agreed more ",
    "closely with mercury (%s%%, %s%% and %s%%). Both manual devices therefore agree with each other far better than either ",
    "agrees with the electronic device."),
    f1(g("sbp", "EM")$loa_lo), f1(g("sbp", "EM")$loa_hi),
    f1(g("sbp", "AM")$loa_lo), f1(g("sbp", "AM")$loa_hi),
    f1(g("sbp", "EA")$loa_lo), f1(g("sbp", "EA")$loa_hi),
    f1(100 * g("sbp", "EM")$w5 / N), f1(100 * g("sbp", "EM")$w10 / N), f1(100 * g("sbp", "EM")$w15 / N),
    f1(100 * g("sbp", "AM")$w5 / N), f1(100 * g("sbp", "AM")$w10 / N), f1(100 * g("sbp", "AM")$w15 / N)),
  sprintf(paste0(
    "Using the ≥140/90 mmHg threshold, %s%% of participants were classified as having high BP by mercury, %s%% by aneroid ",
    "and %s%% by the electronic device (Table 8). Compared with mercury, the electronic device classified %d additional ",
    "participants as high and missed %d (κ = %s); the aneroid classified %d additional participants as high and missed %d (κ = %s)."),
    f1(100 * htn["M"]), f1(100 * htn["A"]), f1(100 * htn["E"]),
    disc["E", 1], disc["E", 2], f1(kap["E"], 2), disc["A", 1], disc["A", 2], f1(kap["A"], 2)),
  sprintf(paste0(
    "Data quality: %s%% of mercury and %s%% of aneroid readings end in 0 or 5, compared with an expected 20%% "
    , "(and 0%% odd digits if readings were taken to the nearest 2 mmHg, as the protocol requires), versus %s%% for the ",
    "electronic device. This strong terminal-digit preference in the manual readings inflates their apparent agreement ",
    "with each other and adds rounding error to every comparison involving a manual device."),
    f1(p05["Mercury"]), f1(p05["Aneroid"]), f1(p05["Electronic"])),
  sprintf(paste0(
    "Device sequence: the electronic − mercury SBP difference was %s mmHg when the electronic device was used first and ",
    "%s mmHg when mercury was used first (DBP: %s vs %s mmHg). After adjustment for age, sex, BMI and BP level the ",
    "sequence effect remained %s mmHg for SBP (Table 7a), i.e. whichever device is used first tends to read higher. ",
    "The aneroid − mercury difference was largely unaffected. The sequence groups are two consecutive blocks of records ",
    "(records 1–415 electronic first, 416–1000 mercury first) rather than a randomised or alternating allocation, and they ",
    "differ in age, smoking and other characteristics (Table 1), so the sequence effect cannot be fully separated from a ",
    "change in recruitment period, observers or device condition between the two blocks. The averaged estimate over both ",
    "sequences (Tables 3–5) is the best available estimate of the device difference but carries this caveat."),
    f1(seq_m("sbp", grp[1])), f1(seq_m("sbp", grp[2])), f1(seq_m("dbp", grp[1])), f1(seq_m("dbp", grp[2])),
    f1(abs(seq_adj))))

# ---- Assemble ---------------------------------------------------------------
doc <- read_docx()
doc <- doc %>%
  head1("Comparison of Blood Pressure Measured with Mercury, Aneroid and Automated Electronic Sphygmomanometers") %>%
  para("Hypertension and Research Center, Rangpur, Bangladesh — Statistical analysis report") %>%
  para(paste0("Analysis date: ", format(Sys.Date(), "%d %B %Y"), ". Data: BP measurement with different devices.sav (n = 1,000).")) %>%
  head2("1. Methods summary") %>%
  para(paste0(
    "Each participant had BP measured twice with each of three devices: a mercury sphygmomanometer, an aneroid ",
    "sphygmomanometer and an automated electronic (oscillometric) device. According to the case report form, the first ",
    "reading of each device was taken on the right arm and the second on the left arm. Participants were allocated to ",
    "one of two device sequences (electronic first or mercury first). For each device the mean of the two readings was ",
    "calculated for SBP and DBP and re-derived from the raw readings, because ", n_bad_mean, " hand-entered mean values in ",
    "the data file disagreed with their own readings.")) %>%
  para(paste0(
    "Following the protocol, device means were compared with one-way repeated-measures ANOVA (Greenhouse–Geisser ",
    "correction for non-sphericity) and the Friedman test, followed by pairwise paired t-tests and Wilcoxon signed-rank ",
    "tests with Holm adjustment. Agreement was assessed with Bland–Altman analysis (mean bias and 95% limits of agreement ",
    "with confidence intervals), proportional bias (regression of the difference on the pair mean), heteroscedasticity, ",
    "the intraclass correlation coefficient (ICC(A,1), absolute agreement) and Lin's concordance correlation coefficient. ",
    "The proportions of participants whose paired difference fell within 5, 10 and 15 mmHg are reported descriptively; ",
    "they are not ISO 81060-2 validation criteria and this study does not validate any device. Differences were explored ",
    "by age, sex, BMI, BP level and device sequence, and in a multivariable linear regression. Agreement in hypertension ",
    "classification was assessed with Cohen's kappa and McNemar's test. A two-sided p < 0.05 was considered significant.")) %>%
  para(paste0(
    "Deviations from the protocol forced by the data: (i) arm circumference and cuff size were not recorded, so BMI is used ",
    "as the nearest available body-size variable in the subgroup analysis; (ii) readings were taken on alternate arms rather ",
    "than on the same arm, so the device mean averages both arms; right-arm-only and left-arm-only results are given as ",
    "sensitivity analyses; (iii) the position of the aneroid device in the sequence was not recorded; (iv) six participants ",
    "aged 15–17 years were excluded per the inclusion criteria (included in a sensitivity analysis); (v) one mercury SBP ",
    "reading of 12 mmHg and one BMI of 2.22 kg/m² were treated as entry errors and set to missing.")) %>%
  para(paste0(
    "Note on device order: the protocol required a randomised or balanced device sequence. The dataset records only ",
    "whether the electronic or the mercury device was used first, and the two sequences occur in two consecutive blocks ",
    "of records. Device sequence is therefore analysed as a subgroup and as a covariate.")) %>%
  head2("2. Main findings")
for (tx in res_txt) doc <- para(doc, tx)

doc <- doc %>% body_add_break() %>%
  cap("Table 1. Characteristics of participants, overall and by device sequence") %>%
  body_add_flextable(ft_make(t1, bold_hdr_rows = hdr_rows(t1))) %>%
  foot(paste0("Values are n (%) unless stated. Percentages use non-missing values (sex missing for 1 participant, BMI for 1). ",
              "*p-value comparing sequence groups: Welch t-test (mean ± SD), Mann–Whitney U test (median (IQR)), ",
              "chi-square test or Fisher's exact test (simulated, 10,000 replicates) when any expected count < 5. ",
              "†Among current and ex-smokers (n = ", nrow(smk), "). ‡Multiple responses allowed. BMI categories follow WHO ",
              "Asian cut-offs. Awareness 'Not applicable' as coded on the case report form."))

doc <- doc %>% portrait_end() %>%
  cap("Table 2. Blood pressure (mmHg) by device and reading") %>%
  body_add_flextable(ft_make(t2, group_col = "BP", max_w = 9.2) %>% merge_v(j = "Overall test§") ) %>%
  foot(paste0("Reading 1 was taken on the right arm and reading 2 on the left arm (case report form). Device mean = mean ",
              "of the two readings, re-derived from raw values (for one participant with an implausible left-arm mercury ",
              "SBP of 12 mmHg, the right-arm value alone). §One-way repeated-measures ANOVA on device means with ",
              "Greenhouse–Geisser (GG) correction (Mauchly's test of sphericity p ",
              ifelse(ra_s$p_mauchly < 0.001, "<0.001", paste("=", fp(ra_s$p_mauchly))), " for SBP and p ",
              ifelse(ra_d$p_mauchly < 0.001, "<0.001", paste("=", fp(ra_d$p_mauchly))), " for DBP); ",
              "Friedman test as the non-parametric equivalent. n = ", N, ".")) %>%
  cap("Table 3. Pairwise differences between devices (first device minus second device)") %>%
  body_add_flextable(ft_make(t3, group_col = "BP", max_w = 9.2)) %>%
  foot(paste0("Differences are participant-level (first device − second device) in mmHg; positive values mean the first ",
              "device reads higher. 95% CI from the paired t distribution. dz = mean difference / SD of differences ",
              "(Cohen's effect size for paired data). p-values from paired t-tests and Wilcoxon signed-rank tests, each ",
              "Holm-adjusted for the three comparisons within SBP and within DBP. n = ", N, ".")) %>%
  cap("Table 4. Bland–Altman agreement between devices") %>%
  body_add_flextable(ft_make(t4, group_col = "BP", font = 8, max_w = 9.2)) %>%
  foot(paste0("Bias = mean of (first − second device), mmHg. LoA = 95% limits of agreement (bias ± 1.96 SD of the ",
              "differences); CIs for the LoA use the approximate standard error √(3s²/n) (Bland & Altman, 1999). ",
              "Proportional bias = slope from a linear regression of the difference on the mean of the two devices; a ",
              "non-zero slope means the bias changes with BP level. Heteroscedasticity = Spearman correlation between the ",
              "absolute difference and the pair mean. ICC(A,1) = two-way random-effects, absolute-agreement, single-measure ",
              "intraclass correlation. CCC = Lin's concordance correlation coefficient. Correlation-type indices are ",
              "secondary and are not interpreted as agreement on their own; the ICC confidence intervals are wide ",
              "because, with only two devices, the systematic device effect is estimated on a single degree of freedom. n = ", N, ".")) %>%
  cap("Table 5. Participants whose paired device difference fell within predefined bands") %>%
  body_add_flextable(ft_make(t5, group_col = "BP", max_w = 9.2)) %>%
  foot(paste0("Values are n (%; 95% Wilson CI) of ", N, " participants, based on the absolute difference between ",
              "participant device means. These descriptive bands are NOT the ISO 81060-2 / AAMI / BHS validation ",
              "criteria and must not be presented as device validation (protocol section 14).")) %>%
  landscape_end()

for (bp in names(bp_types)) {
  doc <- doc %>%
    cap(paste0("Table 6", c(sbp = "a", dbp = "b")[bp], ". Device differences in ", tolower(sub(" BP", "", bp_types[bp])), " BP",
               " (mmHg) by subgroup, mean ± SD")) %>%
    body_add_flextable(ft_make(t6[[bp]], bold_hdr_rows = hdr_rows(t6[[bp]]))) %>%
    foot(paste0("Differences are first device − second device. p-values from one-way ANOVA of the difference across ",
                "subgroup levels. BP category is defined by the mercury reference device mean (normal <120/80; ",
                "high-normal 120–139/80–89; hypertensive ≥140/90); because the mercury value enters both the category ",
                "and the differences involving mercury, part of the trend across BP category in those columns reflects ",
                "regression to the mean. Arm circumference / cuff size, specified in the protocol, was not recorded; ",
                "BMI (WHO Asian cut-offs) is shown instead. Sex missing for 1 participant and BMI for 1."))
}
for (bp in names(bp_types)) {
  doc <- doc %>%
    cap(paste0("Table 7", c(sbp = "a", dbp = "b")[bp], ". Multivariable linear regression of the device difference in ",
               tolower(sub(" BP", "", bp_types[bp])), " BP on participant characteristics")) %>%
    body_add_flextable(ft_make(t7[[bp]])) %>%
    foot(paste0("Values are regression coefficients β (95% CI); p, in mmHg of difference (first − second device) per ",
                "unit of the predictor, mutually adjusted for all predictors in the table. BP level is the participant's ",
                "mean ", toupper(bp), " across all three devices (chosen instead of one device's value to limit regression ",
                "to the mean). Complete cases only (BMI and/or sex missing for 2 participants)."))
}
doc <- doc %>%
  cap("Table 8. Classification of high blood pressure by device and agreement with the mercury device") %>%
  body_add_flextable(ft_make(t8, group_col = "Threshold")) %>%
  foot(paste0("High BP = mean SBP ≥ threshold or mean DBP ≥ threshold for that device (single-visit research ",
              "measurement, not a clinical diagnosis). ≥140/90 mmHg is the protocol referral threshold; ≥130/80 mmHg is ",
              "the ACC/AHA 2017 stage 1 threshold. κ = Cohen's kappa with asymptotic 95% CI. Discordant = classified high ",
              "by the device but not by mercury / classified high by mercury but not by the device. McNemar's test with ",
              "continuity correction tests whether the device classifies more or fewer participants as high than mercury. ",
              "n = ", N, ".")) %>%
  portrait_end() %>%
  cap("Table 9. Inter-arm differences (right − left) within each device") %>%
  body_add_flextable(ft_make(t9, group_col = "BP", max_w = 9.2)) %>%
  foot(paste0("Reading 1 (right arm) − reading 2 (left arm) for the same device. Because the two readings were taken ",
              "in sequence, the difference combines true inter-arm difference with within-person variability over time ",
              "and observer rounding. An inter-arm SBP difference ≥10 mmHg is a commonly used clinical flag. One ",
              "participant with an implausible left-arm mercury SBP is excluded from the mercury SBP row.")) %>%
  cap("Table 10. Terminal-digit preference in recorded readings (data quality)") %>%
  body_add_flextable(ft_make(t10, max_w = 9.2)) %>%
  foot(paste0("All SBP and DBP readings, both arms (4 per participant per device). Without rounding preference each ",
              "terminal digit is expected in 10% of readings (20% for 0 or 5). The protocol requires manual readings to the ",
              "nearest 2 mmHg, which would yield no odd final digits; the excess of 0 and 5 indicates rounding to the ",
              "nearest 5 mmHg by observers. χ² goodness-of-fit test against a uniform distribution of digits 0–9.")) %>%
  cap("Table 11. Sensitivity analyses: bias (95% CI) [95% limits of agreement], mmHg") %>%
  body_add_flextable(ft_make(t11, group_col = "BP", max_w = 9.2)) %>%
  foot(paste0("Primary = participants aged ≥18 years with device means averaged over both arms. 'All participants' adds ",
              "the six participants aged 15–17. Right- or left-arm-only analyses use the single reading taken on that ",
              "arm with each device instead of the two-arm mean (one participant has no valid left-arm mercury SBP).")) %>%
  landscape_end()

doc <- doc %>%
  cap("Figure 1. Bland–Altman plots for each pair of devices") %>%
  body_add_img("Graph/Fig1_Bland_Altman.png", width = 6.3, height = 7.7) %>%
  body_add_break() %>%
  cap("Figure 2. Distribution of participant device means for systolic and diastolic BP") %>%
  body_add_img("Graph/Fig2_BP_by_device.png", width = 6.3, height = 3.55) %>%
  cap("Figure 3. Percentage of participants with absolute paired differences within 5, 10 and 15 mmHg") %>%
  body_add_img("Graph/Fig3_Difference_bands.png", width = 6.3, height = 3.55) %>%
  body_add_break() %>%
  cap("Figure 4. Terminal-digit distribution of recorded readings by device") %>%
  body_add_img("Graph/Fig4_Terminal_digit.png", width = 6.3, height = 2.75) %>%
  head2("3. Interpretation and limitations") %>%
  para(paste0(
    "The automated electronic device systematically read higher than both manual devices for systolic BP, and the ",
    "aneroid device read slightly lower than mercury. The limits of agreement for every pair are much wider than the mean ",
    "biases, so even where the average difference is small, individual readings from two devices can differ by more than ",
    "10 mmHg. The two manual devices agree with each other more closely than either does with the electronic device; ",
    "part of this is likely shared observer behaviour (both were read by auscultation and both show heavy rounding to 0 ",
    "and 5), rather than true equivalence.")) %>%
  para(paste0(
    "The strongest unplanned finding is the order effect: the device used first read several mmHg higher. This is ",
    "consistent with the well-described fall in BP over repeated measurements (alerting reaction / habituation) and with ",
    "the right-arm reading, always taken first, being about 2 mmHg higher than the left-arm reading for every device ",
    "(Table 9). Because sequence was assigned in two consecutive blocks rather than randomised per participant and the ",
    "aneroid position was not recorded, the reported device differences may be partly sequence-dependent. A future study ",
    "should randomise device order per participant, record the full six-position sequence, use one arm, and record arm ",
    "circumference and cuff size.")) %>%
  para(paste0(
    "Limitations: single-centre convenience sample of predominantly young male attendants with a narrow BP range; no arm ",
    "circumference or cuff-size data; readings taken on alternate arms; incomplete recording of device order (aneroid ",
    "position unknown); heavy terminal-digit preference in manual readings; and sequential measurement, so time-related BP ",
    "variation contributes to the differences. Mercury is used as the comparator, not as a validated gold standard. The ",
    "results apply to the specific devices and observers used and do not constitute formal validation (ISO 81060-2) of ",
    "any device."))

safe_write(print(doc, target = "doc/BP_Device_Comparison_Results.docx"), "doc/BP_Device_Comparison_Results.docx")

# ---- Finish log -------------------------------------------------------------
logit("")
logit("3. Analysis summary")
logit(strrep("-", 70))
logit("   Mauchly sphericity p: SBP ", fp(ra_s$p_mauchly), ", DBP ", fp(ra_d$p_mauchly),
      "; GG epsilon SBP ", f1(ra_s$eps, 3), ", DBP ", f1(ra_d$eps, 3), ".")
for (i in seq_len(nrow(agree)))
  logit(sprintf("   %s %-22s bias %6.2f (%.2f to %.2f)  LoA %6.2f to %6.2f  within10 %.1f%%",
                toupper(agree$bp[i]), agree$label[i], agree$bias[i], agree$bias_lo[i], agree$bias_hi[i],
                agree$loa_lo[i], agree$loa_hi[i], 100 * agree$w10[i] / agree$n[i]))
logit("   Terminal digit 0/5 (%): ", paste0(names(p05), " ", f1(p05), collapse = "; "))
safe_write(writeLines(log_lines, log_file), log_file)
cat("\nDone.\n")
