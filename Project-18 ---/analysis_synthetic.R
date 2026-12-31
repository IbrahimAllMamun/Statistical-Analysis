# =============================================================================
# Project 18 - PMN metastasis in oral squamous cell carcinoma
#              Tables 1-6 from the SYNTHETIC practice dataset
# -----------------------------------------------------------------------------
# !! The input is artificial (see simulate_data.R). Every table produced here  !!
# !! is a practice output and must not be reported as patient findings.        !!
#
# Data   : Data/SYNTHETIC_pmn_practice_data.xlsx, sheet Data_SYNTHETIC (n = 125)
# Layout : table order, rows and wording follow doc/Manuscript_Dr.Jannat.docx
#
# Produces
#   doc/SYNTHETIC_Tables1-6.docx        - the six tables, labelled synthetic
#   doc/SYNTHETIC_reproduction_check.txt - data checks and a cell-by-cell
#                                          comparison with the manuscript
#
# Analytic decisions
#   * Medians and quartiles: R default (type 7).
#   * Continuous variables: Mann-Whitney U, normal approximation with continuity
#     correction (wilcox.test, exact = FALSE), because the values are tied.
#   * Categorical variables: Fisher's exact / Fisher-Freeman-Halton exact test.
#   * Proportions: Wilson score intervals without continuity correction.
#   * Logistic regression: maximum likelihood with Wald intervals and P values.
#     Adjusted model: lymphovascular invasion + non-PMN nodal metastasis only,
#     because there are just 25 events.
#   * No adjustment for multiple testing.
# Run from inside the project folder, after simulate_data.R.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(openxlsx); library(flextable); library(officer)
})
invisible(suppressWarnings(try(Sys.setlocale("LC_CTYPE", "C.UTF-8"), silent = TRUE)))

manuscript <- "doc/Manuscript_Dr.Jannat.docx"          # read only, never written
out_doc    <- "doc/SYNTHETIC_Tables1-6.docx"
out_log    <- "doc/SYNTHETIC_reproduction_check.txt"

log_lines <- character()
logit <- function(...) { x <- paste0(...); log_lines <<- c(log_lines, x); writeLines(x) }
# Windows locks files open in Word; warn rather than abort half-way
safe_write <- function(expr, file) tryCatch(expr, error = function(e)
  warning("Could not write ", file, " (open in another program?): ",
          conditionMessage(e), call. = FALSE))

# =============================================================================
# 1. Read and derive
# =============================================================================
raw <- read.xlsx("Data/SYNTHETIC_pmn_practice_data.xlsx", sheet = "Data_SYNTHETIC")
stopifnot(nrow(raw) == 125, all(grepl("^SYNTHETIC", raw$data_source)))

yes <- function(x) x %in% "Yes"
subsites <- c("Buccal mucosa", "Gingivobuccal sulcus", "Lower alveolus", "Upper alveolus",
              "Oral tongue", "Floor of mouth", "Retromolar trigone and other")
d <- raw %>% mutate(
  pmn      = pmn_metastatic_n > 0,                       # outcome
  nonpmn   = nonpmn_metastatic_nodes_n > 0,
  met_n    = nonpmn_metastatic_nodes_n + pmn_metastatic_n,
  lnr      = met_n / total_nodes_retrieved_n,
  pN_pos   = met_n > 0,
  ene_any  = yes(pmn_extranodal_extension) | yes(nonpmn_extranodal_extension),
  n_levels = yes(level_IA) + yes(level_IB_excl_pmn) + yes(level_II) + yes(level_III) +
             yes(level_IV) + yes(level_V),
  age_band = cut(age_years, c(-Inf, 40, 50, 60, Inf),
                 labels = c("\u226440", "41\u201350", "51\u201360", ">60")),
  sex      = factor(sex, levels = c("Female", "Male")),
  subsite  = factor(tumour_subsite, levels = subsites),
  cT       = factor(clinical_T, levels = paste0("cT", 1:4)),
  cN       = factor(clinical_N, levels = paste0("cN", 0:3)),
  stage    = factor(clinical_TNM_stage, levels = c("I", "II", "III", "IV")),
  neck     = factor(neck_dissection, levels = c("Selective", "Modified radical")),
  grade    = factor(differentiation, levels = c("Well", "Moderate", "Poor")),
  pT       = factor(pathological_T, levels = paste0("pT", 1:4)),
  cT_adv   = cT %in% c("cT3", "cT4"),
  cN_pos   = cN != "cN0",
  pT_adv   = pT %in% c("pT3", "pT4"))
pos <- d$pmn; neg <- !d$pmn; N <- nrow(d)

# =============================================================================
# 2. Coherence checks on the rows
# =============================================================================
logit(c("PROJECT 18 - SYNTHETIC PRACTICE DATA: REPRODUCTION CHECK",
      "Input is artificial. A match shows only that the generator worked.",
      strrep("=", 72), "1. Row-level checks (number of rows breaking each rule)"))
size_ok <- with(d, case_when(
  pT == "pT1" ~ tumour_dimension_cm <= 2 & depth_of_invasion_mm <= 5,
  pT == "pT2" ~ tumour_dimension_cm <= 4 & depth_of_invasion_mm <= 10 &
                !(tumour_dimension_cm <= 2 & depth_of_invasion_mm <= 5),
  pT == "pT3" ~ (tumour_dimension_cm > 2 & tumour_dimension_cm <= 4 & depth_of_invasion_mm > 10) |
                (tumour_dimension_cm > 4 & depth_of_invasion_mm <= 10),
  TRUE ~ (tumour_dimension_cm > 4 & depth_of_invasion_mm > 10) |
         yes(bone_invasion) | yes(skin_involvement)))
stage_calc <- with(d, case_when(cT == "cT4" | cN %in% c("cN2", "cN3") ~ "IV",
                                cT == "cT3" | cN == "cN1" ~ "III",
                                cT == "cT2" ~ "II", TRUE ~ "I"))
checks <- c(
  "pT disagrees with size, depth, bone or skin"      = sum(!size_ok),
  "Bone or skin invasion outside pT4"                = sum((yes(d$bone_invasion) | yes(d$skin_involvement)) & d$pT != "pT4"),
  "TNM stage disagrees with cT and cN"               = sum(stage_calc != d$stage),
  "More metastatic than retrieved PMNs"              = sum(d$pmn_metastatic_n > d$pmn_retrieved_n),
  "Involved levels exceed metastatic non-PMN nodes"  = sum(d$n_levels > d$nonpmn_metastatic_nodes_n),
  "Non-PMN metastasis without an involved level"     = sum(d$nonpmn & d$n_levels == 0),
  "More metastatic than retrieved nodes"             = sum(d$met_n > d$total_nodes_retrieved_n),
  "Extranodal extension without nodal metastasis"    = sum(d$ene_any & !d$pN_pos),
  "Level V assessed in a selective dissection"       = sum(d$level_V != "Not assessed" & d$neck == "Selective"))
for (i in seq_along(checks)) logit(sprintf("   %-52s %d", names(checks)[i], checks[i]))

# =============================================================================
# 3. Helpers
# =============================================================================
en <- "\u2013"; em <- "\u2014"
# Half-up rounding, as in SPSS/Excel; the 1e-9 absorbs floating-point error
f <- function(x, k) formatC(floor(x * 10^k + .5 + 1e-9) / 10^k, format = "f", digits = k)
fp <- function(p) ifelse(p < .001, "<0.001", f(p, 3))
np <- function(x, i = TRUE) { x <- x[i]; paste0(sum(x), " (", f(100 * mean(x), 1), ")") }
frac <- function(x, i) { x <- x[i]; paste0(sum(x), "/", length(x), " (", f(100 * mean(x), 1), ")") }
miqr <- function(x, i = TRUE, k = 1) { q <- quantile(x[i], c(.5, .25, .75), na.rm = TRUE)
  paste0(f(q[1], k), " (", f(q[2], k), en, f(q[3], k), ")") }
wilson <- function(x, n) { z <- qnorm(.975); p <- x / n
  ci <- (p + z^2 / (2 * n) + c(-1, 1) * z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / (1 + z^2 / n)
  paste0(f(100 * ci[1], 1), en, f(100 * ci[2], 1)) }
fisher <- function(x, i = TRUE) fisher.test(table(x[i], d$pmn[i]), workspace = 2e7)$p.value
mwu <- function(x) wilcox.test(x[pos], x[neg], exact = FALSE)$p.value
tab <- function(rows, header) { m <- do.call(rbind, rows); colnames(m) <- NULL
  list(header = header, body = m) }

# =============================================================================
# 4. Tables 1 and 2 - description
# =============================================================================
lv1 <- function(x, labels = levels(x)) lapply(seq_along(levels(x)), function(k) {
  s <- sum(x == levels(x)[k]); c(labels[k], s, f(100 * s / N, 1)) })
one <- function(label, x) list(c(label, sum(x), f(100 * mean(x), 1)))
h1  <- function(label) list(c(label, "", ""))
t1 <- tab(c(
  h1(paste0("Age (years), median (IQR): ", miqr(d$age_years))), lv1(d$age_band),
  h1("Sex"), lv1(d$sex),
  h1("Personal habits"), one("Tobacco smoking", yes(d$tobacco_smoking)),
  one("Smokeless tobacco consumption", yes(d$smokeless_tobacco)),
  one("Betel quid chewing", yes(d$betel_quid)),
  h1("Primary tumour subsite"), lv1(d$subsite),
  h1("Clinical T stage"), lv1(d$cT), h1("Clinical N stage"), lv1(d$cN),
  h1("Clinical TNM stage"), lv1(d$stage), h1("Neck dissection"), lv1(d$neck)),
  c("Characteristic (SIMULATED)", "n", "%"))

grades <- paste(c("Well", "Moderately", "Poorly"), "differentiated")
lv2 <- function(x, labels = levels(x)) lapply(seq_along(levels(x)), function(k)
  c(labels[k], np(x == levels(x)[k])))
t2 <- tab(c(
  list(c("Primary tumor characteristics", ""),
       c("Maximum tumor dimension, cm, median (IQR)", miqr(d$tumour_dimension_cm)),
       c("Depth of invasion, mm, median (IQR)", miqr(d$depth_of_invasion_mm)),
       c("Histological differentiation, n (%)", "")), lv2(d$grade, grades),
  list(c("Pathological tumor stage, n (%)", "")), lv2(d$pT),
  list(c("Histopathological features, n (%)", ""),
       c("Lymphovascular invasion", np(yes(d$lymphovascular_invasion))),
       c("Perineural invasion", np(yes(d$perineural_invasion))),
       c("Bone invasion", np(yes(d$bone_invasion))),
       c("Skin involvement", np(yes(d$skin_involvement))),
       c("Pathological nodal status, n (%)", ""),
       c("Node negative (pN0)", np(!d$pN_pos)), c("Node positive (pN+)", np(d$pN_pos)),
       c("Cervical lymph node characteristics", ""),
       c("Extranodal extension among node-positive patients, n/N (%)", frac(d$ene_any, d$pN_pos)),
       c("Total lymph nodes retrieved, median (IQR)", miqr(d$total_nodes_retrieved_n)),
       c("Metastatic lymph nodes, median (IQR)", miqr(d$met_n)),
       c("Lymph node ratio, median (IQR)", miqr(d$lnr, k = 2)))),
  c("Histopathological characteristics", paste0("Overall (N = ", N, ")")))

# =============================================================================
# 5. Tables 3 and 4 - PMN metastasis
# =============================================================================
pr <- function(label, x, i = rep(TRUE, N)) { k <- sum(x[i]); m <- sum(i)
  c(label, paste0(k, "/", m), f(100 * k / m, 1), wilson(k, m)) }
found <- d$pmn_retrieved_n > 0
t3a <- tab(list(
  pr("Histologically identifiable PMNs", found),
  pr("No histologically identifiable PMNs", !found),
  pr("Overall PMN metastasis", pos),
  pr("PMN metastasis among patients with identifiable PMNs", pos, found),
  pr("Occult PMN metastasis among cN0 patients", pos, !d$cN_pos),
  pr("PMN metastasis among cN+ patients", pos, d$cN_pos),
  pr("Isolated PMN metastasis", pos & !d$nonpmn),
  pr("PMN metastasis with other cervical nodal metastasis", pos & d$nonpmn),
  pr("Extranodal extension among patients with metastatic PMNs", yes(d$pmn_extranodal_extension), pos)),
  c("Parameters", "n/N", "Percentage (%)", "95% CI (%)"))

np_all <- sum(d$pmn_retrieved_n); np_met <- sum(d$pmn_metastatic_n)
t3b <- tab(list(
  c("Total number of PMNs retrieved", np_all), c("Total number of metastatic PMNs", np_met),
  c("Proportion of metastatic PMNs, n/N (%)",
    paste0(np_met, "/", np_all, " (", f(100 * np_met / np_all, 1), ")")),
  c("Number of PMNs retrieved per patient, median (IQR)", miqr(d$pmn_retrieved_n)),
  c("Number of metastatic PMNs per affected patient, median (IQR)", miqr(d$pmn_metastatic_n, pos)),
  c("Largest metastatic deposit, mm, median (IQR)", miqr(d$pmn_largest_deposit_mm, pos))),
  c("Characteristics", "Summary statistics"))

sub_lab <- replace(subsites, 6:7, c("Floor of the mouth", "Retromolar trigone and other subsites"))
r4 <- function(label, i) c(label, sum(i), sum(pos & i), sum(neg & i),
                           f(100 * mean(pos[i]), 1), wilson(sum(pos & i), sum(i)))
t4a <- tab(c(lapply(1:7, function(k) r4(sub_lab[k], d$subsite == subsites[k])),
             list(r4("Total", rep(TRUE, N)))),
  c("Primary tumor subsite", "Total (n)", "PMN positive (n)", "PMN negative (n)",
    "Metastasis (%)", "95% CI (%)"))
p_subsite <- fisher(d$subsite)

lvl <- function(label, x, ok = rep(TRUE, N)) c(label, sum(ok), frac(x, pos & ok), frac(x, neg & ok),
                                             fp(fisher(x, ok)))
t4b <- tab(list(
  lvl("Level IA", yes(d$level_IA)), lvl("Level IB (excluding PMNs)", yes(d$level_IB_excl_pmn)),
  lvl("Level II", yes(d$level_II)), lvl("Level III", yes(d$level_III)),
  lvl("Level IV", yes(d$level_IV), d$level_IV != "Not assessed"),
  lvl("Level V", yes(d$level_V), d$level_V != "Not assessed"),
  lvl("Multiple non-PMN cervical levels involved", d$n_levels > 1)),
  c("Cervical lymph node level", "Patients assessed (n)", "PMN-positive group, n/N (%)",
    "PMN-negative group, n/N (%)", "P value"))

# =============================================================================
# 6. Table 5 - comparison by PMN status
# =============================================================================
g3 <- function(label, x, p = "") c(label, np(x), np(x, pos), np(x, neg), p)
b5 <- function(label, x) list(g3(label, x, fp(fisher(x))))
m5 <- function(label, x) list(c(label, miqr(x), miqr(x, pos), miqr(x, neg), fp(mwu(x))))
h5 <- function(label, p = "") list(c(label, "", "", "", p))
l5 <- function(x, labels) lapply(seq_along(levels(x)), function(k) g3(labels[k], x == levels(x)[k]))
two <- function(label, x, labels) c(h5(label, fp(fisher(x))),
                                    list(g3(labels[1], !x), g3(labels[2], x)))
t5 <- tab(c(
  m5("Age, years, median (IQR)", d$age_years),
  h5("Sex, n (%)", fp(fisher(d$sex))), l5(d$sex, levels(d$sex)),
  h5("Personal habits, n (%)"), b5("Tobacco smoking", yes(d$tobacco_smoking)),
  b5("Smokeless tobacco consumption", yes(d$smokeless_tobacco)),
  b5("Betel quid chewing", yes(d$betel_quid)),
  h5("Primary tumor subsite, n (%)", fp(p_subsite)),
  l5(d$subsite, replace(subsites, 6, "Floor of the mouth")),
  m5("Tumor dimension, cm, median (IQR)", d$tumour_dimension_cm),
  m5("Depth of invasion, mm, median (IQR)", d$depth_of_invasion_mm),
  two("Clinical tumor stage, n (%)", d$cT_adv, paste0(c("cT1", "cT3"), en, c("cT2", "cT4"))),
  two("Clinical nodal status, n (%)", d$cN_pos, c("cN0", "cN+")),
  two("Pathological tumor stage, n (%)", d$pT_adv, paste0(c("pT1", "pT3"), en, c("pT2", "pT4"))),
  h5("Histological differentiation, n (%)", fp(fisher(d$grade))), l5(d$grade, grades),
  b5("Lymphovascular invasion, n (%)", yes(d$lymphovascular_invasion)),
  b5("Perineural invasion, n (%)", yes(d$perineural_invasion)),
  b5("Bone invasion, n (%)", yes(d$bone_invasion)),
  b5("Skin involvement, n (%)", yes(d$skin_involvement)),
  b5("Non-PMN cervical lymph node metastasis, n (%)", d$nonpmn),
  m5("Number of metastatic non-PMN cervical nodes, median (IQR)", d$nonpmn_metastatic_nodes_n),
  list(c("Extranodal extension among patients with non-PMN metastasis, n/N (%)",
         frac(yes(d$nonpmn_extranodal_extension), d$nonpmn),
         frac(yes(d$nonpmn_extranodal_extension), d$nonpmn & pos),
         frac(yes(d$nonpmn_extranodal_extension), d$nonpmn & neg),
         fp(fisher(yes(d$nonpmn_extranodal_extension), d$nonpmn))))),
  c("Characteristics", paste0("Overall (N = ", N, ")"), paste0("PMN positive (n = ", sum(pos), ")"),
    paste0("PMN negative (n = ", sum(neg), ")"), "P value"))

# =============================================================================
# 7. Table 6 - logistic regression
# =============================================================================
wald <- function(m, k) { s <- summary(m)$coefficients[k, ]; ci <- s[1] + c(-1, 1) * qnorm(.975) * s[2]
  c(paste0(f(exp(s[1]), 2), " (", f(exp(ci[1]), 2), en, f(exp(ci[2]), 2), ")"), fp(s[4])) }
crude <- function(x) wald(glm(pmn ~ x, binomial, data.frame(pmn = pos, x = as.numeric(x))), 2)
lvi <- as.numeric(yes(d$lymphovascular_invasion)); npm <- as.numeric(d$nonpmn)
adj <- glm(pos ~ lvi + npm, family = binomial)
r6 <- function(label, x, a = c(em, em)) c(label, crude(x), a)
t6 <- tab(list(
  r6("Age, per 10-year increase", d$age_years / 10), r6("Male sex", d$sex == "Male"),
  r6("Tobacco smoking", yes(d$tobacco_smoking)),
  r6("Smokeless tobacco consumption", yes(d$smokeless_tobacco)),
  r6("Betel quid chewing", yes(d$betel_quid)),
  r6("Tumor dimension, per cm increase", d$tumour_dimension_cm),
  r6("Depth of invasion, per mm increase", d$depth_of_invasion_mm),
  r6(paste0("Advanced clinical T stage (cT3", en, "cT4)"), d$cT_adv),
  r6("Clinically node-positive neck", d$cN_pos),
  r6(paste0("Advanced pathological T stage (pT3", en, "pT4)"), d$pT_adv),
  r6("Poor histological differentiation", d$grade == "Poor"),
  r6("Lymphovascular invasion", lvi, wald(adj, 2)),
  r6("Perineural invasion", yes(d$perineural_invasion)),
  r6("Bone invasion", yes(d$bone_invasion)), r6("Skin involvement", yes(d$skin_involvement)),
  r6("Non-PMN cervical lymph node metastasis", npm, wald(adj, 3))),
  c("Variables", "Crude OR (95% CI)", "P value", "Adjusted OR (95% CI)", "P value"))

tables <- list("Table 1" = t1, "Table 2" = t2, "Table 3A" = t3a, "Table 3B" = t3b,
               "Table 4A" = t4a, "Table 4B" = t4b, "Table 5" = t5, "Table 6" = t6)

# =============================================================================
# 8. Cell-by-cell comparison with the manuscript
# =============================================================================
clean <- function(x) trimws(gsub("\\s+", " ", gsub("*", "", x, fixed = TRUE)))
s <- docx_summary(read_docx(manuscript)); s <- s[s$content_type == "table cell", ]
ids <- unique(s$doc_index)
stopifnot(length(ids) == length(tables))
logit(c("", "2. Cell-by-cell comparison with the manuscript (labels and values)"))
total <- bad <- 0
for (k in seq_along(tables)) {
  m <- s[s$doc_index == ids[k], ]
  mine <- rbind(tables[[k]]$header, tables[[k]]$body)
  if (max(m$row_id) != nrow(mine) || max(m$cell_id) != ncol(mine))
    stop(names(tables)[k], ": layout differs from the manuscript")
  # Section rows may be merged in Word; cells the file does not hold stay blank
  theirs <- matrix("", nrow(mine), ncol(mine))
  theirs[cbind(m$row_id, m$cell_id)] <- ifelse(is.na(m$text), "", m$text)
  diffc <- which(clean(mine) != clean(theirs)); total <- total + length(mine); bad <- bad + length(diffc)
  logit(sprintf("   %-9s %3d cells, %d differ", names(tables)[k], length(mine), length(diffc)))
  for (j in diffc) { r <- row(mine)[j]; cc <- col(mine)[j]
    logit("      ", mine[r, 1], " | ", mine[1, cc], ": manuscript ", theirs[r, cc],
          ", dataset ", mine[r, cc]) }
}
logit(c(sprintf("   TOTAL     %3d cells, %d match, %d differ", total, total - bad, bad),
      paste0("   Table 4A footnote P = ", fp(p_subsite), " (manuscript 0.968)"),
      "", "3. Notes",
      paste0("   Crude P for non-PMN metastasis, unrounded: ",
             signif(summary(glm(pos ~ npm, family = binomial))$coefficients[2, 4], 4),
             ". It is fixed by the 2x2 counts"),
      "   (17/25 vs 39/100), so no dataset with those counts can give 0.012.",
      "   Mann-Whitney P values use R's continuity correction. SPSS applies none, so its",
      "   P values for this dataset differ slightly in the third decimal."))
safe_write(writeLines(enc2utf8(log_lines), out_log, useBytes = TRUE), out_log)

# =============================================================================
# 9. Word document
# =============================================================================
caps <- c(
  "Table 1. Demographic and clinical characteristics (N = 125)",
  "Table 2. Histopathological characteristics of the primary tumor and cervical lymph nodes (N = 125)",
  "Table 3A. Perimarginal lymph node identification and metastatic involvement",
  "Table 3B. Perimarginal lymph node yield and metastatic burden",
  "Table 4A. PMN metastasis according to primary tumor subsite",
  "Table 4B. PMN metastasis according to cervical lymph node involvement",
  "Table 5. Association between clinicopathological characteristics and PMN metastasis",
  "Table 6. Univariable and multivariable logistic regression for PMN metastasis")
syn <- "SYNTHETIC DATA: artificial practice records, not patients. "
abbr <- "PMN: perimarginal lymph node; CI: confidence interval; IQR: interquartile range. "
foot <- paste0(syn, c(
  "Values are n and %. Personal habits are not mutually exclusive. TNM stage assumes M0.",
  "Lymph node ratio: metastatic cervical nodes divided by all cervical nodes examined, PMNs included.",
  paste0(abbr, "Wilson score intervals."),
  paste0(abbr, "Nodes per patient are summarised over all 125 patients, 0 where no PMN was identified."),
  paste0(abbr, "Wilson score intervals. Fisher\u2013Freeman\u2013Halton exact test: P = ", fp(p_subsite), "."),
  "Fisher's exact test. Denominators are patients in whom the level was assessed; one patient may have several involved levels.",
  "Mann\u2013Whitney U test for continuous variables; Fisher's exact or Fisher\u2013Freeman\u2013Halton exact test for categorical variables. Bold: P < 0.05. Exploratory, no adjustment for multiple testing.",
  paste0("OR: odds ratio. Binary logistic regression with Wald intervals; the reference category is absence of the characteristic (female for sex, well or moderate for differentiation). ",
         "Adjusted model: lymphovascular invasion and non-PMN metastasis only, because there were 25 events. ", em, ": not in the adjusted model. Bold: P < 0.05.")))

make_ft <- function(t, k) {
  df <- as.data.frame(t$body, stringsAsFactors = FALSE); nc <- ncol(df)
  long <- nrow(df) > 30; pad <- if (long) .5 else 1.5     # Tables 1 and 5: one page each
  names(df) <- paste0("c", seq_len(nc))
  section <- which(apply(t$body[, -1, drop = FALSE], 1, function(r) all(r == "" | seq_along(r) == nc - 1 & nc == 5)) &
                     t$body[, 2] == "")
  ft <- flextable(df) %>% set_header_labels(values = setNames(as.list(t$header), names(df))) %>%
    theme_booktabs() %>% font(fontname = "Times New Roman", part = "all") %>%
    fontsize(size = if (long) 8.5 else 9, part = "all") %>% bold(part = "header") %>%
    height_all(height = if (long) .19 else .23) %>%
    align(j = -1, align = "center", part = "all") %>%
    padding(padding.top = pad, padding.bottom = pad, part = "all")
  if (length(section)) ft <- bold(ft, i = section, j = 1)
  if (k >= 7) for (j in which(t$header == "P value")) {
    sig <- which(suppressWarnings(as.numeric(sub("<", "", t$body[, j]))) < .05)
    if (length(sig)) ft <- bold(ft, i = sig, j = j)
  }
  ft <- add_footer_lines(ft, foot[k]) %>% italic(part = "footer") %>%
    fontsize(size = 8, part = "footer") %>% font(fontname = "Times New Roman", part = "footer")
  first <- c(3.6, 4.4, 3.2, 4.4, 1.9, 1.9, 2.3, 2.3)[k]
  width(ft, j = 1, width = first) %>% width(j = 2:nc, width = (6.5 - first) / (nc - 1)) %>%
    set_table_properties(layout = "fixed") %>% paginate(init = FALSE, hdr_ftr = TRUE)
}
banner <- fp_text(bold = TRUE, font.size = 10, font.family = "Times New Roman", color = "#0072B2")
cap_fp <- fp_text(bold = TRUE, font.size = 11, font.family = "Times New Roman")
txt_fp <- fp_text(font.size = 10, font.family = "Times New Roman")
hdr <- block_list(fpar(ftext("SYNTHETIC PRACTICE DATA \u2013 NOT REAL PATIENTS", banner),
                       fp_p = fp_par(text.align = "center")))
doc <- read_docx() %>%
  body_add_fpar(fpar(ftext("Perimarginal lymph node metastasis in oral squamous cell carcinoma: practice tables", cap_fp))) %>%
  body_add_fpar(fpar(ftext(paste0("Every value below comes from an artificial dataset generated by simulate_data.R. ",
    "No patient was observed. For practising the analysis only."), txt_fp))) %>%
  body_add_par("")
for (k in seq_along(tables)) {
  if (k > 1 && k != 4 && k != 6) doc <- body_add_break(doc)
  doc <- doc %>% body_add_fpar(fpar(ftext(paste0(caps[k], " [SYNTHETIC]"), cap_fp),
                                    fp_p = fp_par(keep_with_next = TRUE, padding.bottom = 4, padding.top = 6))) %>%
    body_add_flextable(make_ft(tables[[k]], k), align = "left") %>% body_add_par("")
}
doc <- body_set_default_section(doc, prop_section(
  page_size = page_size(width = 8.27, height = 11.69), page_margins = page_mar(.8, .8, .85, .85),
  header_default = hdr, footer_default = hdr))
doc <- set_doc_properties(doc, title = "SYNTHETIC DATA: PMN metastasis practice tables")
safe_write(print(doc, target = out_doc), out_doc)
