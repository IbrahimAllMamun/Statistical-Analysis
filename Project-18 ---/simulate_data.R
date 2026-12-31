# =============================================================================
# Project 18 - Perimarginal lymph node (PMN) metastasis in oral squamous cell
#              carcinoma: SYNTHETIC practice dataset
# -----------------------------------------------------------------------------
# !! EVERY ROW THIS SCRIPT WRITES IS ARTIFICIAL. No patient was observed.     !!
# !! The data are reverse-engineered from the summary tables in               !!
# !! doc/Manuscript_Dr.Jannat.docx, whose own title property reads            !!
# !! "SIMULATED DATA: PMN Metastasis Practice Tables". For practising the     !!
# !! analysis only; must not be reported as, or used to support, a real study.!!
#
# Produces
#   Data/SYNTHETIC_pmn_practice_data.xlsx  - README, data and dictionary sheets
#   Data/SYNTHETIC_pmn_practice_data.csv   - the same data as plain text
#
# How it works
#   * Yes/no and grouped variables: the counts per PMN group are fixed at the
#     manuscript's values and dealt out to patients at random, subject to the
#     logical rules below.
#   * Continuous variables: a simulated-annealing search moves one value at a
#     time until the medians, IQRs, Mann-Whitney P and crude odds ratio all
#     round to the manuscript's values.
#
# Rules imposed so that the rows are clinically coherent
#   * Clinical TNM stage (AJCC 8, M0) is derived from cT and cN.
#   * pT agrees with tumour dimension, depth of invasion (DOI), bone and skin
#     invasion: pT1 <=2 cm and DOI <=5; pT2 <=4 cm and DOI <=10; pT3 >2-4 cm
#     with DOI >10, or >4 cm with DOI <=10; pT4 >4 cm with DOI >10, or bone/skin.
#   * Level V is assessed only in modified radical dissections (n = 38); a level
#     can be positive only if it was assessed.
#   * Metastatic non-PMN nodes >= number of involved levels; node totals include
#     PMNs; pN+ = non-PMN metastasis or PMN metastasis.
#
# The solution is NOT unique: a different seed gives a different dataset with the
# same tables. Matching the tables says nothing about the original data.
# Runs in base R + openxlsx. Run from inside the project folder.
# =============================================================================

suppressPackageStartupMessages(library(openxlsx))
set.seed(1818)

n1 <- 25; n0 <- 100; n <- n1 + n0
pmn <- rep(c(1L, 0L), c(n1, n0))          # 1 = PMN metastasis
P <- which(pmn == 1); N <- which(pmn == 0)

# sample() treats a single number as 1:x, so index explicitly
pick <- function(x, k, w = NULL) x[sample.int(length(x), k, prob = w)]
# Flag k members of idx, favouring those with a high latent score
flag <- function(idx, k, score = 0, noise = 1) {
  s <- rep_len(score, n)[idx] + rnorm(length(idx), sd = noise)
  out <- integer(n); out[idx[order(-s)[seq_len(k)]]] <- 1L; out
}
# Deal ordered categories with fixed counts, following a latent score
deal <- function(idx, counts, score = 0, noise = 1) {
  s <- rep_len(score, n)[idx] + rnorm(length(idx), sd = noise)
  out <- integer(n); out[idx[order(s)]] <- rep(seq_along(counts), counts); out
}

# =============================================================================
# 1. T stage, invasion and N stage
# =============================================================================
pT   <- deal(P, c(1, 5, 7, 12)) + deal(N, c(11, 33, 30, 26))
# Bone/skin invasion only in pT4. Overlaps (4 and 9) leave one pT4 per group
# that qualifies on size and depth alone.
bone <- skin <- integer(n)
for (g in list(list(P, 9, 6, 4), list(N, 24, 10, 9))) {
  t4 <- pick(g[[1]][pT[g[[1]]] == 4], g[[2]] + g[[3]] - g[[4]])
  bone[t4[seq_len(g[[2]])]] <- 1L
  skin[t4[(g[[2]] - g[[4]] + 1):length(t4)]] <- 1L
}
cT <- deal(P, c(2, 5, 8, 10), pT, .8) + deal(N, c(15, 37, 26, 22), pT, .8)

# cT x cN cells (N0, N1, N2-3). Margins are forced by the published cT, cN and
# TNM stage counts (stage I = T1N0 = 12, stage II = T2N0 = 26, ...).
cell_P <- rbind(c(1, 1, 0), c(2, 1, 2), c(2, 3, 3), c(5, 4, 1))
cell_N <- rbind(c(11, 2, 2), c(24, 6, 7), c(17, 4, 5), c(13, 7, 2))
cN <- integer(n)
for (t in 1:4) {
  i <- P[cT[P] == t]; cN[i] <- pick(rep(0:2, cell_P[t, ]), length(i))
  i <- N[cT[N] == t]; cN[i] <- pick(rep(0:2, cell_N[t, ]), length(i))
}
stage <- ifelse(cT == 4 | cN >= 2, 4L, ifelse(cT == 3 | cN == 1, 3L, cT))

# =============================================================================
# 2. Nodal involvement and lymphovascular invasion
# =============================================================================
nonpmn <- flag(P[cN[P] > 0], 11) + flag(P[cN[P] == 0], 6) +
          flag(N[cN[N] > 0], 24) + flag(N[cN[N] == 0], 15)
# The adjusted model is reproduced only if 22 patients have both LVI and non-PMN
# metastasis (9 + 13 here).
lvi <- flag(P[nonpmn[P] == 1], 9)  + flag(P[nonpmn[P] == 0], 4) +
       flag(N[nonpmn[N] == 1], 13) + flag(N[nonpmn[N] == 0], 11)

mrnd <- flag(P, 9, cN) + flag(N, 29, cN)
ivA  <- mrnd + flag(P[mrnd[P] == 0], 8) + flag(N[mrnd[N] == 0], 34)
vA   <- mrnd

# Levels involved per patient: fixed number per patient and per level
fill_levels <- function(idx, n_multi, totals) {
  k <- length(idx)
  repeat {
    rows <- rep(1L, k)
    m <- pick(seq_len(k), n_multi); rows[m] <- 2L
    extra <- sum(totals) - sum(rows)
    x <- pick(m, extra); rows[x] <- 3L
    M <- matrix(0L, k, 6); left <- totals
    ok <- TRUE
    # Levels IV and V first: only assessed patients are eligible
    for (r in order(-rows, runif(k))) {
      avail <- left > 0 & c(TRUE, TRUE, TRUE, TRUE, ivA[idx[r]] == 1, vA[idx[r]] == 1)
      if (sum(avail) < rows[r]) { ok <- FALSE; break }
      j <- pick(which(avail), rows[r], left[avail] + .01)
      M[r, j] <- 1L; left[j] <- left[j] - 1L
    }
    if (ok && all(left == 0)) return(M)
  }
}
lev <- matrix(0L, n, 6, dimnames = list(NULL, c("IA", "IB", "II", "III", "IV", "V")))
iP <- P[nonpmn[P] == 1]; iN <- N[nonpmn[N] == 1]
lev[iP, ] <- fill_levels(iP, 12, c(6, 9, 9, 6, 1, 0))
lev[iN, ] <- fill_levels(iN, 26, c(12, 23, 20, 17, 4, 1))
nlev <- rowSums(lev)

# =============================================================================
# 3. Perimarginal nodes
# =============================================================================
pmn_met <- integer(n); pmn_met[P] <- pick(rep(1:3, c(21, 3, 1)), n1)   # 30 nodes
pmn_id  <- pmn + flag(N, 75)                                          # 100 patients
yield   <- rep(1:6, c(28, 24, 28, 13, 5, 2))                          # 249 nodes
repeat { pmn_n <- integer(n); pmn_n[pmn_id == 1] <- pick(yield, 100)
         if (all(pmn_n >= pmn_met)) break }
deposit <- rep(NA_real_, n)
deposit[P] <- pick(c(3, 4, 5, 5, 6, 6, 7, 7, 8, 8, 8, 9, 9, 9, 10, 10, 10, 11, 11,
                     12, 13, 14, 15, 16, 18), n1)

# Extranodal extension: 18 in non-PMN nodes, 6 in PMNs, 20 patients in all, so
# 4 of the PMN-positive patients have both.
ene_non <- flag(iP, 7) + flag(iN, 11)
ene_pmn <- flag(iP[ene_non[iP] == 1], 4) + flag(P[nonpmn[P] == 0], 2, deposit, 3)

# =============================================================================
# 4. Continuous variables: search for values that reproduce the statistics
# =============================================================================
q3 <- function(x) {                        # = quantile(type = 7): median, Q1, Q3
  s <- sort.int(x); h <- (length(x) - 1) * c(.5, .25, .75) + 1; f <- floor(h)
  s[f] + (h - f) * (s[pmin(f + 1, length(x))] - s[f])
}
mwu <- function(x) {                       # = wilcox.test(exact = FALSE)
  r <- rank(x); W <- sum(r[P]) - n1 * (n1 + 1) / 2
  z <- W - n1 * n0 / 2; tt <- tabulate(match(x, unique(x)))
  s <- sqrt(n1 * n0 / 12 * ((n + 1) - sum(tt^3 - tt) / (n * (n - 1))))
  2 * pnorm(-abs((z - sign(z) * .5) / s))
}
wald <- function(x) {                      # = glm(binomial), Wald CI
  X <- cbind(1, x); b <- c(0, 0)
  for (i in 1:12) {
    p <- 1 / (1 + exp(-drop(X %*% b)))
    H <- crossprod(X, X * (p * (1 - p)))
    d <- solve(H, crossprod(X, pmn - p)); b <- b + drop(d)
    if (max(abs(d)) < 1e-9) break
  }
  se <- sqrt(solve(H)[2, 2]); z <- qnorm(.975)
  c(exp(b[2] + c(0, -z, z) * se), 2 * pnorm(-abs(b[2] / se)))
}
# Distance outside the rounding interval, in units of the last printed digit
off <- function(x, target, digits) sum(pmax(0, abs(x - target) * 10^digits - .49))

# loss(y, limit) may stop early and return any value above `limit`: the move would
# be rejected whatever the rest of the loss is, so the slow parts are skipped.
anneal <- function(x, lo, hi, step, loss, label, iter = 12000, t0 = 2, rounds = 10) {
  cur <- loss(x, Inf); tried <- 0
  for (r in seq_len(rounds)) for (i in seq_len(iter)) {   # reheat if a round stalls
    if (cur == 0) { message(label, ": solved after ", tried, " steps"); return(x) }
    tried <- tried + 1
    y <- x; j <- sample.int(length(x), sample.int(2, 1))
    y[j] <- pmin(hi[j], pmax(lo[j], y[j] + step * sample(c(-4:-1, 1:4), length(j), TRUE)))
    y <- round(y, 6)
    limit <- cur - (t0 * (1 - i / iter)^2 + 1e-6) * log(runif(1))
    new <- loss(y, limit)
    if (new <= limit) { x <- y; cur <- new }
  }
  stop("No solution found for ", label, " (loss ", round(cur, 2), ")")
}
# Loss shared by age, dimension and DOI: quantiles first, then test and model
stat_loss <- function(all, pos, neg, p, or, step, scale = 1, extra = function(x) 0) {
  w3 <- .2 / step                          # one step off target costs the same everywhere
  function(x, limit) {
    L <- extra(x) + w3 * (off(q3(x), all, 1) + off(q3(x[P]), pos, 1) +
                          off(q3(x[N]), neg, 1))
    if (L > limit) return(L)
    L <- L + .1 * off(mwu(x), p, 3)
    if (L > limit) return(L)
    w <- wald(x / scale)
    L + off(w[1:3], or[1:3], 2) + .1 * off(w[4], or[4], 3)
  }
}

# --- Age (whole years) with the published age bands --------------------------
bands <- function(x) tabulate(findInterval(x, c(0, 41, 51, 61)), 4)
age <- anneal(round(pmin(80, pmax(24, rnorm(n, 50, 12)))), rep(24, n), rep(82, n), 1,
              stat_loss(c(50, 41, 58), c(49, 38, 59), c(50, 42, 57), .934,
                        c(1.07, .74, 1.54, .729), 1, scale = 10,
                        extra = function(x) sum(abs(bands(x) - c(28, 38, 38, 21)))), "Age")

# --- Tumour dimension (cm) and DOI (mm), bounded by pT -----------------------
inv <- bone + skin > 0
b3  <- integer(n); b3[pick(N[pT[N] == 3], 4)] <- 1L      # pT3 by size, not depth
grp <- ifelse(pT == 3 & b3 == 1, 5, ifelse(pT == 4 & inv, 6, pT))
#            pT1 pT2 pT3deep pT4size pT3large pT4invasive
dim_lo <- c(0.8, 2.1, 2.1, 4.1, 4.1, 2.5)[grp]; dim_hi <- c(2, 4, 4, 7.5, 6, 7.5)[grp]
doi_lo <- c(2, 3, 11, 11, 4, 6)[grp];           doi_hi <- c(5, 10, 26, 28, 10, 28)[grp]
start  <- function(lo, hi, d) round(lo + (hi - lo) * rbeta(n, 2, 3), d)
dimn <- anneal(start(dim_lo, dim_hi, 1), dim_lo, dim_hi, .1,
               stat_loss(c(3.4, 2.9, 4.2), c(3.9, 3.1, 4.6), c(3.3, 2.9, 4.0), .041,
                         c(1.62, 1.07, 2.46, .024), .1), "Tumour dimension")
doi  <- anneal(start(doi_lo, doi_hi, 0), doi_lo, doi_hi, 1,
               stat_loss(c(11, 7, 15), c(12, 11, 16), c(11, 6, 14), .028,
                         c(1.10, 1.01, 1.19, .033), 1), "Depth of invasion")

# --- Metastatic node counts --------------------------------------------------
k <- which(nonpmn == 1)
expand <- function(v) { x <- integer(n); x[k] <- v; x }
nn <- anneal(nlev[k] + rpois(length(k), 1), nlev[k], ifelse(nlev[k] == 1, 2, 12), 1,
             function(v, limit) { x <- expand(v)
               3 * (off(q3(x), c(0, 0, 2), 1) + off(q3(x[P]), c(1, 0, 2), 1) +
                    off(q3(x[N]), c(0, 0, 2), 1) + off(q3(x + pmn_met), c(1, 0, 3), 1)) +
                 .1 * off(mwu(x), .039, 3) }, "Metastatic non-PMN nodes")
nn <- expand(nn); met <- nn + pmn_met

# --- Total nodes retrieved (more in modified radical dissections) ------------
tot_lo <- pmax(ifelse(mrnd == 1, 18, 10), met + pmn_n - pmn_met + 4)
tot_hi <- ifelse(mrnd == 1, 58, 42)
tot <- anneal(pmin(tot_hi, pmax(tot_lo, round(rnorm(n, ifelse(mrnd == 1, 33, 26), 7)))),
              tot_lo, tot_hi, 1, function(x, limit) 3 * off(q3(x), c(29, 22, 33), 1) +
                off(q3(met / x), c(.03, 0, .09), 2), "Total nodes")

# =============================================================================
# 5. Remaining characteristics (counts fixed per PMN group)
# =============================================================================
female <- flag(P, 15) + flag(N, 57)
smoke  <- flag(P, 10, -2 * female) + flag(N, 36, -2 * female)
chew   <- rnorm(n)                                    # shared chewing tendency
smokeless <- flag(P, 18, chew) + flag(N, 63, chew)
betel     <- flag(P, 19, chew) + flag(N, 69, chew)
pni  <- flag(P, 11, doi / 5) + flag(N, 28, doi / 5)
diff <- deal(P, c(5, 14, 6), lvi) + deal(N, c(36, 51, 13), lvi)

# Subsite: 1 buccal 2 GB sulcus 3 lower alv. 4 upper alv. 5 tongue 6 FOM 7 RMT/other
# Bone/skin invasion is never given to tongue or floor-of-mouth tumours; bone
# invasion favours the alveolus and sulcus, skin-only invasion the cheek.
subsite <- integer(n)
for (g in list(list(P, c(10, 5, 4, 1, 3, 1, 1)), list(N, c(32, 17, 13, 5, 19, 6, 8)))) {
  left <- g[[2]]
  for (i in c(g[[1]][bone[g[[1]]] == 1], g[[1]][bone[g[[1]]] == 0 & skin[g[[1]]] == 1])) {
    w <- left * (if (bone[i] == 1) c(.4, 1, 2, 2, 0, 0, 1) else c(3, 1, 0, 0, 0, 0, .3))
    s <- sample.int(7, 1, prob = w); subsite[i] <- s; left[s] <- left[s] - 1
  }
  rest <- g[[1]][subsite[g[[1]]] == 0]
  subsite[rest] <- pick(rep(1:7, left), length(rest))
}
# cN3 (5 patients) goes to cN2-3 patients with extranodal extension first
ene_any <- pmax(ene_non, ene_pmn)
i23 <- which(cN == 2); cN[i23[order(-ene_any[i23], runif(length(i23)))[1:5]]] <- 3L

# =============================================================================
# 6. Assemble, shuffle and write
# =============================================================================
yn <- function(x) ifelse(x == 1, "Yes", "No")
d <- data.frame(
  data_source = "SYNTHETIC - not a real patient",
  age_years = age, sex = ifelse(female == 1, "Female", "Male"),
  tobacco_smoking = yn(smoke), smokeless_tobacco = yn(smokeless), betel_quid = yn(betel),
  tumour_subsite = c("Buccal mucosa", "Gingivobuccal sulcus", "Lower alveolus",
                     "Upper alveolus", "Oral tongue", "Floor of mouth",
                     "Retromolar trigone and other")[subsite],
  clinical_T = paste0("cT", cT), clinical_N = paste0("cN", cN),
  clinical_TNM_stage = c("I", "II", "III", "IV")[stage],
  neck_dissection = ifelse(mrnd == 1, "Modified radical", "Selective"),
  tumour_dimension_cm = dimn, depth_of_invasion_mm = doi,
  differentiation = c("Well", "Moderate", "Poor")[diff],
  pathological_T = paste0("pT", pT),
  lymphovascular_invasion = yn(lvi), perineural_invasion = yn(pni),
  bone_invasion = yn(bone), skin_involvement = yn(skin),
  pmn_retrieved_n = pmn_n, pmn_metastatic_n = pmn_met,
  pmn_largest_deposit_mm = deposit,
  pmn_extranodal_extension = ifelse(pmn == 1, yn(ene_pmn), NA),
  level_IA = yn(lev[, 1]), level_IB_excl_pmn = yn(lev[, 2]), level_II = yn(lev[, 3]),
  level_III = yn(lev[, 4]),
  level_IV = ifelse(ivA == 1, yn(lev[, 5]), "Not assessed"),
  level_V  = ifelse(vA == 1, yn(lev[, 6]), "Not assessed"),
  nonpmn_metastatic_nodes_n = nn,
  nonpmn_extranodal_extension = ifelse(nonpmn == 1, yn(ene_non), NA),
  total_nodes_retrieved_n = tot, stringsAsFactors = FALSE)
d <- d[sample.int(n), ]
d <- cbind(synthetic_id = sprintf("SIM-%03d", seq_len(n)), d); rownames(d) <- NULL

dict <- data.frame(variable = names(d), description = c(
  "Artificial row identifier", "Constant flag: every row is synthetic", "Age, years",
  "Sex", "Tobacco smoking", "Smokeless tobacco consumption", "Betel quid chewing",
  "Primary tumour subsite", "Clinical T stage", "Clinical N stage",
  "Clinical TNM stage, AJCC 8, M0 (derived from cT and cN)", "Type of neck dissection",
  "Maximum tumour dimension, cm", "Depth of invasion, mm", "Histological differentiation",
  "Pathological T stage", "Lymphovascular invasion", "Perineural invasion",
  "Bone invasion", "Skin involvement",
  "Perimarginal nodes (PMN) retrieved; 0 = none identified", "Metastatic PMNs",
  "Largest PMN metastatic deposit, mm (blank if no PMN metastasis)",
  "Extranodal extension in a PMN (blank if no PMN metastasis)",
  "Metastasis in level IA", "Metastasis in level IB, excluding PMNs",
  "Metastasis in level II", "Metastasis in level III",
  "Metastasis in level IV, or Not assessed", "Metastasis in level V, or Not assessed",
  "Metastatic cervical nodes other than PMNs",
  "Extranodal extension in a non-PMN node (blank if no non-PMN metastasis)",
  "Cervical nodes retrieved, including PMNs"))
readme <- data.frame(README = c(
  "SYNTHETIC DATA - NOT REAL PATIENTS.",
  "All 125 rows were generated by simulate_data.R. No person was observed or measured.",
  "The values were searched for so that they reproduce the simulated practice tables in doc/Manuscript_Dr.Jannat.docx.",
  "Use: practising and testing the statistical analysis.",
  "Do not use as evidence, as source data for a publication or thesis, or in a meta-analysis.",
  "Many other datasets would give the same tables; this is one of them."))

wb <- createWorkbook()
for (s in c("README", "Data_SYNTHETIC", "Dictionary")) addWorksheet(wb, s)
bold <- createStyle(textDecoration = "bold")
writeData(wb, "README", readme, headerStyle = bold)
writeData(wb, "Data_SYNTHETIC", d, headerStyle = bold)
writeData(wb, "Dictionary", dict, headerStyle = bold)
setColWidths(wb, "README", 1, 110); setColWidths(wb, "Dictionary", 1:2, c(32, 70))
setColWidths(wb, "Data_SYNTHETIC", seq_along(d), "auto")
freezePane(wb, "Data_SYNTHETIC", firstActiveRow = 2, firstActiveCol = 2)
saveWorkbook(wb, "Data/SYNTHETIC_pmn_practice_data.xlsx", overwrite = TRUE)
write.csv(d, "Data/SYNTHETIC_pmn_practice_data.csv", row.names = FALSE, na = "")
message("Wrote ", nrow(d), " synthetic rows x ", ncol(d), " columns")
