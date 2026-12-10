# ------------------------------------------------------------
# Case 6: CDISC pilot study (CDISCPILOT01)
# Program : case6_tlf_ae_soc_check.R
# Purpose : Independently rebuild the subject counts behind
#             Table 14.3.2  TEAEs by System Organ Class and Preferred Term
#           and compare them with the counts exported from SAS
#           (data/ae_soc.xpt). No numbers are typed by hand.
# ------------------------------------------------------------
library(haven)
setwd("C:/Users/Lenovo/Desktop/project/sas/case6-cdisc-adam")

adae <- read_xpt("data/adae.xpt")
names(adae) <- toupper(names(adae))

# Keep treatment-emergent AEs of the safety population
teae <- adae[adae$TRTEMFL == "Y" & adae$SAFFL == "Y", ]
teae$AEBODSYS <- trimws(teae$AEBODSYS)
teae$AEDECOD  <- trimws(teae$AEDECOD)
nrow(teae)   # expect 1126 events

# ---- Step 5.7.1: build the counts in R ------------------------
arms <- c(n0 = 0, n54 = 54, n81 = 81)   # TRTAN codes, one column per arm

# Number of DISTINCT subjects per arm in a set of AE rows
count_subj <- function(d) {
  sapply(arms, function(a) length(unique(d$USUBJID[d$TRTAN == a])))
}

rows <- list()
# lvl 0: any TEAE
rows[[1]] <- data.frame(lvl = 0, soc = "Subjects with any TEAE", pt = "", t(count_subj(teae)))
for (s in sort(unique(teae$AEBODSYS))) {
  d_soc <- teae[teae$AEBODSYS == s, ]
  # lvl 1: one row per system organ class
  rows[[length(rows) + 1]] <- data.frame(lvl = 1, soc = s, pt = "", t(count_subj(d_soc)))
  for (p in sort(unique(d_soc$AEDECOD))) {
    d_pt <- d_soc[d_soc$AEDECOD == p, ]
    # lvl 2: one row per preferred term inside the class
    rows[[length(rows) + 1]] <- data.frame(lvl = 2, soc = s, pt = p, t(count_subj(d_pt)))
  }
}
r_cnt <- do.call(rbind, rows)
names(r_cnt) <- toupper(names(r_cnt))

table(r_cnt$LVL)   # expect 0: 1, 1: 23, 2: 230

# ---- Step 5.7.2: read the SAS counts and compare --------------
sas <- read_xpt("data/ae_soc.xpt")
names(sas) <- toupper(names(sas))
sas$SOC <- trimws(sas$SOC)
sas$PT  <- trimws(sas$PT)    # SAS pads text with spaces; blank PT becomes ""

cat("Rows: SAS", nrow(sas), " R", nrow(r_cnt), "\n")   # expect 254 254

# all = TRUE keeps rows that exist on only one side (they get NA)
cmp <- merge(sas[, c("LVL", "SOC", "PT", "N0", "N54", "N81")], r_cnt,
             by = c("LVL", "SOC", "PT"), all = TRUE, suffixes = c("_SAS", "_R"))

only_one_side <- cmp[!complete.cases(cmp), ]
cat("Rows found on only one side:", nrow(only_one_side), "\n")   # expect 0

both <- cmp[complete.cases(cmp), ]
bad  <- both[both$N0_SAS  != both$N0_R |
             both$N54_SAS != both$N54_R |
             both$N81_SAS != both$N81_R, ]
cat("Rows compared:", nrow(both), "\n")                          # expect 254
cat("Rows with different counts:", nrow(bad), "\n")               # expect 0
if (nrow(bad) > 0) print(bad)
