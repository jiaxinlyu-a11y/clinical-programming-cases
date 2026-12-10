# ------------------------------------------------------------
# Case 6: CDISC pilot study (CDISCPILOT01)
# Program : case6_tlf_ae_check.R
# Purpose : Independently rebuild, in R, the numbers behind
#             Table 14.3.1  Overview of Treatment-Emergent AEs (Safety)
#           and compare them with the numbers read off the SAS output
#           (case6_tlf_ae.sas).
# ------------------------------------------------------------
library(haven)
setwd("C:/Users/Lenovo/Desktop/project/sas/case6-cdisc-adam")

adsl <- read_xpt("data/adsl.xpt")
adae <- read_xpt("data/adae.xpt")
names(adsl) <- toupper(names(adsl))
names(adae) <- toupper(names(adae))

groups_p <- c(Placebo = 0, Low = 54, High = 81)   # TRT01PN / TRT01AN values (same coding)

# ============================================================
# Step 5.5.2: Table 14.3.1 - AE overview (Safety population)
# ============================================================
# bign: safety-population counts, from ADSL, by ACTUAL treatment
bign <- tapply(adsl$SAFFL[adsl$SAFFL == "Y"], adsl$TRT01AN[adsl$SAFFL == "Y"], length)
bign
cat("\n\n==== Table 14.3.1  bign (safety population size) ====\n")
print(bign)

# Only TEAEs in subjects in the safety population count toward the table
teae <- adae[adae$TRTEMFL == "Y" & adae$SAFFL == "Y", ]

n_any <- tapply(teae$USUBJID, teae$TRTAN, function(x) length(unique(x)))
n_any
n_ser <- tapply(teae$USUBJID[teae$AESER == "Y"], teae$TRTAN[teae$AESER == "Y"],
                function(x) length(unique(x)))
n_sev <- tapply(teae$USUBJID[teae$AESEV == "SEVERE"], teae$TRTAN[teae$AESEV == "SEVERE"],
                function(x) length(unique(x)))
n_rel <- tapply(teae$USUBJID[teae$AEREL %in% c("POSSIBLE", "PROBABLE")],
                teae$TRTAN[teae$AEREL %in% c("POSSIBLE", "PROBABLE")],
                function(x) length(unique(x)))

# tapply drops groups with 0 matches, so put every group back with 0 if missing
fill0 <- function(x) { for (g in names(groups_p)) if (is.na(x[as.character(groups_p[g])])) x[as.character(groups_p[g])] <- 0; x }
n_ser <- fill0(n_ser)

cat("\n==== Table 14.3.1  counts, by actual treatment (TRTAN) ====\n")
result <- data.frame(trtan = groups_p,
                      bign  = as.vector(bign[as.character(groups_p)]),
                      n_any = as.vector(n_any[as.character(groups_p)]),
                      n_ser = as.vector(n_ser[as.character(groups_p)]),
                      n_sev = as.vector(n_sev[as.character(groups_p)]),
                      n_rel = as.vector(n_rel[as.character(groups_p)]))
print(result)

# ---- compare against the numbers read off the SAS output ----
# (hard-coded from the SAS Table 14.3.1 screenshot, confirmed 2026-11-14)
expected_ae <- data.frame(
  group = c("Placebo", "Low", "High"),
  bign  = c(86, 96, 72),
  n_any = c(65, 84, 69),
  n_ser = c(0, 2, 1),
  n_sev = c(5, 16, 8),
  n_rel = c(43, 77, 65)
)

cat("\n==== Table 14.3.1  R vs SAS ====\n")
for (i in seq_len(nrow(expected_ae))) {
  got <- result[i, c("bign", "n_any", "n_ser", "n_sev", "n_rel")]
  exp <- expected_ae[i, c("bign", "n_any", "n_ser", "n_sev", "n_rel")]
  ok  <- all(got == exp)
  cat(sprintf("%-8s %s\n", expected_ae$group[i], ifelse(ok, "MATCH", "MISMATCH")))
}
# Expect MATCH on every line.

