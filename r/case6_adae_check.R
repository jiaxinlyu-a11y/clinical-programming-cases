# ------------------------------------------------------------
# Case 6: CDISC pilot study (CDISCPILOT01)
# Program : case6_adae_check.R
# Purpose : Independent R build of ADAE, then compare with SAS ADAE
# ------------------------------------------------------------
library(haven)
setwd("C:/Users/Lenovo/Desktop/project/sas/case6-cdisc-adam")

# Step 4.5.1: read data -------------------------------------
ae       <- read_xpt("data/ae.xpt")     # SDTM AE
adsl     <- read_xpt("data/adsl.xpt")   # ADSL from SAS
adae_sas <- read_xpt("data/adae.xpt")   # SAS ADAE, used only in the final compare

# Use upper-case column names everywhere so both sides match
names(adsl)     <- toupper(names(adsl))
names(adae_sas) <- toupper(names(adae_sas))

dim(ae)        # expect 1191 35
dim(adsl)      # expect 254 24
dim(adae_sas)  # expect 1191 46

# Step 4.5.2: add treatment info from ADSL ------------------
adsl_keep <- adsl[, c("USUBJID", "TRT01A", "TRT01AN", "TRTSDT", "TRTEDT", "SAFFL")]
names(adsl_keep)[names(adsl_keep) == "TRT01A"]  <- "TRTA"
names(adsl_keep)[names(adsl_keep) == "TRT01AN"] <- "TRTAN"

adae <- merge(ae, adsl_keep, by = "USUBJID", all.x = TRUE)  # keep every AE row
nrow(adae)        # expect 1191
table(adae$TRTA)  # expect Placebo 301, High 436, Low 454

# Step 4.5.3: analysis dates with partial-date imputation ---
n <- nchar(adae$AESTDTC)
full_date <- ifelse(n == 7, paste0(adae$AESTDTC, "-01"),
                    ifelse(n == 4, paste0(adae$AESTDTC, "-01-01"),
                           adae$AESTDTC))
adae$ASTDT  <- as.Date(full_date, format = "%Y-%m-%d")
adae$ASTDTF <- ifelse(n == 7, "D", ifelse(n == 4, "M", ""))  # "" = not imputed, same as SAS blank
adae$AENDT  <- as.Date(adae$AEENDTC, format = "%Y-%m-%d")    # blank end date -> NA

# Relative day vs first dose: first dose date = day 1, there is no day 0
rel_day <- function(d, ref) {
  diff <- as.numeric(d - ref)                    # plain day count
  ifelse(is.na(diff), NA, ifelse(diff >= 0, diff + 1, diff))
}
adae$ASTDY <- rel_day(adae$ASTDT, adae$TRTSDT)
adae$AENDY <- rel_day(adae$AENDT, adae$TRTSDT)
sum(!is.na(adae$ASTDY)); sum(adae$ASTDY < 0, na.rm = TRUE)  # expect 1191, 65
sum(!is.na(adae$AENDY)); sum(adae$AENDY < 0, na.rm = TRUE)  # expect 718, 4

table(adae$ASTDTF)   # expect "" 1165, D 15, M 11
sum(is.na(adae$ASTDT))  # expect 0

# Step 4.5.4: treatment-emergent flag -----------------------
adae$TRTEMFL <- ifelse(!is.na(adae$ASTDT) & !is.na(adae$TRTSDT) &
                         adae$ASTDT >= adae$TRTSDT, "Y", "")
table(adae$TRTA, adae$TRTEMFL)  # expect Y: Placebo 281, High 418, Low 427
addmargins(table(adae$TRTA, adae$TRTEMFL), 2)  # 2 = add a Sum column on the right
# Step 4.5.5: compare with SAS ADAE -------------------------
# Sort both the same way: one row per subject per AE sequence number
adae     <- adae[order(adae$USUBJID, adae$AESEQ), ]
adae_sas <- adae_sas[order(adae_sas$USUBJID, adae_sas$AESEQ), ]

for (v in names(adae_sas)) {
  a <- as.vector(adae[[v]])       # drop labels and date class, compare raw values
  b <- as.vector(adae_sas[[v]])
  if (is.character(a)) { a <- trimws(a); b <- trimws(b) }
  same <- (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
  # Only text columns need trimming. SAS xpt files pad character
  # values with trailing spaces ("Placebo  " vs "Placebo"), which
  # would count as false mismatches. Numeric and date columns are
  # skipped, because trimws() would turn them into text.
  cat(v, ":", sum(!same), "mismatches\n")
}
# Expect 0 mismatches for all 46 variables
