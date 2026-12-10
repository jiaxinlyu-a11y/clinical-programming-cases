# ------------------------------------------------------------
# Case 6: CDISC pilot study (CDISCPILOT01)
# Program : case6_adsl_check.R
# Purpose : Independent R build of ADSL from SDTM, then compare
#           with the SAS ADSL (double programming QC)
# ------------------------------------------------------------

library(haven)

# Work inside the case 6 folder
setwd("C:/Users/Lenovo/Desktop/project/sas/case6-cdisc-adam")

# Read the transport file into a data frame
dm <- read_xpt("data/dm.xpt")

# Rows and columns (expect 306 25)
dim(dm)

# First 3 rows of a few key columns
head(dm[, c("USUBJID", "AGE", "SEX", "ARM", "ACTARM", "RFSTDTC")], 3)

# Step 3.2: build ADSL in R from SDTM DM -------------------

# Keep randomized subjects only
adsl_r <- dm[dm$ARM != "Screen Failure", ]

# Treatment variables: dose codes set from the ARM text
dose <- c("Placebo" = 0, "Xanomeline Low Dose" = 54, "Xanomeline High Dose" = 81)
adsl_r$TRT01P  <- adsl_r$ARM
adsl_r$TRT01PN <- unname(dose[adsl_r$ARM])
adsl_r$TRT01A  <- adsl_r$ACTARM
adsl_r$TRT01AN <- unname(dose[adsl_r$ACTARM])

# First and last dose dates from EX: earliest start, latest non-missing end
ex <- read_xpt("data/ex.xpt")
ex$EXSTDT <- as.numeric(as.Date(ex$EXSTDTC, format = "%Y-%m-%d"))   # blank text becomes NA
ex$EXENDT <- as.numeric(as.Date(ex$EXENDTC, format = "%Y-%m-%d"))
safe_min <- function(x) if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
safe_max <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
ex_start <- tapply(ex$EXSTDT, trimws(ex$USUBJID), safe_min)
ex_end   <- tapply(ex$EXENDT, trimws(ex$USUBJID), safe_max)

# Look the dates up by subject ID, then turn the numbers back into dates
adsl_r$TRTSDT <- as.Date(as.vector(ex_start[trimws(adsl_r$USUBJID)]), origin = "1970-01-01")
adsl_r$TRTEDT <- as.Date(as.vector(ex_end[trimws(adsl_r$USUBJID)]),   origin = "1970-01-01")
adsl_r$TRTDURD <- as.numeric(adsl_r$TRTEDT - adsl_r$TRTSDT) + 1

# Cross-check against the DM reference dates (expect 0, 0, 0, 0)
dm_start <- as.Date(adsl_r$RFXSTDTC, format = "%Y-%m-%d")
dm_end   <- as.Date(adsl_r$RFXENDTC, format = "%Y-%m-%d")
sum(dm_start != adsl_r$TRTSDT, na.rm = TRUE)
sum(dm_end   != adsl_r$TRTEDT, na.rm = TRUE)
sum(is.na(dm_start) != is.na(adsl_r$TRTSDT))
sum(is.na(dm_end)   != is.na(adsl_r$TRTEDT))

# Population flags
adsl_r$SAFFL <- ifelse(!is.na(adsl_r$TRTSDT), "Y", "N")
adsl_r$ITTFL <- ifelse(!is.na(adsl_r$TRT01P) & adsl_r$TRT01P != "", "Y", "N")

# Age groups
adsl_r$AGEGR1N <- ifelse(adsl_r$AGE < 65, 1, ifelse(adsl_r$AGE <= 80, 2, 3))
adsl_r$AGEGR1  <- c("<65", "65-80", ">80")[adsl_r$AGEGR1N]

# Completion status from DS (one disposition record per subject)
ds <- read_xpt("data/ds.xpt")
ds_disp <- ds[ds$DSCAT == "DISPOSITION EVENT", c("USUBJID", "DSDECOD")]
adsl_r <- merge(adsl_r, ds_disp, by = "USUBJID", all.x = TRUE)   # like "if inadsl" in SAS
adsl_r$EOSSTT  <- ifelse(adsl_r$DSDECOD == "COMPLETED", "COMPLETED", "DISCONTINUED")
# SAS leaves DCSREAS blank ("") for completers, so use "" here too, not NA
adsl_r$DCSREAS <- ifelse(adsl_r$DSDECOD == "COMPLETED", "", adsl_r$DSDECOD)
adsl_r$DSDECOD <- NULL
table(adsl_r$EOSSTT)    # expect COMPLETED 110, DISCONTINUED 144

# Quick checks
nrow(adsl_r)
table(adsl_r$TRT01PN, adsl_r$TRT01AN)
table(adsl_r$AGEGR1N, adsl_r$TRT01PN)
summary(adsl_r$TRTDURD)

# Step 3.3: compare R ADSL with SAS ADSL -------------------

# Read the SAS result (downloaded into data/)
adsl_sas <- read_xpt("data/adsl.xpt")
names(adsl_sas) <- toupper(names(adsl_sas))   # make column names upper case

# Same people in both? Sort both by subject ID
nrow(adsl_sas); nrow(adsl_r)
adsl_sas <- adsl_sas[order(adsl_sas$USUBJID), ]
adsl_r   <- adsl_r[order(adsl_r$USUBJID), ]
all(adsl_sas$USUBJID == adsl_r$USUBJID)

# Compare every variable in the SAS ADSL value by value
vars <- names(adsl_sas)
for (v in vars) {
  a <- adsl_sas[[v]]
  b <- adsl_r[[v]]
  # A column missing in R is NULL (length 0), which would silently give 0 mismatches
  if (is.null(b)) {
    cat(sprintf("%-8s MISSING in R\n", v))
    next
  }
  if (is.character(a)) { a <- trimws(a); b <- trimws(b) }   # ignore trailing blanks
  same <- (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
  cat(sprintf("%-8s mismatches: %d\n", v, sum(!same)))
}