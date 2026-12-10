# ------------------------------------------------------------
# Case 6: CDISC pilot study (CDISCPILOT01)
# Program : case6_efficacy_ancova_check.R
# Purpose : Independent R check of the SAS ANCOVA
#           (case6_efficacy_ancova.sas): ADAS-Cog (11) change
#           from baseline at Week 24, efficacy population.
# Model   : CHG = treatment + site group + baseline
# Inputs  : data/adqsadas.xpt, data/adsl.xpt (from SAS)
# ------------------------------------------------------------
library(haven)
# install.packages("emmeans")   # run once if the next line fails
library(emmeans)
setwd("C:/Users/Lenovo/Desktop/project/sas/case6-cdisc-adam")

# ---- Step 7.5.1: analysis dataset (same as SAS Step 7.1) -----
adq  <- read_xpt("data/adqsadas.xpt")
adsl <- read_xpt("data/adsl.xpt")
names(adq)  <- toupper(names(adq))
names(adsl) <- toupper(names(adsl))
adq$USUBJID  <- trimws(adq$USUBJID)
adsl$USUBJID <- trimws(adsl$USUBJID)

# Efficacy population, Week 24 row only, change not missing
ana <- adq[adq$EFFFL == "Y" & adq$AVISITN == 24 & !is.na(adq$CHG), ]
ana$SITEID <- trimws(adsl$SITEID[match(ana$USUBJID, adsl$USUBJID)])
table(ana$TRTPN)                      # expect 79 / 82 / 74 (235)

# ---- Step 7.5.2: pooled site group (same as SAS Step 7.2) ----
# Look at the subjects per site first (17 sites; the 7 smallest
# have 1 to 8 subjects each)
table(ana$SITEID)

small <- c("702", "706", "707", "711", "714", "715", "717")
ana$SITEGR1 <- ifelse(ana$SITEID %in% small, "900", ana$SITEID)
table(ana$SITEGR1)                    # expect 11 groups, "900" = 29

# Treatment and site group are categories, so make them factors
ana$TRTP    <- factor(ana$TRTPN)
ana$SITEGR1 <- factor(ana$SITEGR1)

# ---- Step 7.5.3: ANCOVA (same as SAS Step 7.3) ---------------
fit <- lm(CHG ~ TRTP + SITEGR1 + BASE, data = ana)

# Type III style test of each term (each one tested last).
# Expect p: TRTP 0.4752, SITEGR1 0.0296, BASE 0.5152
drop1(fit, test = "F")

# Adjusted group means (LS means). Expect 2.48 / 1.91 / 1.46
em <- emmeans(fit, ~ TRTP)
em

# Pairwise differences, no multiplicity adjustment.
# R shows later group minus earlier group (SAS shows the reverse).
# Expect p: 54 vs 0 = 0.4838, 81 vs 0 = 0.2252, 81 vs 54 = 0.5902
summary(pairs(em, reverse = TRUE), infer = TRUE, adjust = "none")

# ---- Step 7.5.4: dose-response test (same as SAS Step 7.4) ---
# Dose as a number (0, 54, 81 mg), not as a category
ana$DOSE <- as.numeric(as.character(ana$TRTP))
fit2 <- lm(CHG ~ DOSE + SITEGR1 + BASE, data = ana)
drop1(fit2, test = "F")               # expect DOSE p = 0.2255

# ---- Step 7.5.5: compare with the SAS numbers -----------------
# SAS values typed in from the SAS output (4 decimals)
sas_p <- c(trt = 0.4752, site = 0.0296, base = 0.5152,
           p01 = 0.4838, p02 = 0.2252, p12 = 0.5902, dose = 0.2255)
d1 <- drop1(fit, test = "F")
pr <- pairs(em, reverse = TRUE, adjust = "none")
r_p <- c(trt  = d1["TRTP",    "Pr(>F)"],
         site = d1["SITEGR1", "Pr(>F)"],
         base = d1["BASE",    "Pr(>F)"],
         p01  = summary(pr)$p.value[1],
         p02  = summary(pr)$p.value[2],
         p12  = summary(pr)$p.value[3],
         dose = drop1(fit2, test = "F")["DOSE", "Pr(>F)"])
names(r_p) <- names(sas_p)
# Largest gap after rounding to 4 decimals; expect 0
cat("Max difference in p-values:", max(abs(round(r_p, 4) - sas_p)), "\n")
