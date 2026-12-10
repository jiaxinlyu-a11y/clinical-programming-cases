# ------------------------------------------------------------
# Case 6: CDISC pilot study (CDISCPILOT01)
# Program : case6_adqsadas_check.R
# Purpose : Independently rebuild the ADAS-Cog analysis dataset
#           (ADQSADAS) and Table 14.4.1 numbers in R, compare with
#           the SAS exports, then compare with the public
#           reference dataset published with the pilot study.
# ------------------------------------------------------------
library(haven)
setwd("C:/Users/Lenovo/Desktop/project/sas/case6-cdisc-adam")

# ---- Step 6.9.1: read the inputs ------------------------------
qs   <- read_xpt("data/qs.xpt")
adsl <- read_xpt("data/adsl.xpt")
names(qs)   <- toupper(names(qs))
names(adsl) <- toupper(names(adsl))

# ADAS-Cog total score records only (expect 818 rows, 254 subjects)
act <- qs[trimws(qs$QSTESTCD) == "ACTOT", ]
nrow(act)

# ---- Step 6.9.2: analysis day and analysis visit window --------
# Add the treatment start date of each subject from ADSL
act$USUBJID <- trimws(act$USUBJID)
adsl$USUBJID <- trimws(adsl$USUBJID)
act$TRTSDT  <- adsl$TRTSDT[match(act$USUBJID, adsl$USUBJID)]
act$ADT     <- as.Date(act$QSDTC)
act$ADY     <- as.numeric(act$ADT - act$TRTSDT) + 1
act$AVAL    <- act$QSSTRESN

head(act[, c("USUBJID","ADT","TRTSDT","ADY","AVAL")])

# Windows: <=1 baseline, 2-84 week 8, 85-140 week 16, >=141 week 24
act$AVISITN <- ifelse(act$ADY <= 1, 0,
               ifelse(act$ADY <= 84, 8,
               ifelse(act$ADY <= 140, 16, 24)))
targets     <- c("0" = 1, "8" = 56, "16" = 112, "24" = 168)
act$DIFF    <- abs(act$ADY - targets[as.character(act$AVISITN)])

# ---- Step 6.9.3: one analysis record per subject and window ----
# Closest to the target day wins; on a tie the later date wins
act  <- act[order(act$USUBJID, act$AVISITN, act$DIFF, -as.numeric(act$ADT)), ]
best <- act[!duplicated(act[, c("USUBJID", "AVISITN")]), ]
nrow(best)
# ---- Step 6.9.4: every subject gets all four visits, then LOCF --
grid <- expand.grid(USUBJID = adsl$USUBJID, AVISITN = c(0, 8, 16, 24),
                    stringsAsFactors = FALSE)
grid <- merge(grid, best[, c("USUBJID", "AVISITN", "AVAL", "ADY", "ADT")],
              by = c("USUBJID", "AVISITN"), all.x = TRUE)
grid <- grid[order(grid$USUBJID, grid$AVISITN), ]

nrow(grid)
sum(is.na(grid$AVAL))
# Last observation carried forward inside each subject
locf <- function(x) {
  for (i in seq_along(x)) if (is.na(x[i]) && i > 1) x[i] <- x[i - 1]
  x
}
had_value  <- !is.na(grid$AVAL)
grid$AVAL  <- ave(grid$AVAL, grid$USUBJID, FUN = locf)
grid$ADY   <- ave(grid$ADY,  grid$USUBJID, FUN = locf)
grid$DTYPE <- ifelse(!had_value & !is.na(grid$AVAL), "LOCF", "")

# ---- Step 6.9.5: baseline, change, efficacy flag ---------------
base <- grid$AVAL[grid$AVISITN == 0]
grid$BASE <- base[match(grid$USUBJID, grid$USUBJID[grid$AVISITN == 0])]
grid$CHG  <- ifelse(grid$AVISITN == 0, NA, grid$AVAL - grid$BASE)

# Efficacy flag: a real baseline value and at least one real
# post-baseline value
real_post <- tapply(had_value & grid$AVISITN > 0, grid$USUBJID, sum)
real_base <- tapply(had_value & grid$AVISITN == 0, grid$USUBJID, sum)
eff <- ifelse(real_base[adsl$USUBJID] >= 1 & real_post[adsl$USUBJID] >= 1, "Y", "N")
grid$EFFFL <- eff[grid$USUBJID]
grid$TRTPN <- adsl$TRT01PN[match(grid$USUBJID, adsl$USUBJID)]

cat("Rows:", nrow(grid), "(expect 1016)\n")
table(grid$DTYPE, grid$AVISITN)      # LOCF rows by visit
table(grid$EFFFL[grid$AVISITN == 0]) # expect N 19 / Y 235

# ---- Step 6.9.6: compare with the SAS dataset -----------------
sas <- read_xpt("data/adqsadas.xpt")
names(sas) <- toupper(names(sas))
sas$USUBJID <- trimws(sas$USUBJID)

cat("Rows: SAS", nrow(sas), " R", nrow(grid), "\n")      # expect 1016 1016
cmp <- merge(sas, grid, by = c("USUBJID", "AVISITN"), all = TRUE,
             suffixes = c("_SAS", "_R"))
cat("Rows found on only one side:", sum(!complete.cases(cmp[, c("AVAL_SAS", "AVAL_R")])), "\n")  # expect 0
cat("Rows compared:", nrow(cmp), "\n")                              # expect 1016

# Difference count per variable; NA on both sides counts as equal
same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
for (v in c("AVAL", "ADY", "BASE", "CHG")) {
  cat(sprintf("%-6s differences: %d\n", v,
              sum(!same(cmp[[paste0(v, "_SAS")]], cmp[[paste0(v, "_R")]]))))
}
cat("DTYPE  differences:", sum(trimws(cmp$DTYPE_SAS) != cmp$DTYPE_R), "\n")
cat("EFFFL  differences:", sum(trimws(cmp$EFFFL_SAS) != cmp$EFFFL_R), "\n")

# ---- Step 6.9.7: compare Table 14.4.1 statistics --------------
st <- grid[grid$EFFFL == "Y", ]
stat <- function(x) c(n = sum(!is.na(x)), mean = mean(x, na.rm = TRUE), sd = sd(x, na.rm = TRUE))
r_tab <- do.call(rbind, lapply(split(st, list(st$TRTPN, st$AVISITN)), function(d) {
  a <- stat(d$AVAL); cg <- stat(d$CHG)
  data.frame(TRTPN = d$TRTPN[1], AVISITN = d$AVISITN[1],
             AN = a["n"], AM = a["mean"], ASD = a["sd"],
             CN = cg["n"], CM = cg["mean"], CSD = cg["sd"])
}))
s_tab <- read_xpt("data/adasstat.xpt")
names(s_tab) <- toupper(names(s_tab))
m <- merge(s_tab, r_tab, by = c("TRTPN", "AVISITN"), suffixes = c("_SAS", "_R"))
cat("Statistic rows compared:", nrow(m), "(expect 12)\n")
tol <- 1e-6
# Two numbers are the same if both are missing, or both exist and are close
same_num <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) < tol)
bad <- m[!(same_num(m$AN_SAS,  m$AN_R)  & same_num(m$AM_SAS,  m$AM_R)  & same_num(m$ASD_SAS, m$ASD_R) &
           same_num(m$CN_SAS,  m$CN_R)  & same_num(m$CM_SAS,  m$CM_R)  & same_num(m$CSD_SAS, m$CSD_R)), ]
cat("Rows with different statistics:", nrow(bad), "\n")   # expect 0

# ---- Step 6.9.8: compare with the public reference dataset ----
ref <- read_xpt("data/ref/adqsadas.xpt")
names(ref) <- toupper(names(ref))
ref <- ref[trimws(ref$PARAMCD) == "ACTOT" & trimws(ref$ANL01FL) == "Y", ]
ref$USUBJID <- trimws(ref$USUBJID)
ref$AVISITN <- round(ref$AVISITN)        # stored as 5.4e-79 instead of 0
rc <- merge(grid, ref, by = c("USUBJID", "AVISITN"), suffixes = c("_R", "_REF"))
cat("Rows compared with reference:", nrow(rc), "(expect 1016)\n")
cat("AVAL differences:", sum(rc$AVAL_R != rc$AVAL_REF), "\n")                      # expect 0
cat("LOCF flag differences:", sum(rc$DTYPE_R != trimws(rc$DTYPE_REF)), "\n")      # expect 0
cat("ADY differences:", sum(rc$ADY_R != rc$ADY_REF), "\n")                         # expect 33
cat("EFFFL differences (subjects):",
    sum(rc$EFFFL_R[rc$AVISITN == 0] != trimws(rc$EFFFL_REF[rc$AVISITN == 0])), "\n")    # expect 1
