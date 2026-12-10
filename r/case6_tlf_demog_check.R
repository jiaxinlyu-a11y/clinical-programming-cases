# ------------------------------------------------------------
# Case 6: CDISC pilot study (CDISCPILOT01)
# Program : case6_tlf_demog_check.R
# Purpose : Independently rebuild, in R, the numbers behind
#             Table 14.2.1  Summary of Demographic Characteristics (ITT)
#           and compare them with the numbers read off the SAS output
#           (case6_tlf_demog.sas).
# ------------------------------------------------------------
library(haven)
setwd("C:/Users/Lenovo/Desktop/project/sas/case6-cdisc-adam")

adsl <- read_xpt("data/adsl.xpt")
names(adsl) <- toupper(names(adsl))

groups_p <- c(Placebo = 0, Low = 54, High = 81)   # TRT01PN / TRT01AN values (same coding)

# ============================================================
# Step 5.5.1: Table 14.2.1 - Demographics (ITT population)
# ============================================================
itt <- adsl[adsl$ITTFL == "Y", ]

age_stats <- function(d) {
  c(n      = sum(!is.na(d$AGE)),
    mean   = round(mean(d$AGE, na.rm = TRUE), 1),
    sd     = round(sd(d$AGE, na.rm = TRUE), 2),
    median = round(median(d$AGE, na.rm = TRUE), 1),
    min    = min(d$AGE, na.rm = TRUE),
    max    = max(d$AGE, na.rm = TRUE))
}

count_pct <- function(d, var, levels_order = NULL) {
  x <- d[[var]]
  if (!is.null(levels_order)) x <- factor(x, levels = levels_order)
  t <- table(x)
  data.frame(level = names(t), n = as.vector(t),
             pct = round(100 * as.vector(t) / nrow(d), 1))
}

cat("==== Table 14.2.1  Age (years), by planned treatment ====\n")
age_got <- list()
for (g in names(groups_p)) {
  d <- itt[itt$TRT01PN == groups_p[g], ]
  age_got[[g]] <- age_stats(d)
  cat("\n--", g, "--\n"); print(age_got[[g]])
}

cat("\n==== Table 14.2.1  Age Group, by planned treatment ====\n")
for (g in names(groups_p)) {
  d <- itt[itt$TRT01PN == groups_p[g], ]
  cat("\n--", g, "--\n")
  print(count_pct(d, "AGEGR1", c("<65", "65-80", ">80")))
}

cat("\n==== Table 14.2.1  Sex, by planned treatment ====\n")
for (g in names(groups_p)) {
  d <- itt[itt$TRT01PN == groups_p[g], ]
  cat("\n--", g, "--\n")
  print(count_pct(d, "SEX", c("F", "M")))
}

cat("\n==== Table 14.2.1  Race, by planned treatment ====\n")
for (g in names(groups_p)) {
  d <- itt[itt$TRT01PN == groups_p[g], ]
  cat("\n--", g, "--\n")
  print(count_pct(d, "RACE"))
}

# ---- compare against the numbers read off the SAS output ----
# (hard-coded from the SAS Table 14.2.1 screenshot, confirmed 2026-11-14)
expected_age <- list(
  Placebo = c(n = 86, mean = 75.2, sd = 8.59, median = 76.0, min = 52, max = 89),
  Low     = c(n = 84, mean = 75.7, sd = 8.29, median = 77.5, min = 51, max = 88),
  High    = c(n = 84, mean = 74.4, sd = 7.89, median = 76.0, min = 56, max = 88)
)
expected_agegrp <- list(Placebo = c(14, 42, 30), Low = c(8, 47, 29), High = c(11, 55, 18))
expected_sex    <- list(Placebo = c(F = 53, M = 33), Low = c(F = 50, M = 34), High = c(F = 40, M = 44))
expected_race   <- list(Placebo = c(AI_AN = 0, Black = 8, White = 78),
                         Low     = c(AI_AN = 0, Black = 6, White = 78),
                         High    = c(AI_AN = 1, Black = 9, White = 74))

cat("\n\n==== Table 14.2.1  R vs SAS ====\n")
for (g in names(groups_p)) {
  d <- itt[itt$TRT01PN == groups_p[g], ]

  ok_age <- all(abs(age_got[[g]] - expected_age[[g]]) < 0.05)

  agegrp_got <- as.vector(table(factor(d$AGEGR1, levels = c("<65", "65-80", ">80"))))
  ok_agegrp  <- all(agegrp_got == expected_agegrp[[g]])

  sex_got <- as.vector(table(factor(d$SEX, levels = c("F", "M"))))
  ok_sex  <- all(sex_got == expected_sex[[g]])

  race_got <- as.vector(table(factor(d$RACE,
                levels = c("AMERICAN INDIAN OR ALASKA NATIVE", "BLACK OR AFRICAN AMERICAN", "WHITE"))))
  ok_race  <- all(race_got == expected_race[[g]])

  cat(sprintf("%-8s age:%s  age_group:%s  sex:%s  race:%s\n", g,
              ifelse(ok_age, "MATCH", "MISMATCH"),
              ifelse(ok_agegrp, "MATCH", "MISMATCH"),
              ifelse(ok_sex, "MATCH", "MISMATCH"),
              ifelse(ok_race, "MATCH", "MISMATCH")))
}
# Expect MATCH on every line.

