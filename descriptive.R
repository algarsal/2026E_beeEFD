# =====================================================================
# Author : Naima Kaloun
# Goal : Does EFB get worse over time?  
# Paper: Gregoris et al. (2026)
# Input: data/clean/efb.rds   (made by Manshi)
# =====================================================================

# ---- 0. Packages--------------------------------------------------------
# Call packages  
library(tidyr)     # to reshape the table (long -> wide)
library(ggplot2)   # graphs

# ---- 1. Read Manshi's clean data ---------------------------------------------
efb <- readRDS("data/clean/efb.rds")
readRDS("data/clean/efb.rds")
readRDS("data/clean/varroa.rds")
# Quick checks: 
dim(efb)                 # Nb of observations and variables
names(efb)               #Names of variables
table(efb$Time.point)       # TP1, TP2, TP3
table(efb$Site.ID)          # colonies 

# ---- 2. Reshape: ONE ROW PER COLONY -------------------------------------
# Manshi's table is in "long" format: each colony appears 3 times (TP1, TP2, TP3).
# McNemar needs each colony's three results SIDE BY SIDE

efb$Time.point <- as.character(efb$Time.point)     # make sure it is text

wide <- pivot_wider(
  efb[, c("Site.ID", "Colony", "Time.point", "EFB.incidence")],
  id_cols     = c("Site.ID", "Colony"),   # one row per colony
  names_from  = "Time.point",             # new column names come from here
  values_from = "EFB.incidence"           # the values that fill the columns
)
dim(wide)    # expected: 219 rows, 5 columns (Site.ID, Colony, TP1, TP2, TP3)
head(wide)

# The 6 yards (groups) in the paper
yards <- c("nonBB AB-1", "BB AB-1", "BC-1", "BC-2", "BC-3", "AB-2")

# =====================================================================
# PART 1 - Descriptive: % of sick colonies per yard and time point
# I need to count how many colonies were assessed and how many had EFB symptoms,
#and turn that into a percentage.
# =====================================================================
# EFB is coded 0/1, so the MEAN of a column = proportion of sick colonies.
prev <- data.frame()
for (y in yards) {
  d <- wide[wide$Site.ID == y, ]               # this yard only
  for (tp in c("TP1", "TP2", "TP3")) {
    x <- d[[tp]]
    x <- x[!is.na(x)]                          # drop colonies not assessed
    prev <- rbind(prev, data.frame(
      Yard = y, TimePoint = tp,
      N = length(x),                           # colonies assessed
      Sick = sum(x),                           # colonies with symptoms
      Prevalence = 100 * mean(x)               # percent sick
    ))
  }
}
prev$Yard <- factor(prev$Yard, levels = yards)
print(prev)

#I should make a bar chart with one panel per yard, like Figure 2 of the paper.
ggplot(prev, aes(x = TimePoint, y = Prevalence)) +
  geom_col(fill = "navy") +
  facet_wrap(~ Yard, nrow = 1) +
  labs(x = "Time point", y = "EFB prevalence (% symptomatic colonies)",
       title = "EFB prevalence over time, per yard") +
  theme_bw()
ggsave("Fig_B1_prevalence.png", width = 10, height = 4, dpi = 300)

#==============================================================================
#Part2: McNemar test to answer: did more colonies get sick between visits?
#==============================================================================
# McNemar looks only at colonies that CHANGED (got sick, or healthy)
# With 2 categories, McNemar-Bowker = ordinary McNemar.
# To compare EFB detections over time
mcnemar_p <- function(x, y) {
  ok  <- !is.na(x) & !is.na(y)                 # colonies seen at BOTH visits
  # levels = 0:1 forces a 2x2 table even if nobody was sick (avoids errors)
  tab <- table(factor(x[ok], levels = 0:1),
               factor(y[ok], levels = 0:1))
  if (tab[1, 2] + tab[2, 1] == 0) return(NA)   # nothing changed -> NA (normal)
  mcnemar.test(tab)$p.value
}

results <- data.frame()
for (y in yards) {
  d <- wide[wide$Site.ID == y, ]
  p <- c(mcnemar_p(d$TP1, d$TP2),
         mcnemar_p(d$TP2, d$TP3),
         mcnemar_p(d$TP1, d$TP3))
  # BONFERRONI: 3 tests per yard -> multiply each p by 3
  p_adj <- p.adjust(p, method = "bonferroni", n = 3)
  results <- rbind(results, data.frame(
    Yard = y,
    Comparison = c("TP1 vs TP2", "TP2 vs TP3", "TP1 vs TP3"),
    p_raw = round(p, 4),
    p_bonferroni = round(p_adj, 4),
    Significant = !is.na(p_adj) & p_adj < 0.05
  ))
}
print(results)
# Expected: significant in nonBB AB-1, BB AB-1, BC-2, AB-2 (4 of 6 yards)


# =====================================================================
# PART 3 - Fisher's exact test at TP3: do yards differ?
# =====================================================================
# 3a) AB-1: blueberry vs non-blueberry
a <- wide[wide$Site.ID %in% c("BB AB-1", "nonBB AB-1") & !is.na(wide$TP3), ]
tab_ab1 <- table(a$Site.ID, a$TP3)
print(tab_ab1)
fisher.test(tab_ab1)            # paper: p = 0.040 (49% vs 25%)

# 3b) The 4 other yards together
four <- c("BC-1", "BC-2", "BC-3", "AB-2")
b <- wide[wide$Site.ID %in% four & !is.na(wide$TP3), ]
b$Site.ID <- factor(b$Site.ID, levels = four)
tab4 <- table(b$Site.ID, b$TP3)
print(tab4)
fisher.test(tab4)               # p-value = 0.003846

# 3c) Which pairs differ? 6 pairs -> Bonferroni x 6
pairs <- combn(four, 2)
pw <- data.frame()
for (i in 1:ncol(pairs)) {
  pw <- rbind(pw, data.frame(
    Yard1 = pairs[1, i], Yard2 = pairs[2, i],
    p_raw = fisher.test(tab4[pairs[, i], ])$p.value))
}
pw$p_bonferroni <- p.adjust(pw$p_raw, method = "bonferroni")
print(pw)


# =====================================================================
# PART 4 - EXTRA: chi-square test
# =====================================================================
# Reliable only if every EXPECTED count is >= 5.
chisq.test(tab4)                # TP3: p about 0.004, same as Fisher
chisq.test(tab4)$expected       # smallest about 8.7 -> fine

tp1 <- wide[wide$Site.ID %in% four & !is.na(wide$TP1), ]
tab_tp1 <- table(factor(tp1$Site.ID, levels = four), tp1$TP1)
print(tab_tp1)
chisq.test(tab_tp1)             # WARNING here: expected counts too small
chisq.test(tab_tp1)$expected    # smallest about 2 (< 5)
fisher.test(tab_tp1)            # Fisher still works


