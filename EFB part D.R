#PARTD
#HARI VALENTINO

install.packages(c("lme4", "lmerTest", "ggplot2", "DHARMa", "readxl"))
library(lme4)        # glmer() and lmer(): models with random effects
library(lmerTest)    # adds p-values to lmer() (load AFTER lme4)
library(ggplot2)     # plots
library(DHARMa)      # residual checks
library(readxl)      # to read the raw Excel 

dir.create("results", showWarnings = FALSE)   # folder for outputs
set.seed(123)                                 # DHARMa uses simulations: same seed = same result


#LOAD THE CLEAN DATA

efb <- readRDS("data/clean/efb.rds")   # the file cleaned by Mansi
dim(efb)                               # 657 rows = 219 colonies x 3 time points
str(efb)

# Column used in part D:
#   EFB.incidence    field symptoms (0 = no, 1 = yes)
#   EFB.score        field severity (average frame score), measured at TP3 only
#   EFB.ratio.ddPCR  M. plutonius / bee actin (lab result, relative amount)
#   Site.ID          yard (6 yards); Colony = colony; Time.point = TP1, TP2, TP3

# NEW VARIABLES
# 1) detection: 1 if the lab found bacteria (ratio > 0), 0 if not. NA stays NA.
efb$ddPCR.detect <- ifelse(efb$EFB.ratio.ddPCR > 0, 1, 0)

# 2) log10 of the ratio. log10(0) is -Inf, so only colonies with bacteria get a value.
efb$log10.ratio <- ifelse(efb$EFB.ratio.ddPCR > 0, log10(efb$EFB.ratio.ddPCR), NA)

# 3) readable labels for the plots
efb$Symptoms <- factor(efb$EFB.incidence, levels = c(0, 1),
                       labels = c("Asymptomatic", "Symptomatic"))

summary(efb$EFB.ratio.ddPCR)            
sum(efb$EFB.ratio.ddPCR == 0, na.rm = TRUE)   


#SYMPTOMS, DETECTION OF THE BACTERIA

d1 <- efb[!is.na(efb$EFB.incidence) & !is.na(efb$ddPCR.detect), ]
nrow(d1)

# Table of counts and row percentages
tab1 <- table(Symptoms = d1$Symptoms, ddPCR.found = d1$ddPCR.detect)
tab1
round(100 * prop.table(tab1, margin = 1), 1)   # % of each row (each symptom group)

# Percentage of colonies with bacteria, by symptoms and time point
agg1 <- aggregate(ddPCR.detect ~ Symptoms + Time.point, data = d1,
                  FUN = function(x) 100 * mean(x))
agg1

fig1 <- ggplot(agg1, aes(x = Time.point, y = ddPCR.detect, fill = Symptoms)) +
  geom_col(position = "dodge", colour = "black") +
  scale_fill_manual(values = c("#fff7bc", "#fe9929")) +
  labs(x = "Time point", y = "Colonies with M. plutonius detected (%)") +
  theme_bw()
fig1
ggsave("results/D1_detection_by_symptoms.png", fig1, width = 5, height = 3.5, dpi = 100)

# MODEL: logistic regression with random effects (binomial response 0/1)
# (1 | Site.ID/Colony) = each yard has its own baseline, and each colony inside the yard too, because the same colony is measured 3 times.
fit1 <- glmer(ddPCR.detect ~ EFB.incidence + (1 | Site.ID/Colony),
              family = binomial, data = d1)
summary(fit1)

# Odds ratio: how many times higher are the odds of finding bacteria in a symptomatic colony than in an asymptomatic one?
exp(fixef(fit1))
exp(confint(fit1, parm = "EFB.incidence", method = "Wald"))

# Check: same model, also correcting for time point
fit1b <- glmer(ddPCR.detect ~ EFB.incidence + Time.point + (1 | Site.ID/Colony),
               family = binomial, data = d1)
summary(fit1b)

# MODEL: logistic regression with random effects (binomial response 0/1)
# (1 | Site.ID/Colony) = each yard has its own baseline, and each colony inside the yard too, because the same colony is measured 3 times.
fit1 <- glmer(ddPCR.detect ~ EFB.incidence + (1 | Site.ID/Colony),
              family = binomial, data = d1)
summary(fit1)

# Odds ratio: how many times higher are the odds of finding bacteria in a symptomatic colony than in an asymptomatic one?
exp(fixef(fit1))
exp(confint(fit1, parm = "EFB.incidence", method = "Wald"))

# Check: same model, also correcting for time point
fit1b <- glmer(ddPCR.detect ~ EFB.incidence + Time.point + (1 | Site.ID/Colony),
               family = binomial, data = d1)
summary(fit1b)

# EFB.score exists at TP3 only. Use colonies at TP3 with bacteria detected
# (we need a log10 value, and log10 of zero does not exist).
tp3 <- efb[efb$Time.point == "TP3" & !is.na(efb$EFB.score) & !is.na(efb$log10.ratio), ]
nrow(tp3)
table(tp3$Symptoms)      # how many asymptomatic (score 0) and symptomatic

fig2 <- ggplot(tp3, aes(x = EFB.score, y = log10.ratio)) +
  geom_point(size = 1.5, alpha = 0.6) +
  geom_smooth(method = "lm") +
  labs(x = "EFB field severity (average frame score)",
       y = "log10 (M. plutonius ddPCR ratio)") +
  theme_bw()
fig2
ggsave("results/D2_severity_vs_bacteria.png", fig2, width = 4, height = 3.5, dpi = 100)

# MODEL: linear mixed model. At TP3 each colony appears once, so only the yard
# needs a random effect.
fit2 <- lmer(log10.ratio ~ EFB.score + (1 | Site.ID), data = tp3)
summary(fit2)

# Robust check without model assumptions: rank correlation
cor.test(tp3$EFB.score, tp3$log10.ratio, method = "spearman", exact = FALSE)

# Check: only colonies with symptoms (removes the group with score = 0)
tp3.sick <- tp3[tp3$EFB.score > 0, ]
nrow(tp3.sick)
fit2b <- lmer(log10.ratio ~ EFB.score + (1 | Site.ID), data = tp3.sick)
summary(fit2b)

# Extra: does the amount of bacteria at TP2 predict the severity at TP3?
tp2 <- efb[efb$Time.point == "TP2" & !is.na(efb$log10.ratio),
           c("Colony", "Site.ID", "log10.ratio")]
names(tp2)[3] <- "log10.ratio.TP2"
tp3.score <- efb[efb$Time.point == "TP3" & !is.na(efb$EFB.score),
                 c("Colony", "EFB.score")]
tp2tp3 <- merge(tp2, tp3.score, by = "Colony")   # join by colony
nrow(tp2tp3)
fit2c <- lmer(EFB.score ~ log10.ratio.TP2 + (1 | Site.ID), data = tp2tp3)
summary(fit2c)


#D3.

# Idea: DHARMa simulates new data from the fitted model and compares the real residuals with the simulated ones. If the model is right, the "scaled residuals" are uniform between 0 and 1.

#   Uniformity p < 0.05 -> the residuals do not follow the model
#   Dispersion  p < 0.05 -> more or less variation than the model expects
#   Outliers    p < 0.05 -> more extreme observations than expected
# For 0/1 data the dispersion test is not informative (the variance is fixed).

check <- function(fit, name) {
  res <- simulateResiduals(fittedModel = fit, n = 250, plot = FALSE)
  data.frame(Model        = name,
             Uniformity_p = testUniformity(res, plot = FALSE)$p.value,
             Dispersion_p = testDispersion(res, plot = FALSE)$p.value,
             Outliers_p   = testOutliers(res, plot = FALSE)$p.value)
}

#Models of B (EFB over time, blueberry yards only)
BB <- efb[efb$Forage == "BB" & !is.na(efb$EFB.incidence), ]
BB$Time.num <- as.numeric(BB$Time.point)          # TP1, TP2, TP3 -> 1, 2, 3
fitB <- glmer(EFB.incidence ~ Time.num + (1 | Site.ID/Colony),
              family = binomial, data = BB)

# --- Models of C (protein patties) ---
tp3.all <- efb[efb$Time.point == "TP3" & !is.na(efb$PP) & !is.na(efb$EFB.incidence), ]
fitC1 <- glmer(EFB.incidence ~ PP + (1 | Site.ID), family = binomial, data = tp3.all)

tp3.pos <- tp3.all[tp3.all$EFB.score > 0, ]       # severity: only symptomatic colonies
fitC2 <- lmer(EFB.score ~ PP + (1 | Site.ID), data = tp3.pos)

# Patty consumption (sheet "PP data TP3": only colonies that received patties)
con <- read_excel("data/raw/Supplementary_Data_1.xlsx", sheet = "PP data TP3",
                  na = c("", "NA", "Not measured"))
con <- con[!is.na(con$Colony), ]
con$EFB.incidence <- ifelse(con$EFB.incidence == "Y", 1, 0)   # Y/N -> 1/0
con$Site.ID <- factor(con$Site.ID)
fitC3 <- glm(EFB.incidence ~ Site.ID * Total.PP.consumed, family = binomial, data = con)

con.sick <- con[con$EFB.incidence == 1, ]
fitC4 <- lm(EFB.intensity ~ Site.ID * Total.PP.consumed, data = con.sick)

# Run the checks on all models 
reliability <- rbind(
  check(fit1,  "D1 detection ~ symptoms"),
  check(fit1b, "D1 detection ~ symptoms + time"),
  check(fit2,  "D2 log10 ratio ~ severity"),
  check(fit2b, "D2 symptomatic only"),
  check(fit2c, "D2 TP2 bacteria -> TP3 severity"),
  check(fitB,  "B  EFB ~ time (BB yards)"),
  check(fitC1, "C  EFB ~ patty"),
  check(fitC2, "C  severity ~ patty"),
  check(fitC3, "C  EFB ~ yard x consumption"),
  check(fitC4, "C  severity ~ yard x consumption"))

reliability$Result <- ifelse(reliability$Uniformity_p < 0.05 |
                               reliability$Dispersion_p < 0.05 |
                               reliability$Outliers_p   < 0.05,
                             "check", "OK")
reliability[ , 2:4] <- round(reliability[ , 2:4], 3)
reliability
write.csv(reliability, "results/D3_reliability_DHARMa.csv", row.names = FALSE)

# Diagnostic plots of my own models (QQ plot and residuals vs predictions)
png("results/D3_dharma_fit1.png", width = 1000, height = 500, res = 100)
plot(simulateResiduals(fit1, n = 250))
dev.off()

png("results/D3_dharma_fit2.png", width = 1000, height = 500, res = 100)
plot(simulateResiduals(fit2, n = 250))
dev.off()
