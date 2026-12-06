
#to load the data in my R 
bees <- readRDS("C:/Users/Admin/Desktop/PlantHealth/UPV/Data Acquisition/2026E_beeEFD/data/clean/efb.rds")

# Q1: Did fewer patty-fed colonies get sick?     
#-> Fisher's exact test (EFB.incidence) #EFB.incidende: Yes/No 

#Q2:  Were the sick ones less sick when given the patty?
#-> Welch two-sample t-test (EFB.score) #EFB.score:higher means skicker and only measured at TP3 

install.packages("dplyr")
install.packages("plyr")
library(plyr)
library(dplyr)
library(tibble)
library(ggplot2)   # plots
#----------------------------------------------------------------------
#Q1: Did fewer patty-fed colonies get sick?  
bees <- readRDS("C:/Users/Admin/Desktop/PlantHealth/UPV/Data Acquisition/2026E_beeEFD/data/clean/efb.rds")
str(bees) #to understand the structure of the data 

# Keep only TP3 rows where the PP group and EFB incidence are known
# (do this once here, so each yard below only needs the yard name)
tp3 <- bees %>% #take bees, keep only the rows that pass all three checks (Tp3, has PP and EFB incidence), and save the result as tp3.
  filter(Time.point == "TP3", 
         !is.na(PP),
         !is.na(EFB.incidence))
nrow(tp3)   # to check the number of rows (should be 186 colonies) 

#I will conduct the Fisher t-test for 6 yards individually
# table(): rows = PP (N, Y), columns = EFB.incidence (0 = healthy, 1 = sick) #table() counts how many colonies fall into each combination of two columns.
# prop.table(..., margin = 1): % sick in each PP group #turns the counts into proportions. margin = 1 means each row adds up to 1 (100%)

#---- Aggassiz yards (nonBB & BB) at TP3 ----
## Yard 1: nonBB AB-1
WF <- filter(tp3, Site.ID == "nonBB AB-1")
tab.WF <- table(PP = WF$PP, Sick = WF$EFB.incidence)
tab.WF
prop.table(tab.WF, margin = 1) #this is used becuase the groups aren't the same size, so comparing counts can mislead me 
fisher.test(tab.WF)

#Comment for the result: At nonBB AB-1, EFB incidence at TP3 was 20.0% in patty-fed colonies and 31.6% in control colonies. The difference was not significant (Fisher's exact test, p = 0.48)

## Yard 2: BB AB-1
BB <- filter(tp3, Site.ID == "BB AB-1")
tab.BB <- table(PP = BB$PP, Sick = BB$EFB.incidence)
tab.BB
prop.table(tab.BB, margin = 1)
fisher.test(tab.BB)

#Comment for the result: At BB AB-1, EFB incidence at TP3 was 61.1% in patty-fed colonies and 38.1% in control colonies. The difference was not significant (Fisher's exact test, p = 0.20).



#---- Other yards at TP3 ----
## Yard 3: BC-1
BC1 <- filter(tp3, Site.ID == "BC-1")
tab.BC1 <- table(PP = BC1$PP, Sick = BC1$EFB.incidence)
tab.BC1
prop.table(tab.BC1, margin = 1)
fisher.test(tab.BC1)
#Comment for the result: At BC-1, EFB incidence at TP3 was 15.4% in patty-fed colonies and 7.7% in control colonies. The difference was not significant (Fisher's exact test, p = 1)

## Yard 4: BC-2
BC2 <- filter(tp3, Site.ID == "BC-2")
tab.BC2 <- table(PP = BC2$PP, Sick = BC2$EFB.incidence)
tab.BC2
prop.table(tab.BC2, margin = 1)
fisher.test(tab.BC2)
#Comment for the result: At BC-2, EFB incidence at TP3 was 15.4% in patty-fed colonies and 7.7% in control colonies. The difference was not significant (Fisher's exact test, p = 1)

## Yard 5: BC-3
BC3 <- filter(tp3, Site.ID == "BC-3")
tab.BC3 <- table(PP = BC3$PP, Sick = BC3$EFB.incidence)
tab.BC3
prop.table(tab.BC3, margin = 1)
fisher.test(tab.BC3)
#Comment for the result: At BC-3, EFB incidence at TP3 was 41.7% in patty-fed colonies and 14.3% in control colonies. The difference was not significant (Fisher's exact test, p = 0.19)

## Yard 6: AB-2
AB2 <- filter(tp3, Site.ID == "AB-2")
tab.AB2 <- table(PP = AB2$PP, Sick = AB2$EFB.incidence)
tab.AB2
prop.table(tab.AB2, margin = 1)
fisher.test(tab.AB2)
#Comment for the result: At AB-2, EFB incidence at TP3 was 35.7% in patty-fed colonies and 35.7% in control colonies. The difference was not significant (Fisher's exact test, p = 1)

#Conclusion: MegaBee patties did not reduce the number of colonies that got EFB. No yard showed a significant difference at TP3. 

#------------------------------------------------------------------------
# Q2: Were the sick ones less sick? (EFB.score, only measured at TP3)
sick <- filter(tp3, EFB.incidence == 1, !is.na(EFB.score)) #take the tp3 data and keeps only the colonies that were sick and have a severity score

sick %>% #this line is used to have an overall summary of the data 
  group_by(PP) %>%
  summarise(n = n(), mean = mean(EFB.score), sd = sd(EFB.score))

#t-test for all yards together (1 test)

t.test(EFB.score ~ PP, data = sick) #default, welch t-test 

#Conclusion: Sick colonies with patties had a slightly higher average EFB score (0.76) than sick colonies without patties (0.60). The difference is not significant (p-value = 0.2002), so the patties did not make sick colonies less sick.

## Q2 per yard: were the sick ones less sick? (Student t-test)
WF.inten <- filter(WF, EFB.incidence == 1)
t.test(EFB.score ~ PP, data = WF.inten, var.equal = TRUE)
#Comment: nonBB AB-1 yard: among its sick colonies, the ones with patties had a higher average EFB score (0.47) than those without (0.24), but the difference is not significant.

BB.inten <- filter(BB, EFB.incidence == 1)
t.test(EFB.score ~ PP, data = BB.inten, var.equal = TRUE)
#Comment: BB AB-1 yard (blueberry):  the sick colonies with patties had a lower average EFB score (0.74) than those without (0.98). It's the only yard where patties lean towards less severe disease, but the difference is not significant (p-value = 0.1231).

# BC-1: too few sick colonies (1 vs 2), no test needed 

BC2.inten <- filter(BC2, EFB.incidence == 1)
t.test(EFB.score ~ PP, data = BC2.inten, var.equal = TRUE)
#Comment: the difference is not significant (p-value = 0.4715).

BC3.inten <- filter(BC3, EFB.incidence == 1)
t.test(EFB.score ~ PP, data = BC3.inten, var.equal = TRUE)
#Comment: the difference is not significant (p-value = 0.252).

AB2.inten <- filter(AB2, EFB.incidence == 1)
t.test(EFB.score ~ PP, data = AB2.inten, var.equal = TRUE)
#Comment: the difference is not significant (p-value = 0.6805).

#Conclusion: with the Student t test and test individually (as in the article), the difference is not significant , so the patties did not make sick colonies less sick.

#----------------------------------------------------------------------
# PLOTS

# PLOTS
# Order of yards on the x-axis (names must match the data exactly)
site.order <- c("nonBB AB-1", "BB AB-1", "BC-1", "BC-2", "BC-3", "AB-2")
cols <- c("N" = "#A7C7E7", "Y" = "#F7A8C4")   # light yellow = no patty, orange = patty

## Plot 1: grouped bar chart - % of colonies sick, per yard and PP group (for Q1)
inc_plot <- tp3 %>%
  group_by(Site.ID, PP) %>%
  summarise(EFB.percent = 100 * mean(EFB.incidence), .groups = "drop") %>%
  mutate(Site.ID = factor(Site.ID, levels = site.order))

ggplot(inc_plot, aes(x = Site.ID, y = EFB.percent, fill = PP)) +
  geom_col(position = position_dodge(), color = "black") +
  scale_fill_manual(values = cols) +
  labs(x = "Yard", y = "EFB incidence (%)") +
  theme_classic(base_size = 8)

## Plot 2: grouped bar chart + error bars - mean EFB score of sick colonies (for Q2)
score_plot <- sick %>%
  group_by(Site.ID, PP) %>%
  summarise(Average.score = mean(EFB.score),
            sd = sd(EFB.score),
            N  = n(), .groups = "drop") %>%
  mutate(Site.ID = factor(Site.ID, levels = site.order))

ggplot(score_plot, aes(x = Site.ID, y = Average.score, fill = PP)) +
  geom_col(position = position_dodge(), color = "black") +
  geom_errorbar(aes(ymin = Average.score, ymax = Average.score + sd),
                width = 0.2, position = position_dodge(width = 0.9)) +
  scale_fill_manual(values = cols) +
  labs(x = "Yard", y = "EFB intensity") +
  theme_classic(base_size = 8)

## Plot 3: scatter + logistic curve - does eating more patty lower the chance of EFB?
# Only patty colonies have consumption data (Consumption.Total, measured at TP3)
con <- tp3 %>%
  filter(PP == "Y", !is.na(Consumption.Total)) %>%
  mutate(Site.ID = factor(Site.ID, levels = site.order))

ggplot(con, aes(x = Consumption.Total, y = EFB.incidence, color = Site.ID)) +
  geom_point(size = 1, alpha = 0.5) +
  geom_smooth(method = "glm", method.args = list(family = "binomial"),
              se = FALSE, linewidth = 1) +
  scale_color_brewer(palette = "Dark2") +
  labs(x = "Total patty consumed (%)", y = "EFB incidence (1 = symptomatic)",
       color = "Yard") +
  theme_classic(base_size = 9)

## Plot 4: scatter + straight line - do sick colonies that ate more patty have lower scores?
con.sick <- filter(con, EFB.incidence == 1)

ggplot(con.sick, aes(x = Consumption.Total, y = EFB.score, color = Site.ID)) +
  geom_point(size = 1, alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  scale_color_brewer(palette = "Dark2") +
  labs(x = "Total patty consumed (%)", y = "EFB intensity (average frame score)",
       color = "Yard") +
  theme_classic(base_size = 9)

  







