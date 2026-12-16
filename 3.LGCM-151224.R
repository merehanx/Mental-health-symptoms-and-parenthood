# -------------------------------------------------------------------------------
# Mental health problems and early parenthood
# Script 3 = Create LGCM factor scores for externalising and internalising using Laavan 
# Data file: /Users/meredith/Desktop/Early parenthood project/3. Data analysis/Datasets/Earlyparenthood-cleaned.csv, missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: SDQ and MFQ from the age of 4 to 21
# We will make two sets of LGCM: 1) using variables from ages 4 to 21 2) using variables from ages 4 to 16 
# Script by: Meredith Han
# ----------------------------------------------------------------------------------------------------------------------

setwd("/Users/meredith/Desktop/Early parenthood project/3. Data analysis/")

# Clear environment
rm(list = ls())

# Load packages
library(OpenMx)
library(mvtnorm)
library(psych)
library(foreign)
library(tidyverse)
library(dplyr)
library(lavaan)
library(openxlsx)
library(ggplot2)
library(corrplot)
library(Hmisc)

# 1. Read csv data into R -----------------------------------------------------
data <- read.csv("Datasets/Earlyparenthood-cleaned.csv")

# ============================================================================
# Standardisation, correlations, renaming, and residualising remain unchanged
# ============================================================================
# --- Define variable order (parent first, then teacher, then self; conduct then emotional) ---
columns_to_scale <- c(
  # ---- Conduct: Parent ----
  "Y4SDQpconduct1", "Y7SDQpconduct1", "Y9SDQpconduct1", "Y12SDQpconduct1",
  "Y16SDQpconduct1", "Y21SDQpconduct1",
  
  # ---- Conduct: Teacher ----
  "Y7SDQtconduct1", "Y9SDQtconduct1", "Y12SDQtconduct1",
  
  # ---- Conduct: Self ----
  "Y9SDQcconduct1", "Y12SDQcconduct1", "Y16SDQcconduct1", "Y21SDQcconduct1","Y26SDQcconduct1",
  
  # ---- Emotional: Parent ----
  "Y4SDQpemo1", "Y7SDQpemo1", "Y9SDQpemo1", "Y12SDQpemo1",
  "Y21SDQpemo1",
  
  # ---- Emotional: Teacher ----
  "Y7SDQtemo1", "Y9SDQtemo1", "Y12SDQtemo1",
  
  # ---- Emotional: Self ----
  "Y9SDQcemo1", "Y12SDQcemo1", "Y16SDQcemo1","Y21SDQcemo1","Y26SDQcemo1",
  
  # ---- Maternal depression ----
  "EPDSTotal"
)


# --- Standardize the variables ---
data[columns_to_scale] <- scale(data[columns_to_scale])

# --- Subset for correlations ---
datacorr <- data[, columns_to_scale]

# --- Compute correlations ---
cor_results <- rcorr(as.matrix(datacorr), type = "pearson")
Correlate <- cor_results$r

# --- Readable variable names in same order ---
# --- Readable variable names with TEDS ages ---
new_names <- c(
  # ---- Conduct: Parent ----
  "TEDS 4 Conduct (parent)", "TEDS 7 Conduct (parent)", "TEDS 9 Conduct (parent)", 
  "TEDS 12 Conduct (parent)", "TEDS 16 Conduct (parent)", "TEDS 21 Conduct (parent)",
  
  # ---- Conduct: Teacher ----
  "TEDS 7 Conduct (teacher)", "TEDS 9 Conduct (teacher)", "TEDS 12 Conduct (teacher)",
  
  # ---- Conduct: Self ----
  "TEDS 9 Conduct (self)", "TEDS 12 Conduct (self)", "TEDS 16 Conduct (self)", 
  "TEDS 21 Conduct (self)", "TEDS 26 Conduct (self)",
  
  # ---- Emotional: Parent ----
  "TEDS 4 Emotional (parent)", "TEDS 7 Emotional (parent)", "TEDS 9 Emotional (parent)", 
  "TEDS 12 Emotional (parent)", "TEDS 21 Emotional (parent)",
  
  # ---- Emotional: Teacher ----
  "TEDS 7 Emotional (teacher)", "TEDS 9 Emotional (teacher)", "TEDS 12 Emotional (teacher)",
  
  # ---- Emotional: Self ----
  "TEDS 9 Emotional (self)", "TEDS 12 Emotional (self)", "TEDS 16 Emotional (self)", 
  "TEDS 21 Emotional (self)", "TEDS 26 Emotional (self)",
  
  # ---- EPDS ----
  "CoTEDS EPDS total"
)

# --- Apply names ---
colnames(Correlate) <- new_names
rownames(Correlate) <- new_names

# --- Convert to data frame ---
C_df <- as.data.frame(Correlate)

# --- Keep only lower triangle ---
C_df[upper.tri(C_df)] <- NA

# --- Round for clarity ---
C_df <- round(C_df, 2)

# --- Save to Excel ---
write.xlsx(C_df, file = '/Users/meredith/Desktop/Early parenthood project/4. Results/Descriptives /SDQCorrelations.xlsx', rowNames = TRUE)



# Find and rename the age variables corresponding to the reporters and variable
# At age 9 - parent and child booklets were returned together 

data_scaled <-rename(data, age4 = dtwbage1, age7parent=gpbage, age7teacher = gtqage1 , age9parentself = icpage,
                     age9teacher = itage1, age12self =lcqage1, age12teacher=ltqage1, age12parent= lpqage, 
                     age16parent=ppbhage, age16self= pcbhage1, age21self= u1cage1, age21parent=u1page, age26self=zmhage1 )


#Regress out age and sex from each variable before using them in LGCM
#Because within wave sex and age variation may influence the dependent variable 
# The new outcome would be a variable that has controlled for age and sex of the child

#Y4 
data_scaled$Y4SDQpconduct1 <- residuals(lm(Y4SDQpconduct1 ~ sex1 + age4, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y4SDQpemo1 <- residuals(lm(Y4SDQpemo1 ~ sex1 + age4, data = data_scaled, na.action = "na.exclude"))

#Y7
data_scaled$Y7SDQpconduct1 <- residuals(lm(Y7SDQpconduct1 ~ sex1 + age7parent, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y7SDQtconduct1 <- residuals(lm(Y7SDQtconduct1 ~ sex1 + age7teacher, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y7SDQpemo1 <- residuals(lm(Y7SDQpemo1 ~ sex1 + age7parent, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y7SDQtemo1 <- residuals(lm(Y7SDQtemo1 ~ sex1 + age7teacher, data = data_scaled, na.action = "na.exclude"))


#Y9 
data_scaled$Y9SDQpconduct1 <- residuals(lm(Y9SDQpconduct1 ~ sex1 + age9parentself, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y9SDQpemo1 <- residuals(lm(Y9SDQpemo1 ~ sex1 + age9parentself, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y9SDQcconduct1 <- residuals(lm(Y9SDQcconduct1 ~ sex1 + age9parentself, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y9SDQcemo1 <- residuals(lm(Y9SDQcemo1 ~ sex1 + age9parentself, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y9SDQtconduct1 <- residuals(lm(Y9SDQtconduct1 ~ sex1 + age9teacher, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y9SDQtemo1 <- residuals(lm(Y9SDQtemo1 ~ sex1 + age9teacher, data = data_scaled, na.action = "na.exclude"))


#Y12
data_scaled$Y12SDQcconduct1 <- residuals(lm(Y12SDQcconduct1 ~ sex1 + age12self, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y12SDQcemo1 <- residuals(lm(Y12SDQcemo1 ~ sex1 + age12self, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y12SDQpconduct1 <- residuals(lm(Y12SDQpconduct1 ~ sex1 + age12parent, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y12SDQtconduct1 <- residuals(lm(Y12SDQtconduct1 ~ sex1 + age12teacher, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y12SDQpemo1 <- residuals(lm(Y12SDQpemo1 ~ sex1 + age12parent, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y12SDQtemo1 <- residuals(lm(Y12SDQtemo1 ~ sex1 + age12teacher, data = data_scaled, na.action = "na.exclude"))


#Y16
data_scaled$Y16SDQcconduct1 <- residuals(lm(Y16SDQcconduct1 ~ sex1 + age16self, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y16SDQcemo1 <- residuals(lm(Y16SDQcemo1 ~ sex1 + age16self, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y16SDQpconduct1 <- residuals(lm(Y16SDQpconduct1 ~ sex1 + age16parent, data = data_scaled, na.action = "na.exclude"))


#Y21
data_scaled$Y21SDQcconduct1 <- residuals(lm(Y21SDQcconduct1 ~ sex1 + age21self, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y21SDQcemo1 <- residuals(lm(Y21SDQcemo1 ~ sex1 + age21self, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y21SDQpconduct1 <- residuals(lm(Y21SDQpconduct1 ~ sex1 + age21parent, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y21SDQpemo1 <- residuals(lm(Y21SDQpemo1~ sex1 + age21parent, data = data_scaled, na.action = "na.exclude"))


#Y26
data_scaled$Y26SDQcconduct1 <- residuals(lm(Y26SDQcconduct1 ~ sex1 + age26self, data = data_scaled, na.action = "na.exclude"))
data_scaled$Y26SDQcemo1 <- residuals(lm(Y26SDQcemo1 ~ sex1 + age26self, data = data_scaled, na.action = "na.exclude"))


# ============================================================================
# LGCMs: Linear + Quadratic for each reporter/domain
# ============================================================================

# ============================================================================
# EXTERNALISING
# ============================================================================

# ---- 1. Self (age 9 baseline, waves 9-21) ----

# Linear
lgcm_linear <- '
  i =~ 1*Y9SDQcconduct1 + 1*Y12SDQcconduct1 + 1*Y16SDQcconduct1 + 1*Y21SDQcconduct1 
  s =~ 0*Y9SDQcconduct1 + 3*Y12SDQcconduct1 + 7*Y16SDQcconduct1 + 12*Y21SDQcconduct1 
  i ~~ i
  s ~~ s
  i ~~ s
  Y9SDQcconduct1 ~~ Y9SDQcconduct1
  Y12SDQcconduct1 ~~ Y12SDQcconduct1
  Y16SDQcconduct1 ~~ Y16SDQcconduct1
  Y21SDQcconduct1 ~~ Y21SDQcconduct1
'
fit_linearexself <- lavaan::growth(lgcm_linear, data = data_scaled, 
                                   fixed.x = FALSE, cluster = "randomfamid",
                                   missing = "ML", estimator = 'MLR')
summary(fit_linearexself, fit.measures = TRUE, standardized = TRUE)

factor_extscores_self <- as.data.frame(lavPredict(fit_linearexself, type = 'lv'))

# Quadratic
# Did not work 

lgcm_quad <- '
  i =~ 1*Y9SDQcconduct1 + 1*Y12SDQcconduct1 + 1*Y16SDQcconduct1 + 1*Y21SDQcconduct1 
  s =~ 0*Y9SDQcconduct1 + 3*Y12SDQcconduct1 + 7*Y16SDQcconduct1 + 12*Y21SDQcconduct1 
  q =~ 0*Y9SDQcconduct1 + 9*Y12SDQcconduct1 + 49*Y16SDQcconduct1 + 144*Y21SDQcconduct1 
  i ~~ i
  s ~~ s
  q ~~ q
  i ~~ s
  i ~~ q
  s ~~ q
  Y9SDQcconduct1 ~~ Y9SDQcconduct1
  Y12SDQcconduct1 ~~ Y12SDQcconduct1
  Y16SDQcconduct1 ~~ Y16SDQcconduct1
  Y21SDQcconduct1 ~~ Y21SDQcconduct1
'
fit_quadexself <- lavaan::growth(lgcm_quad, data = data_scaled, 
                                 fixed.x = FALSE, cluster = "randomfamid",
                                 missing = "ML", estimator = 'MLR')
summary(fit_quadexself, fit.measures = TRUE, standardized = TRUE)
anova(fit_linearexself, fit_quadexself)


# ---- 2. Self till 16 (age 9 baseline, waves 9-16) ----

# Linear
lgcm_linear <- '
  i =~ 1*Y9SDQcconduct1 + 1*Y12SDQcconduct1 + 1*Y16SDQcconduct1 
  s =~ 0*Y9SDQcconduct1 + 3*Y12SDQcconduct1 + 7*Y16SDQcconduct1 
  i ~~ i
  s ~~ s
  i ~~ s
  Y9SDQcconduct1 ~~ Y9SDQcconduct1
  Y12SDQcconduct1 ~~ Y12SDQcconduct1
  Y16SDQcconduct1 ~~ Y16SDQcconduct1
'
fit_linearexself16 <- lavaan::growth(lgcm_linear, data = data_scaled, 
                                     fixed.x = FALSE, cluster = "randomfamid",
                                     missing = "ML", estimator = 'MLR')
summary(fit_linearexself16, fit.measures = TRUE, standardized = TRUE)

factor_scores_extself_till16 <- as.data.frame(lavPredict(fit_linearexself16, type = 'lv'))

# Quadratic
# Did not work
lgcm_quad <- '
  i =~ 1*Y9SDQcconduct1 + 1*Y12SDQcconduct1 + 1*Y16SDQcconduct1 
  s =~ 0*Y9SDQcconduct1 + 3*Y12SDQcconduct1 + 7*Y16SDQcconduct1 
  q =~ 0*Y9SDQcconduct1 + 9*Y12SDQcconduct1 + 49*Y16SDQcconduct1 
  i ~~ i
  s ~~ s
  q ~~ q
  i ~~ s
  i ~~ q
  s ~~ q
  Y9SDQcconduct1 ~~ Y9SDQcconduct1
  Y12SDQcconduct1 ~~ Y12SDQcconduct1
  Y16SDQcconduct1 ~~ Y16SDQcconduct1
'
fit_quadexself16 <- lavaan::growth(lgcm_quad, data = data_scaled, 
                                   fixed.x = FALSE, cluster = "randomfamid",
                                   missing = "ML", estimator = 'MLR')
summary(fit_quadexself16, fit.measures = TRUE, standardized = TRUE)
#anova(fit_linearexself16, fit_quadexself16)


# ---- 3. Parent (age 4 baseline, waves 4-21) ----

# Linear
lgcm_linear <- '
  i =~ 1*Y4SDQpconduct1 + 1*Y7SDQpconduct1 + 1*Y9SDQpconduct1 + 1*Y12SDQpconduct1 + 1*Y16SDQpconduct1 + 1*Y21SDQpconduct1 
  s =~ 0*Y4SDQpconduct1 + 3*Y7SDQpconduct1 + 5*Y9SDQpconduct1 + 8*Y12SDQpconduct1 + 12*Y16SDQpconduct1 + 17*Y21SDQpconduct1 
  i ~~ i
  s ~~ s
  i ~~ s
  Y4SDQpconduct1 ~~ Y4SDQpconduct1 
  Y7SDQpconduct1 ~~ Y7SDQpconduct1 
  Y9SDQpconduct1 ~~ Y9SDQpconduct1
  Y12SDQpconduct1 ~~ Y12SDQpconduct1
  Y16SDQpconduct1 ~~ Y16SDQpconduct1
  Y21SDQpconduct1 ~~ Y21SDQpconduct1 
'
fit_linearexparent <- lavaan::growth(lgcm_linear, data = data_scaled, 
                                     fixed.x = FALSE, cluster = "randomfamid",
                                     missing = "ML", estimator = 'MLR')
summary(fit_linearexparent, fit.measures = TRUE, standardized = TRUE)

factor_scores_ext_parent <- as.data.frame(lavPredict(fit_linearexparent, type = 'lv'))

# Quadratic
lgcm_quad <- '
  i =~ 1*Y4SDQpconduct1 + 1*Y7SDQpconduct1 + 1*Y9SDQpconduct1 + 1*Y12SDQpconduct1 + 1*Y16SDQpconduct1 + 1*Y21SDQpconduct1 
  s =~ 0*Y4SDQpconduct1 + 3*Y7SDQpconduct1 + 5*Y9SDQpconduct1 + 8*Y12SDQpconduct1 + 12*Y16SDQpconduct1 + 17*Y21SDQpconduct1 
  q =~ 0*Y4SDQpconduct1 + 9*Y7SDQpconduct1 + 25*Y9SDQpconduct1 + 64*Y12SDQpconduct1 + 144*Y16SDQpconduct1 + 289*Y21SDQpconduct1 
  i ~~ i
  s ~~ s
  q ~~ q
  i ~~ s
  i ~~ q
  s ~~ q
  Y4SDQpconduct1 ~~ Y4SDQpconduct1 
  Y7SDQpconduct1 ~~ Y7SDQpconduct1 
  Y9SDQpconduct1 ~~ Y9SDQpconduct1
  Y12SDQpconduct1 ~~ Y12SDQpconduct1
  Y16SDQpconduct1 ~~ Y16SDQpconduct1
  Y21SDQpconduct1 ~~ Y21SDQpconduct1 
'
fit_quadexparent <- lavaan::growth(lgcm_quad, data = data_scaled, 
                                   fixed.x = FALSE, cluster = "randomfamid",
                                   missing = "ML", estimator = 'MLR')
summary(fit_quadexparent, fit.measures = TRUE, standardized = TRUE)
anova(fit_linearexparent, fit_quadexparent)


# ---- 4. Parent till 16 (age 4 baseline, waves 4-16) ----

# Linear
lgcm_linear <- '
  i =~ 1*Y4SDQpconduct1 + 1*Y7SDQpconduct1 + 1*Y9SDQpconduct1 + 1*Y12SDQpconduct1 + 1*Y16SDQpconduct1 
  s =~ 0*Y4SDQpconduct1 + 3*Y7SDQpconduct1 + 5*Y9SDQpconduct1 + 8*Y12SDQpconduct1 + 12*Y16SDQpconduct1 
  i ~~ i
  s ~~ s
  i ~~ s
  Y4SDQpconduct1 ~~ Y4SDQpconduct1 
  Y7SDQpconduct1 ~~ Y7SDQpconduct1 
  Y9SDQpconduct1 ~~ Y9SDQpconduct1
  Y12SDQpconduct1 ~~ Y12SDQpconduct1
  Y16SDQpconduct1 ~~ Y16SDQpconduct1
'
fit_linearexparent16 <- lavaan::growth(lgcm_linear, data = data_scaled, 
                                       fixed.x = FALSE, cluster = "randomfamid",
                                       missing = "ML", estimator = 'MLR')
summary(fit_linearexparent16, fit.measures = TRUE, standardized = TRUE)

factor_extscores_parent_till16 <- as.data.frame(lavPredict(fit_linearexparent16, type = 'lv'))

# Quadratic
lgcm_quad <- '
  i =~ 1*Y4SDQpconduct1 + 1*Y7SDQpconduct1 + 1*Y9SDQpconduct1 + 1*Y12SDQpconduct1 + 1*Y16SDQpconduct1 
  s =~ 0*Y4SDQpconduct1 + 3*Y7SDQpconduct1 + 5*Y9SDQpconduct1 + 8*Y12SDQpconduct1 + 12*Y16SDQpconduct1 
  q =~ 0*Y4SDQpconduct1 + 9*Y7SDQpconduct1 + 25*Y9SDQpconduct1 + 64*Y12SDQpconduct1 + 144*Y16SDQpconduct1 
  i ~~ i
  s ~~ s
  q ~~ q
  i ~~ s
  i ~~ q
  s ~~ q
  Y4SDQpconduct1 ~~ Y4SDQpconduct1 
  Y7SDQpconduct1 ~~ Y7SDQpconduct1 
  Y9SDQpconduct1 ~~ Y9SDQpconduct1
  Y12SDQpconduct1 ~~ Y12SDQpconduct1
  Y16SDQpconduct1 ~~ Y16SDQpconduct1
'
fit_quadexparent16 <- lavaan::growth(lgcm_quad, data = data_scaled, 
                                     fixed.x = FALSE, cluster = "randomfamid",
                                     missing = "ML", estimator = 'MLR')
summary(fit_quadexparent16, fit.measures = TRUE, standardized = TRUE)
anova(fit_linearexparent16, fit_quadexparent16)


# ---- 5. Teacher (age 7 baseline, waves 7-12) ----

# Linear
lgcm_linear <- '
  i =~ 1*Y7SDQtconduct1 + 1*Y9SDQtconduct1 + 1*Y12SDQtconduct1  
  s =~ 0*Y7SDQtconduct1 + 2*Y9SDQtconduct1 + 5*Y12SDQtconduct1
  i ~~ i
  s ~~ s
  i ~~ s
  Y7SDQtconduct1 ~~ Y7SDQtconduct1
  Y9SDQtconduct1 ~~ Y9SDQtconduct1
  Y12SDQtconduct1 ~~ Y12SDQtconduct1
'
fit_linearexteacher <- lavaan::growth(lgcm_linear, data = data_scaled, 
                                      fixed.x = FALSE, cluster = "randomfamid",
                                      missing = "ML", estimator = 'MLR')
summary(fit_linearexteacher, fit.measures = TRUE, standardized = TRUE)

factor_scores_ext_teacher <- as.data.frame(lavPredict(fit_linearexteacher, type = 'lv'))

# Quadratic
# NOTE: With only 3 timepoints, a quadratic LGCM is just-identified (df = 0).
# Fit statistics will be perfect by definition and cannot be compared meaningfully.
lgcm_quad <- '
  i =~ 1*Y7SDQtconduct1 + 1*Y9SDQtconduct1 + 1*Y12SDQtconduct1  
  s =~ 0*Y7SDQtconduct1 + 2*Y9SDQtconduct1 + 5*Y12SDQtconduct1
  q =~ 0*Y7SDQtconduct1 + 4*Y9SDQtconduct1 + 25*Y12SDQtconduct1
  i ~~ i
  s ~~ s
  q ~~ q
  i ~~ s
  i ~~ q
  s ~~ q
  Y7SDQtconduct1 ~~ Y7SDQtconduct1
  Y9SDQtconduct1 ~~ Y9SDQtconduct1
  Y12SDQtconduct1 ~~ Y12SDQtconduct1
'
fit_quadexteacher <- lavaan::growth(lgcm_quad, data = data_scaled, 
                                    fixed.x = FALSE, cluster = "randomfamid",
                                    missing = "ML", estimator = 'MLR')
summary(fit_quadexteacher, fit.measures = TRUE, standardized = TRUE)
#anova(fit_linearexteacher, fit_quadexteacher)


# ============================================================================
# INTERNALISING (EMOTIONAL)
# ============================================================================

# ---- 6. Self (age 9 baseline, waves 9-21) ----

# Linear
lgcm_linear <- '
  i =~ 1*Y9SDQcemo1 + 1*Y12SDQcemo1 + 1*Y16SDQcemo1 + 1*Y21SDQcemo1 
  s =~ 0*Y9SDQcemo1 + 3*Y12SDQcemo1 + 7*Y16SDQcemo1 + 12*Y21SDQcemo1 
  i ~~ i
  s ~~ s
  i ~~ s
  Y9SDQcemo1 ~~ Y9SDQcemo1
  Y12SDQcemo1 ~~ Y12SDQcemo1
  Y16SDQcemo1 ~~ Y16SDQcemo1
  Y21SDQcemo1 ~~ Y21SDQcemo1
'
fit_linearemoself <- lavaan::growth(lgcm_linear, data = data_scaled, 
                                    fixed.x = FALSE, cluster = "randomfamid",
                                    missing = "ML", estimator = 'MLR')
summary(fit_linearemoself, fit.measures = TRUE, standardized = TRUE)

factor_scoresemo_self <- as.data.frame(lavPredict(fit_linearemoself))

# Quadratic
lgcm_quad <- '
  i =~ 1*Y9SDQcemo1 + 1*Y12SDQcemo1 + 1*Y16SDQcemo1 + 1*Y21SDQcemo1 
  s =~ 0*Y9SDQcemo1 + 3*Y12SDQcemo1 + 7*Y16SDQcemo1 + 12*Y21SDQcemo1 
  q =~ 0*Y9SDQcemo1 + 9*Y12SDQcemo1 + 49*Y16SDQcemo1 + 144*Y21SDQcemo1 
  i ~~ i
  s ~~ s
  q ~~ q
  i ~~ s
  i ~~ q
  s ~~ q
  Y9SDQcemo1 ~~ Y9SDQcemo1
  Y12SDQcemo1 ~~ Y12SDQcemo1
  Y16SDQcemo1 ~~ Y16SDQcemo1
  Y21SDQcemo1 ~~ Y21SDQcemo1
'
fit_quademoself <- lavaan::growth(lgcm_quad, data = data_scaled, 
                                  fixed.x = FALSE, cluster = "randomfamid",
                                  missing = "ML", estimator = 'MLR')
summary(fit_quademoself, fit.measures = TRUE, standardized = TRUE)
anova(fit_linearemoself, fit_quademoself)


# ---- 7. Self till 16 (age 9 baseline, waves 9-16) ----

# Linear
lgcm_linear <- '
  i =~ 1*Y9SDQcemo1 + 1*Y12SDQcemo1 + 1*Y16SDQcemo1 
  s =~ 0*Y9SDQcemo1 + 3*Y12SDQcemo1 + 7*Y16SDQcemo1 
  i ~~ i
  s ~~ s
  i ~~ s
  Y9SDQcemo1 ~~ Y9SDQcemo1
  Y12SDQcemo1 ~~ Y12SDQcemo1
  Y16SDQcemo1 ~~ Y16SDQcemo1
'
fit_linearemoself16 <- lavaan::growth(lgcm_linear, data = data_scaled, 
                                      fixed.x = FALSE, cluster = "randomfamid",
                                      missing = "ML", estimator = 'MLR')
summary(fit_linearemoself16, fit.measures = TRUE, standardized = TRUE)

factor_scoresemo_self_till16 <- as.data.frame(lavPredict(fit_linearemoself16))

# Quadratic (just-identified with 3 timepoints)
lgcm_quad <- '
  i =~ 1*Y9SDQcemo1 + 1*Y12SDQcemo1 + 1*Y16SDQcemo1 
  s =~ 0*Y9SDQcemo1 + 3*Y12SDQcemo1 + 7*Y16SDQcemo1 
  q =~ 0*Y9SDQcemo1 + 9*Y12SDQcemo1 + 49*Y16SDQcemo1 
  i ~~ i
  s ~~ s
  q ~~ q
  i ~~ s
  i ~~ q
  s ~~ q
  Y9SDQcemo1 ~~ Y9SDQcemo1
  Y12SDQcemo1 ~~ Y12SDQcemo1
  Y16SDQcemo1 ~~ Y16SDQcemo1
'
fit_quademoself16 <- lavaan::growth(lgcm_quad, data = data_scaled, 
                                    fixed.x = FALSE, cluster = "randomfamid",
                                    missing = "ML", estimator = 'MLR')
summary(fit_quademoself16, fit.measures = TRUE, standardized = TRUE)
#anova(fit_linearemoself16, fit_quademoself16)


# ---- 8. Parent (age 4 baseline, waves 4-21) ----

# Linear
lgcm_linear <- '
  i =~ 1*Y4SDQpemo1 + 1*Y7SDQpemo1 + 1*Y9SDQpemo1 + 1*Y12SDQpemo1 + 1*Y21SDQpemo1 
  s =~ 0*Y4SDQpemo1 + 3*Y7SDQpemo1 + 5*Y9SDQpemo1 + 8*Y12SDQpemo1 + 17*Y21SDQpemo1
  i ~~ i
  s ~~ s
  i ~~ s
  Y4SDQpemo1 ~~ Y4SDQpemo1
  Y7SDQpemo1 ~~ Y7SDQpemo1
  Y9SDQpemo1 ~~ Y9SDQpemo1
  Y12SDQpemo1 ~~ Y12SDQpemo1
  Y21SDQpemo1 ~~ Y21SDQpemo1
'
fit_linearemoparent <- lavaan::growth(lgcm_linear, data = data_scaled, 
                                      fixed.x = FALSE, cluster = "randomfamid",
                                      missing = "ML", estimator = 'MLR')
summary(fit_linearemoparent, fit.measures = TRUE, standardized = TRUE)

factor_emoscores_parent <- as.data.frame(lavPredict(fit_linearemoparent))

# Quadratic
lgcm_quad <- '
  i =~ 1*Y4SDQpemo1 + 1*Y7SDQpemo1 + 1*Y9SDQpemo1 + 1*Y12SDQpemo1 + 1*Y21SDQpemo1 
  s =~ 0*Y4SDQpemo1 + 3*Y7SDQpemo1 + 5*Y9SDQpemo1 + 8*Y12SDQpemo1 + 17*Y21SDQpemo1
  q =~ 0*Y4SDQpemo1 + 9*Y7SDQpemo1 + 25*Y9SDQpemo1 + 64*Y12SDQpemo1 + 289*Y21SDQpemo1
  i ~~ i
  s ~~ s
  q ~~ q
  i ~~ s
  i ~~ q
  s ~~ q
  Y4SDQpemo1 ~~ Y4SDQpemo1
  Y7SDQpemo1 ~~ Y7SDQpemo1
  Y9SDQpemo1 ~~ Y9SDQpemo1
  Y12SDQpemo1 ~~ Y12SDQpemo1
  Y21SDQpemo1 ~~ Y21SDQpemo1
'
fit_quademoparent <- lavaan::growth(lgcm_quad, data = data_scaled, 
                                    fixed.x = FALSE, cluster = "randomfamid",
                                    missing = "ML", estimator = 'MLR')
summary(fit_quademoparent, fit.measures = TRUE, standardized = TRUE)
anova(fit_linearemoparent, fit_quademoparent)


# ---- 9. Parent till 16 (age 4 baseline, waves 4-12) ----

# Linear
lgcm_linear <- '
  i =~ 1*Y4SDQpemo1 + 1*Y7SDQpemo1 + 1*Y9SDQpemo1 + 1*Y12SDQpemo1 
  s =~ 0*Y4SDQpemo1 + 3*Y7SDQpemo1 + 5*Y9SDQpemo1 + 8*Y12SDQpemo1 
  i ~~ i
  s ~~ s
  i ~~ s
  Y4SDQpemo1 ~~ Y4SDQpemo1
  Y7SDQpemo1 ~~ Y7SDQpemo1
  Y9SDQpemo1 ~~ Y9SDQpemo1
  Y12SDQpemo1 ~~ Y12SDQpemo1
'
fit_linearemoparent16 <- lavaan::growth(lgcm_linear, data = data_scaled, 
                                        fixed.x = FALSE, cluster = "randomfamid",
                                        missing = "ML", estimator = 'MLR')
summary(fit_linearemoparent16, fit.measures = TRUE, standardized = TRUE)

factor_scoresemo_parent_till16 <- as.data.frame(lavPredict(fit_linearemoparent16))

# Quadratic
lgcm_quad <- '
  i =~ 1*Y4SDQpemo1 + 1*Y7SDQpemo1 + 1*Y9SDQpemo1 + 1*Y12SDQpemo1 
  s =~ 0*Y4SDQpemo1 + 3*Y7SDQpemo1 + 5*Y9SDQpemo1 + 8*Y12SDQpemo1 
  q =~ 0*Y4SDQpemo1 + 9*Y7SDQpemo1 + 25*Y9SDQpemo1 + 64*Y12SDQpemo1 
  i ~~ i
  s ~~ s
  q ~~ q
  i ~~ s
  i ~~ q
  s ~~ q
  Y4SDQpemo1 ~~ Y4SDQpemo1
  Y7SDQpemo1 ~~ Y7SDQpemo1
  Y9SDQpemo1 ~~ Y9SDQpemo1
  Y12SDQpemo1 ~~ Y12SDQpemo1
'
fit_quademoparent16 <- lavaan::growth(lgcm_quad, data = data_scaled, 
                                      fixed.x = FALSE, cluster = "randomfamid",
                                      missing = "ML", estimator = 'MLR')
summary(fit_quademoparent16, fit.measures = TRUE, standardized = TRUE)
anova(fit_linearemoparent16, fit_quademoparent16)


# ---- 10. Teacher (age 7 baseline, waves 7-12) ----

# Linear
lgcm_linear <- '
  i =~ 1*Y7SDQtemo1 + 1*Y9SDQtemo1 + 1*Y12SDQtemo1  
  s =~ 0*Y7SDQtemo1 + 2*Y9SDQtemo1 + 5*Y12SDQtemo1
  i ~~ i
  s ~~ s
  i ~~ s
  Y7SDQtemo1 ~~ Y7SDQtemo1
  Y9SDQtemo1 ~~ Y9SDQtemo1
  Y12SDQtemo1 ~~ Y12SDQtemo1
'
fit_linearemoteacher <- lavaan::growth(lgcm_linear, data = data_scaled, 
                                       fixed.x = FALSE, cluster = "randomfamid",
                                       missing = "ML", estimator = 'MLR')
summary(fit_linearemoteacher, fit.measures = TRUE, standardized = TRUE)

factor_emoscores_teacher <- as.data.frame(lavPredict(fit_linearemoteacher))

# Quadratic (just-identified with 3 timepoints)
lgcm_quad <- '
  i =~ 1*Y7SDQtemo1 + 1*Y9SDQtemo1 + 1*Y12SDQtemo1  
  s =~ 0*Y7SDQtemo1 + 2*Y9SDQtemo1 + 5*Y12SDQtemo1
  q =~ 0*Y7SDQtemo1 + 4*Y9SDQtemo1 + 25*Y12SDQtemo1
  i ~~ i
  s ~~ s
  q ~~ q
  i ~~ s
  i ~~ q
  s ~~ q
  Y7SDQtemo1 ~~ Y7SDQtemo1
  Y9SDQtemo1 ~~ Y9SDQtemo1
  Y12SDQtemo1 ~~ Y12SDQtemo1
'
fit_quademoteacher <- lavaan::growth(lgcm_quad, data = data_scaled, 
                                     fixed.x = FALSE, cluster = "randomfamid",
                                     missing = "ML", estimator = 'MLR')
summary(fit_quademoteacher, fit.measures = TRUE, standardized = TRUE)
#anova(fit_linearemoteacher, fit_quademoteacher)


# ============================================================================
# Rename linear factor scores and merge 
# ============================================================================
# #Rename datasets first 
factor_extself<-rename(factor_extscores_self, Extinterceptself=i, Extslopeself=s)
factor_extself_till16 <-rename(factor_scores_extself_till16, Extinterceptself16=i, Extslopeself16=s)
factor_extparent <-rename(factor_scores_ext_parent, Extinterceptparent=i, Extslopeparent=s)
factor_extparent_till16 <-rename(factor_extscores_parent_till16, Extinterceptparent16=i, Extslopeparent16=s)
factor_extteacher <-rename(factor_scores_ext_teacher, Extinterceptteacher=i, Extslopeteacher=s)
factor_emoself<-rename(factor_scoresemo_self, Emointerceptself=i, Emoslopeself=s)
factor_emoself_till16 <-rename(factor_scoresemo_self_till16, Emointerceptself16=i, Emoslopeself16=s)
factor_emoparent <-rename(factor_emoscores_parent, Emointerceptparent=i, Emoslopeparent=s)
factor_emoparent_till16 <-rename(factor_scoresemo_parent_till16, Emointerceptparent16=i, Emoslopeparent16=s)
factor_emoteacher <-rename(factor_emoscores_teacher, Emointerceptteacher=i, Emoslopeteacher=s)

# Merge factor scores with dataset and save as csv 
combined_scores <- cbind(factor_extparent, factor_extparent_till16, factor_extteacher, factor_extself, factor_extself_till16, factor_emoparent,factor_emoparent_till16, factor_emoself_till16, factor_emoteacher, factor_emoself )
combined_scores_with_id <- cbind(ID = data$randomtwinid, combined_scores)
combined_scores_with_id <-rename(combined_scores_with_id, randomtwinid= ID)

#Rename ID variable and intercept and slope 
merged_data <- merge(data, combined_scores_with_id, by = "randomtwinid")
write.csv(merged_data, "Earlyparenthood-LGCMscoresv4_240826.csv", row.names = FALSE)


# ============================================================================
# Model fit statistics - now includes all quadratic models
# ============================================================================
models <- list(
  fit_linearexparent = fit_linearexparent,
  fit_linearexteacher = fit_linearexteacher,
  fit_linearexself = fit_linearexself,
  fit_linearemoparent = fit_linearemoparent,
  fit_linearemoteacher = fit_linearemoteacher,
  fit_linearemoself = fit_linearemoself,
  fit_linearemoparent16 = fit_linearemoparent16,
  fit_linearemoself16 = fit_linearemoself16,
  fit_linearexparent16 = fit_linearexparent16,
  fit_linearexself16 = fit_linearexself16
)


# Initialize an empty list to store the fit statistics
fit_stats_list <- list()

# Loop through each fitted model and extract the fit statistics
for (model_name in names(models)) {
  # Extract the fit measures for each model
  fit_measures <- fitMeasures(models[[model_name]])
  
  # Store the relevant fit statistics in a data frame
  fit_stats_list[[model_name]] <- data.frame(
    Model = model_name,
    AIC = fit_measures["aic"],
    CFI = fit_measures["cfi"],
    TLI = fit_measures["tli"],
    RMSEA = fit_measures["rmsea"],
    SRMR = fit_measures["srmr"],
    DF = fit_measures["df"],
    diffLL = fit_measures["logl"],
    pvalue = fit_measures["baseline.pvalue"]
  )
}

# Combine all the individual data frames into one data frame
fit_stats_df <- do.call(rbind, fit_stats_list)

#Check where the values are stored
fitmeasures(fit_linearemoself16)

# Save the fit statistics data frame to an Excel file
write.xlsx(fit_stats_df, "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim2-LGCM and earlyparenthood/LGCM_model_fit_statistics.xlsx")

# Print the combined data frame (optional)
print(fit_stats_df)

# Extract out means of intercept and slope and covariance for each model 

#lavInspect(fit_linearexparent, "std.all") #Mean intercept and slopes 
#lavInspect(fit_linearemoteacher, "se")$alpha
#lavInspect(fit_linearemoteacher, "est")$psi  #covariance
#covest <- lavInspect(fit_linearemoteacher, "est")$psi
#cov_i_s <- covest["i", "s"]
#lavInspect(fit_linearemoteacher, "se")
#covse <- lavInspect(fit_linearemoteacher, "se")$psi
#covse <- covse["i", "s"]
#lavInspect(fit_linearemoteacher, "se")$alpha 

# Initialize an empty list to store the parameter statistics (intercepts and covariances)
param_stats_list <- list()

# Loop through each model in the list
for (model_name in names(models)) {
  
  # Extract estimates and standard errors for intercepts (means) and slopes
  means_est <- lavInspect(models[[model_name]], "std.lv")$alpha  # Intercepts (means)
  means_se <- lavInspect(models[[model_name]], "se")$alpha    # Standard errors of intercepts
  
  # Extract covariance estimates and standard errors
  cov_est <- lavInspect(models[[model_name]], "std.lv")$psi  # Covariance matrix
  cov_i_s <- cov_est["i", "s"]
  cov_se <- lavInspect(models[[model_name]], "se")$psi    # Standard errors of covariances
  covse <- cov_se["i", "s"]
  
  # Create a data frame for intercepts and slopes (means)
  InterceptSlopeEst_df <- data.frame(
    Model = model_name,
    MeansEstimate = as.vector(means_est),
    MeansStd.Err = as.vector(means_se),
    CovEstimate = as.vector(cov_i_s), 
    CovSE = as.vector(covse)
  )
  
  # Store the result in the list
  param_stats_list[[model_name]] <- InterceptSlopeEst_df
}

# Combine all model statistics into one data frame
Interceptslope_df <- do.call(rbind, param_stats_list)

# Ensure the result is a data frame
Interceptslope_df <- as.data.frame(Interceptslope_df)

# Display the final data frame
print(Interceptslope_df)

write.csv(Interceptslope_df, "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim2-LGCM and earlyparenthood/Earlyparenthood-InterceptSlopeEstimate-240826.csv", row.names = FALSE)

















