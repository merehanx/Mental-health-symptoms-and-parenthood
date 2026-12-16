# -------------------------------------------------------------------------------
# Mental health problems and early parenthood
# Script 4a = Logistic regression and Survival Analysis Cox proportional Hazard Model 
# Data file: /Users/meredith/Desktop/Early parenthood project/3. Data analysis/Datasets/Datasets/Earlyparenthood-LGCMscoresv2_310725.csv, missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: SDQ and MFQ at any age, Child vs. no child. 
# !(28/10/24) Cox propotion hazard may not be appropriate if we do not have definite dates (for birth of child)- we do not have time until that event occur. Havechildbywave26 (yes=1) but no birthdate
# 15/12/24 - fixed. We estimated age at first birth in script 1.
# ----------------------------------------------------------------------------------------------------------------------

setwd("/Users/meredith/Desktop/Early parenthood project/3. Data analysis")

# Clear environment (run this at the start of a session to delete everything in your R environment - this can be useful)
rm(list = ls())

# install and load R packages that you will use this session
library(psych)
library(mvtnorm)
library(foreign)
library(tidyverse)
library (dplyr)
library(openxlsx)
library(ggplot2)
library(corrplot)
library(Hmisc)  # For rcorr function to calculate correlations and p-values
library(reshape2)
library(survival)

#Read data
df<- read.csv("Datasets/Earlyparenthood-LGCMscoresv4_240826.csv") # with value labels

#Check data
vars <- c("Extinterceptparent", "Extinterceptself", "Extinterceptteacher", "Emoslopeparent16", "Emointerceptparent16",
          "Extslopeparent16", "Extinterceptparent16", "Emointerceptself16", "Emoslopeself16","Extinterceptself16", "Extslopeself16", 
          "Extslopeparent", "Extslopeself", "Extslopeteacher","Emointerceptparent", "Emointerceptself", "Emointerceptteacher", 
          "Emoslopeparent", "Emoslopeself", "Emoslopeteacher")


for (var in vars) {
  cat("Describe:", var, "\n")
  print(summary(df[[var]]))
}


table(df$Havechildbywave26)
table(df$Havechildbywave21)
describe(df$ageatfirstbirth)


# Need to scale predictors for analysis----
# Not z-standardised
df[vars] <- scale(df[vars])

# For this analysis we will only be using Havechildbywave26 labelled as 0 and 1 (ignore those -90, -99)
df$Havechildbywave21[df$Havechildbywave21== -90 | df$Havechildbywave21 == -99] <- NA
df$Havechildbywave26[df$Havechildbywave26 == -90 | df$Havechildbywave26 == -99] <- NA


#-----------------------Perform time-to-event analysis - with child, yes=1, no =0 -----------------
# Cox proportional hazard regressions
# Assuming 'data' is your dataset and it contains:
# - 'time' for time-to-event or censoring
# - 'status' (1 if the event (child born) happened, 0 otherwise)
# - Continuous exposure variable (e.g., 'externalising intercept')


# Step 1: Create the time-to-event variable. For those without age-at-first-birth we will be using the youngest age-at-first-birth =15 
# Ages of data collection:zmhage1, u1cage1, u1page1, ppbhage, pcbhage1, lcqage1, ltqage1, lpqage, icpage,itage1, gtqage1, gpbage, dtwbage1
# 30/10/24 --> CoTEDS will have a longer follow-up date than TEDS, which doesn't make sense in survival analysis 
# 15/12/24 --> Perform logistic regression with the whole cohort with 1) end-date at 29 years (oldest twin) and 2) only include those till wave 16 


#A. Do whole cohort first 
#Making last observation age 
#!did not do this anymore, we set last obs date for those without children as 29.7

#df <- df %>%
#  mutate(last_obs_age= coalesce(
#    ageatfirstbirth,
#    zmhage1, 
#    u1cage1, 
#    u1page, 
#    ppbhage, 
#    pcbhage1, #Y16 data collection
#  ))


describe(df$ageatfirstbirth)

# Step 1. set the maximum age limit for follow-up (e.g., 32)
df <- df %>%
  mutate(last_obs_age= coalesce(
    ageatfirstbirth,
    29.7
  ))

df$time_to_event <- df$last_obs_age

# Step 2: Set `time_to_event` using `last_obs_age` for censoring individuals without children
df <- df %>%
  mutate(
    time_to_event = ifelse(
      Havechildbywave26 == 1, 
      last_obs_age,                            # For those with children, use the event age
      ifelse(
        is.na(zmhage1),                         # Check if zmhage1 is NA
        last_obs_age,                          # If NA, use last_obs_age
        ifelse(
          last_obs_age < zmhage1,              # If last_obs_age is less than zmhage1
          last_obs_age,                        # Use last observed age
          zmhage1                        
        )
      )
    )
  )

describe(df$time_to_event)
describe(df$ageatfirstbirth)





#u1cage1, u1page1, ppbhage, pcbhage1
describe(df$ageatfirstbirth)
describe(df$time_to_event) #Earliest age 16.6


# Create cox proportional hazard graph of time-to-event - 
# Create survival curves
# Plot the survival curves
library(survminer)

#1 indicates we are plotting the survival for all 1,374 obs not stratified 
surv_fit <- survfit(Surv(time_to_event, Havechildbywave26) ~ 1 , data = df)
#Could plot stratified by sex 
#surv_fit <- survfit(Surv(time_to_event, Havechildbywave26) ~ sex1 , data = df)

# Create the Kaplan-Meier survival plot with specified x-axis intervals
ggsurvplot(
  surv_fit, 
  conf.int = TRUE, 
  xlab = "Time to Event (Starting from age 16 years)", 
  ylab = "Probability of not having a child", 
  title = "Kaplan-Meier Survival Curve: Time-to-Entering-Parenthood",
  xlim = c(16, max(df$time_to_event, na.rm = TRUE)),  # x-axis range from 15 to max time
  ylim = c(0.80, 1.00),  # Adjust y-axis range from 0.5 to 1.00
  size=0.8, 
  palette = c("steelblue4"), # Set color for the survival plot
  ggtheme = theme_light() +
  theme(
  plot.title = element_text(face = "bold", size = 15, hjust = 0.5),
  axis.text.x = element_text(size = 12),  # Adjust x-axis text for readability
  axis.title.x = element_text(size = 13),  # Adjust x-axis title for readability
  axis.text.y = element_text(size = 12),  # Adjust y-axis text size
  axis.title.y = element_text(size = 13)  # Adjust y-axis title for readability
  )
)

ggsave("/Users/meredith/Desktop/Early parenthood project/4. Results/Aim2-LGCM and earlyparenthood/SurvivalCurve.png", width =14, height = 8 , dpi = 500,)


# Step 2: Fit the Cox Proportional Hazards Model on loop and save Hazard ratio and 95% CI as dataframe-------------
# ============================================================================
# MULTIVARIATE COX PROPORTIONAL HAZARD MODEL
# h_i(t) = h_0(t) × exp(β1·Intercept_i + β2·Slope_i)
# Intercept + Slope entered together in one model — NO interaction term
# Added: 04/11/26
# ============================================================================


# --- Define variable pairs (intercept, slope) per reporter ---
var_groups_cox_mv <- list(
  list(vars = c("Extinterceptparent",  "Extslopeparent"),   label = "Conduct parent-report"),
  list(vars = c("Extinterceptteacher", "Extslopeteacher"),  label = "Conduct teacher-report"),
  list(vars = c("Extinterceptself",    "Extslopeself"),     label = "Conduct self-report"),
  list(vars = c("Emointerceptparent",  "Emoslopeparent"),   label = "Emotional parent-report"),
  list(vars = c("Emointerceptteacher", "Emoslopeteacher"),  label = "Emotional teacher-report"),
  list(vars = c("Emointerceptself",    "Emoslopeself"),     label = "Emotional self-report")
)

# --- Function: multivariate Cox model (intercept + slope, no interaction) ---
fit_multiv_cox <- function(intercept_var, slope_var, group_label, cohort_label = "Whole cohort") {
  form <- as.formula(paste(
    "Surv(time_to_event, Havechildbywave26) ~",
    intercept_var, "+", slope_var,
    "+ cluster(randomfamid)"
  ))
  model <- coxph(form, data = df)
  s <- summary(model)
  
  vars_in_model <- c(intercept_var, slope_var)
  readable_names <- c("Intercept", "Slope")
  
  rows <- lapply(seq_along(vars_in_model), function(i) {
    v <- vars_in_model[i]
    data.frame(
      Model         = group_label,
      Term          = readable_names[i],
      Cohort        = cohort_label,
      Hazard_Ratio  = exp(s$coef[v, "coef"]),
      CI_lower      = s$conf.int[v, "lower .95"],
      CI_upper      = s$conf.int[v, "upper .95"],
      CI_95         = paste0(sprintf("%.2f", s$conf.int[v, "lower .95"]),
                             " – ",
                             sprintf("%.2f", s$conf.int[v, "upper .95"])),
      SE            = s$coef[v, "robust se"],
      P_value       = s$coef[v, "Pr(>|z|)"],
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# --- Run main analysis ---
results_cox_mv <- data.frame()

for (g in var_groups_cox_mv) {
  res <- fit_multiv_cox(g$vars[1], g$vars[2], g$label)
  results_cox_mv <- rbind(results_cox_mv, res)
}

print(results_cox_mv)

# Export
write.xlsx(results_cox_mv,
           "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim2-LGCM and earlyparenthood/CoxRegression_multivariate.xlsx")

cat("Multivariate Cox model complete. Results saved.\n")

# Try to check through results 
summary(coxph(Surv(time_to_event, Havechildbywave26) ~ Emointerceptteacher + Emoslopeteacher + cluster(randomfamid), data = df))


# --- Sensitivity analysis: adolescence trajectories only (wave 16) ---

var_groups_cox_mv_16 <- list(
  list(vars = c("Extinterceptparent16", "Extslopeparent16"), label = "Conduct parent-report"),
  list(vars = c("Extinterceptself16",   "Extslopeself16"),   label = "Conduct self-report"),
  list(vars = c("Emointerceptparent16", "Emoslopeparent16"), label = "Emotional parent-report"),
  list(vars = c("Emointerceptself16",   "Emoslopeself16"),   label = "Emotional self-report")
)

results_cox_mv_16 <- data.frame()

for (g in var_groups_cox_mv_16) {
  res <- fit_multiv_cox(g$vars[1], g$vars[2], g$label, cohort_label = "Adolescence trajectory")
  results_cox_mv_16 <- rbind(results_cox_mv_16, res)
}

print(results_cox_mv_16)

write.xlsx(results_cox_mv_16,
           "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim2-LGCM and earlyparenthood/CoxRegression_multivariate_adolescence.xlsx")

cat("Sensitivity analysis (adolescence trajectories) complete.\n")
