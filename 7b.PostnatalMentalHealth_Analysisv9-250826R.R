# -------------------------------------------------------------------------------
# Early parenthood on postnatal Mental health 
# Script 7b = Run postnatal analysis. 
# V4 --> Edited MZ-differences design codes
# Data file: /Users/meredith/Desktop/Early parenthood project/3. Data analysis/Datasets/Earlyparenthood-postnatal_010125.csv, missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: Child vs. no child and internalising and externalising 
# Date: 29/10/25
# We will run three models: 
# 1. Between-indv: Mental health at wave 26 as an outcome comparing those with and without child 
# 2. Within-indv: Change in mental health post child, havechild as a predictor 
# 3. Co-twin control design
# ----------------------------------------------------------------------------------------------------------------------

setwd("/Users/meredith/Desktop/Early parenthood project/3. Data analysis/")

# Clear environment (run this at the start of a session to delete everything in your R environment - this can be useful)
rm(list = ls())

# install and load R packages that you will use this session
library(psych)
library(mvtnorm)
library(foreign)
library(tidyverse)
library (dplyr)
library(lavaan)
library(openxlsx)
library(ggplot2)
library(corrplot)
library(Hmisc)  
library(sandwich)
library(lmerTest)
library(broom.mixed)
library(effectsize)
library(parameters)   



#Data cleaning and making columns ---

#Read data
data <- read.csv("/Users/meredith/Desktop/Early parenthood project/3. Data analysis/Datasets/Earlyparenthood-LGCMscoresv4_240826.csv") # with value labels

#Rename the ages for better comprehension
data <-rename(data, age4 = dtwbage1, age7parent=gpbage, age7teacher = gtqage1 , age9parentself = icpage,
              age9teacher = itage1, age12self =lcqage1, age12teacher=ltqage1, age12parent= lpqage, 
              age16parent=ppbhage, age16self= pcbhage1, age21self= u1cage1, age21parent=u1page, age26self=zmhage1)


# Scale data
# Not z-standardised
# Create a vector with the variables you want to scale
vars <- c("PatnerSupportTot", "PatnerHostilityTot", "ases", "RelationSatisfaction", "AQthHOUDENr", 
          "FinancialStrain", "ICQfussyTotal", "Y26SDQcconduct1", "Y26SDQcemo1", "Childtime_elapsedQtoAgeatfirstbirth", "EPDSTotal",
          "Extinterceptself", "Emointerceptself", "Extslopeself", "Emoslopeself")

#Control for age and sex for the postnatal variables
data$Y26SDQcconduct1 <- residuals(lm(Y26SDQcconduct1 ~ sex1 + age26self, data = data, na.action = "na.exclude"))
data$Y26SDQcemo1 <- residuals(lm(Y26SDQcemo1 ~ sex1 + age26self, data = data, na.action = "na.exclude"))
data$EPDSTotal <- residuals(lm(EPDSTotal ~ sex1, data = data, na.action = "na.exclude"))

#Scale all variables listed in 'vars'
data[vars] <- scale(data[vars])

data$Havechildbywave26[data$Havechildbywave26 == -90 | data$Havechildbywave26 == -99] <- NA

table(data$Havechildbywave26)


#---------------------------------------------------------------------------------------------------
#1
# Between-indv t-test: Mental health at wave 26 as an outcome, comparing those with and without children 
# Run for internalising first 
#---------------------------------------------------------------------------------------------------

# ============================================================================
# 1A. Between-individual T-tests: Parents vs Non-parents on Y26 mental health
# ============================================================================

# ---- Filter to complete cases for each outcome ----
emo_between <- data %>%
  dplyr::filter(!is.na(Y26SDQcemo1), !is.na(Havechildbywave26))

conduct_between <- data %>%
  dplyr::filter(!is.na(Y26SDQcconduct1), !is.na(Havechildbywave26))


# ---- Run Welch's t-tests (default: unequal variances assumed) ----
t_test_between_emo <- t.test(
  Y26SDQcemo1 ~ Havechildbywave26,
  data = emo_between
)
t_test_between_emo

t_test_between_conduct <- t.test(
  Y26SDQcconduct1 ~ Havechildbywave26,
  data = conduct_between
)
t_test_between_conduct


# ---- Calculate Cohen's d ----
d_between_emo <- cohens_d(
  Y26SDQcemo1 ~ Havechildbywave26,
  data = emo_between
)
d_between_emo

d_between_conduct <- cohens_d(
  Y26SDQcconduct1 ~ Havechildbywave26,
  data = conduct_between
)
d_between_conduct


# ---- Extract group means and SDs ----
means_emo <- emo_between %>%
  group_by(Havechildbywave26) %>%
  summarise(
    mean = mean(Y26SDQcemo1, na.rm = TRUE),
    sd   = sd(Y26SDQcemo1, na.rm = TRUE),
    n    = sum(!is.na(Y26SDQcemo1))
  )
means_emo

means_conduct <- conduct_between %>%
  group_by(Havechildbywave26) %>%
  summarise(
    mean = mean(Y26SDQcconduct1, na.rm = TRUE),
    sd   = sd(Y26SDQcconduct1, na.rm = TRUE),
    n    = sum(!is.na(Y26SDQcconduct1))
  )
means_conduct


# ---- Build summary table matching your within-individual t-test format ----
t_test_between_summary <- tibble::tibble(
  Comparison = c("SDQ Emotional", "SDQ Conduct"),
  
  Mean_nochild = c(
    means_emo$mean[means_emo$Havechildbywave26 == 0],
    means_conduct$mean[means_conduct$Havechildbywave26 == 0]
  ),
  
  Mean_child = c(
    means_emo$mean[means_emo$Havechildbywave26 == 1],
    means_conduct$mean[means_conduct$Havechildbywave26 == 1]
  ),
  
  Mean_diff = c(
    means_emo$mean[means_emo$Havechildbywave26 == 1] - 
      means_emo$mean[means_emo$Havechildbywave26 == 0],
    means_conduct$mean[means_conduct$Havechildbywave26 == 1] - 
      means_conduct$mean[means_conduct$Havechildbywave26 == 0]
  ),
  
  t_value = c(
    unname(t_test_between_emo$statistic),
    unname(t_test_between_conduct$statistic)
  ),
  
  df = c(
    unname(t_test_between_emo$parameter),
    unname(t_test_between_conduct$parameter)
  ),
  
  p_value = c(
    t_test_between_emo$p.value,
    t_test_between_conduct$p.value
  ),
  
  conf_low = c(
    t_test_between_emo$conf.int[1],
    t_test_between_conduct$conf.int[1]
  ),
  
  conf_high = c(
    t_test_between_emo$conf.int[2],
    t_test_between_conduct$conf.int[2]
  ),
  
  cohens_d = c(
    d_between_emo$Cohens_d,
    d_between_conduct$Cohens_d
  ),
  
  d_ci_low = c(
    d_between_emo$CI_low,
    d_between_conduct$CI_low
  ),
  
  d_ci_high = c(
    d_between_emo$CI_high,
    d_between_conduct$CI_high
  ),
  
  N_nochild = c(
    means_emo$n[means_emo$Havechildbywave26 == 0],
    means_conduct$n[means_conduct$Havechildbywave26 == 0]
  ),
  
  N_child = c(
    means_emo$n[means_emo$Havechildbywave26 == 1],
    means_conduct$n[means_conduct$Havechildbywave26 == 1]
  )
) %>%
  mutate(across(where(is.numeric), ~round(., 3)))

t_test_between_summary


# ---- Save to Excel ----
write.xlsx(
  t_test_between_summary,
  "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim4-Postnatalmentalhealth/BetweenIndividual-Postnatal-Ttest_results_mentalhealth.xlsx"
)


#---------------------------------------------------------------------------------------------------
# 1B.Run within-individual difference before and after having a child
# Run a within individual T-test 
#---------------------------------------------------------------------------------------------------

# Make a column for post-child data using previously dropped datapoints (should the post-child datapoints)
# Start with internalising 

data <- data %>%
  mutate(
    postnatalemotional26_self = case_when(
      Havechildbywave26 == 1 ~ case_when(
        # Keep replacing to the earliest dropped time-point if there is one
        (ageatfirstbirth <= age16self) & !is.na(Y16SDQcemo1_dropped) ~ Y16SDQcemo1_dropped,
        (ageatfirstbirth <= age21self) & !is.na(Y21SDQcemo1_dropped) ~ Y21SDQcemo1_dropped,
        (ageatfirstbirth <= age26self) & !is.na(Y26SDQcemo1_dropped) ~ Y26SDQcemo1_dropped,
        TRUE ~ NA_real_
      ),
      TRUE ~ NA_real_
    ),
    # Standardise (z-score): mean = 0, SD = 1, NAs preserved
    postnatalemotional26_self = as.numeric(scale(postnatalemotional26_self))
  )

describe(data$postnatalemotional26_self) 



# We also then need to create a column for pre-child mental health 

data <- data %>%
  mutate(
    prechildemotional26_self = case_when(
      Havechildbywave26 == 1 ~ case_when(
        # Keep replacing to the earliest pre-birth time-point if there is one
        (ageatfirstbirth > age16self) & !is.na(Y16SDQcemo1) ~ Y16SDQcemo1,
        (ageatfirstbirth > age21self) & !is.na(Y21SDQcemo1) ~ Y21SDQcemo1,
        (ageatfirstbirth > age26self) & !is.na(Y26SDQcemo1) ~ Y26SDQcemo1,
        TRUE ~ NA_real_
      ),
      TRUE ~ NA_real_
    ),
    # Standardise (z-score): mean = 0, SD = 1, NAs preserved
    prechildemotional26_self = as.numeric(scale(prechildemotional26_self))
  )

describe(data$prechildemotional26_self)



# Repeat for externalising -----

# Filling in postnatal conduct ----
data <- data %>%
  mutate(
    postnatalconduct26_self = case_when(
      Havechildbywave26 == 1 ~ case_when(
        ageatfirstbirth <= age16self & !is.na(Y16SDQcconduct1_dropped) ~ Y16SDQcconduct1_dropped,
        ageatfirstbirth <= age21self & !is.na(Y21SDQcconduct1_dropped) ~ Y21SDQcconduct1_dropped,
        ageatfirstbirth <= age26self & !is.na(Y26SDQcconduct1_dropped) ~ Y26SDQcconduct1_dropped,
        TRUE ~ NA_real_
      ),
      TRUE ~ NA_real_
    ),
    # Standardise (z-score): mean = 0, SD = 1, NAs preserved
    postnatalconduct26_self = as.numeric(scale(postnatalconduct26_self))
  )

describe(data$postnatalconduct26_self)


# Filling in prechild conduct ----
data <- data %>%
  mutate(
    prechildconduct26_self = case_when(
      Havechildbywave26 == 1 ~ case_when(
        # Earliest pre-birth time-point
        ageatfirstbirth > age16self & !is.na(Y16SDQcconduct1) ~ Y16SDQcconduct1,
        ageatfirstbirth > age21self & !is.na(Y21SDQcconduct1) ~ Y21SDQcconduct1,
        ageatfirstbirth > age26self & !is.na(Y26SDQcconduct1) ~ Y26SDQcconduct1,
        TRUE ~ NA_real_
      ),
      TRUE ~ NA_real_
    ),
    # Standardise (z-score): mean = 0, SD = 1, NAs preserved
    prechildconduct26_self = as.numeric(scale(prechildconduct26_self))
  )

describe(data$prechildconduct26_self)


#----------------------------------------------
# Within-person T-test 
#----------------------------------------------

emo_paired <- data %>%
  dplyr::filter(
    complete.cases(
      prechildemotional26_self,
      postnatalemotional26_self
    )
  )

conduct_paired <- data %>%
  dplyr::filter(
    complete.cases(
      prechildconduct26_self,
      postnatalconduct26_self
    )
  )


t_test_result_SDQemo <- t.test(
  emo_paired$postnatalemotional26_self,
  emo_paired$prechildemotional26_self,
  paired = TRUE
)
t_test_result_SDQemo

t_test_result_SDQconduct <- t.test(
  conduct_paired$postnatalconduct26_self,
  conduct_paired$prechildconduct26_self,
  paired = TRUE
)

t_test_result_SDQconduct


# ---- Calculate Cohen's d for paired samples ----
d_paired_emo <- cohens_d(
  emo_paired$postnatalemotional26_self,
  emo_paired$prechildemotional26_self,
  paired = TRUE
)
d_paired_emo

d_paired_conduct <- cohens_d(
  conduct_paired$postnatalconduct26_self,
  conduct_paired$prechildconduct26_self,
  paired = TRUE
)
d_paired_conduct

# ---- Extract key stats into a summary table ----
t_test_summary <- tibble::tibble(
  Comparison = c("SDQ Emotional", "SDQ Conduct"),
  
  Mean_post = c(
    mean(emo_paired$postnatalemotional26_self, na.rm = TRUE),
    mean(conduct_paired$postnatalconduct26_self, na.rm = TRUE)
  ),
  
  Mean_pre = c(
    mean(emo_paired$prechildemotional26_self, na.rm = TRUE),
    mean(conduct_paired$prechildconduct26_self, na.rm = TRUE)
  ),
  
  t_value = c(
    unname(t_test_result_SDQemo$statistic),
    unname(t_test_result_SDQconduct$statistic)
  ),
  
  df = c(
    unname(t_test_result_SDQemo$parameter),
    unname(t_test_result_SDQconduct$parameter)
  ),
  
  p_value = c(
    t_test_result_SDQemo$p.value,
    t_test_result_SDQconduct$p.value
  ),
  
  conf_low = c(
    t_test_result_SDQemo$conf.int[1],
    t_test_result_SDQconduct$conf.int[1]
  ),
  
  conf_high = c(
    t_test_result_SDQemo$conf.int[2],
    t_test_result_SDQconduct$conf.int[2]
  ),
  
  cohens_d = c(
    d_paired_emo$Cohens_d,
    d_paired_conduct$Cohens_d
  ),
  
  d_CI_low = c(
    d_paired_emo$CI_low,
    d_paired_conduct$CI_low
  ),
  
  d_CI_high = c(
    d_paired_emo$CI_high,
    d_paired_conduct$CI_high
  ),
  
  N = c(
    nrow(emo_paired),
    nrow(conduct_paired)
  )
)
t_test_summary

# ---- Round for neatness ----
t_test_summary <- t_test_summary %>%
  mutate(across(where(is.numeric), ~round(., 3)))

# ---- Save to Excel ----
write.xlsx(t_test_summary, "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim4-Postnatalmentalhealth/WithinIndividual-Postnatal-Ttest_results_mentalhealth.xlsx")


#---------------------------------------------------------------------------------------------------
# 2. Between and within using linear models 
#---------------------------------------------------------------------------------------------------

# ============================================================================
# Design 1: Between-individuals (Y26 SDQ ~ havechild)
# Equivalent to Welch's t-test but in regression form
# ============================================================================

lm_between_emo <- lmer(Y26SDQcemo1 ~ Havechildbywave26 + Emointerceptself + Emoslopeself + (1 | randomfamid), 
                     data = emo_between)
summary(lm_between_emo)
confint(lm_between_emo)


lm_between_conduct <- lmer(Y26SDQcconduct1 ~ Havechildbywave26 + Extinterceptself + Extslopeself + (1 | randomfamid), data = conduct_between)
summary(lm_between_conduct)
confint(lm_between_conduct)

describe(emo_paired$Childtime_elapsedQtoAgeatfirstbirth)

# ============================================================================
# Design 2: Within-individuals (diff score ~ 1)
# Regressing the diff score on an intercept only tests whether the mean diff = 0,
# Basically t-test of pre vs. post-parenthood score
# Test whether the mean of the difference score is zero
# which is exactly the paired t-test.
# ============================================================================
# Emotional
lm_within_emo <- lmer(
  I(postnatalemotional26_self - prechildemotional26_self) ~ 
    Childtime_elapsedQtoAgeatfirstbirth  + (1 | randomfamid),
  data = emo_paired
)
summary(lm_within_emo)
confint(lm_within_emo)

# Conduct
lm_within_conduct <- lmer(
  I(postnatalconduct26_self - prechildconduct26_self)  ~ Havechildbywave26 +
    Childtime_elapsedQtoAgeatfirstbirth +  (1 | randomfamid),
  data = conduct_paired
)
summary(lm_within_conduct)
confint(lm_within_conduct)

# ============================================================================
# Extract and save results from all four models
# ============================================================================

# Helper function: extract all coefficients from a model into a tidy tibble
extract_all_terms <- function(model, design_label, outcome_label) {
  tidy_out <- broom::tidy(model, conf.int = TRUE)
  tidy_out %>%
    transmute(
      Design    = design_label,
      Outcome   = outcome_label,
      Predictor = term,
      Estimate  = estimate,
      SE        = std.error,
      conf_low  = conf.low,
      conf_high = conf.high,
      t_value   = statistic,
      p_value   = p.value
    ) %>%
    mutate(N = nobs(model))
}


# ---- Build the unified summary ----
unified_summary <- bind_rows(
  extract_all_terms(lm_between_emo,     "Between-individuals", "SDQ Emotional"),
  extract_all_terms(lm_between_conduct, "Between-individuals", "SDQ Conduct"),
  extract_all_terms(lm_within_emo,      "Within-individuals",  "SDQ Emotional"),
  extract_all_terms(lm_within_conduct,  "Within-individuals",  "SDQ Conduct")
) %>%
  mutate(across(where(is.numeric), ~round(., 3)))

unified_summary


# ---- Save to Excel ----
write.xlsx(
  unified_summary,
  "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim4-Postnatalmentalhealth/UnifiedRegression_Between_Within_results.xlsx"
)



#---------------------------------------------------------------------------------------------------
#3.CO-TWIN CONTROL
# Between-individual design: whether the difference in mental health post-child survive control for shared genetics and environment
#---------------------------------------------------------------------------------------------------

#Count number of MZ/DZ twins Havechildbywave26
#Summarize concordant vs. discordant pairs for whole cohort

# ---- Identify concordance status per family ----
datapostnatal26 <- data %>%
  filter(!is.na(Havechildbywave26)) %>%
  group_by(randomfamid) %>%
  mutate(
    pair_size = n(),
    Havechildbywave26_sum = sum(Havechildbywave26, na.rm = TRUE)
  ) %>%
  mutate(
    concordance_status26 = case_when(
      zygos == 1 & Havechildbywave26_sum == 0 ~ "MZ concordant (Both with no child)",
      zygos == 2 & Havechildbywave26_sum == 0 ~ "DZ concordant (Both with no child)",
      zygos == 1 & Havechildbywave26_sum == 2 ~ "MZ concordant (Both with child)",
      zygos == 2 & Havechildbywave26_sum == 2 ~ "DZ concordant (Both with child)",
      zygos == 1 & Havechildbywave26_sum == 1 ~ "MZ discordant",
      zygos == 2 & Havechildbywave26_sum == 1 ~ "DZ discordant",
      TRUE ~ NA_character_
    )
  ) %>%
  ungroup()

table(datapostnatal26$concordance_status26)


# ---- Keep only complete discordant pairs (must have exactly 2 twins in the family) ----
discordant_all <- datapostnatal26 %>%
  filter(concordance_status26 %in% c("MZ discordant", "DZ discordant"),
         pair_size == 2) %>%
  mutate(zygos_factor = factor(zygos, labels = c("MZ", "DZ")))


# ---- Reshape from long to wide: one row per pair ----
# Each pair becomes one row with separate columns for the twin with a child (_child)
# and the co-twin without a child (_nochild)

discordant_paired <- discordant_all %>%
  dplyr::select(randomfamid, zygos_factor, Havechildbywave26,
                Y26SDQcemo1, Y26SDQcconduct1) %>%
  mutate(child_status = ifelse(Havechildbywave26 == 1, "child", "nochild")) %>%
  dplyr::select(-Havechildbywave26) %>%
  pivot_wider(
    id_cols = c(randomfamid, zygos_factor),
    names_from = child_status,
    values_from = c(Y26SDQcemo1, Y26SDQcconduct1)
  )


# Sanity check
names(discordant_paired)
head(discordant_paired)
nrow(discordant_paired)                # total discordant pairs
table(discordant_paired$zygos_factor)  # MZ vs DZ discordant pair counts


# ---- Filter to pairs with complete data for each outcome ----
disc_emo <- discordant_paired %>%
  dplyr::filter(!is.na(Y26SDQcemo1_child), !is.na(Y26SDQcemo1_nochild))

disc_conduct <- discordant_paired %>%
  dplyr::filter(!is.na(Y26SDQcconduct1_child), !is.na(Y26SDQcconduct1_nochild))


# ============================================================================
# T-test first
# Using all discordant pairs (MZ + DZ combined)
# ============================================================================

# ---- Paired t-tests ----
t_test_disc_emo <- t.test(
  disc_emo$Y26SDQcemo1_child,
  disc_emo$Y26SDQcemo1_nochild,
  paired = TRUE
)
t_test_disc_emo

t_test_disc_conduct <- t.test(
  disc_conduct$Y26SDQcconduct1_child,
  disc_conduct$Y26SDQcconduct1_nochild,
  paired = TRUE
)
t_test_disc_conduct


# ---- Paired Cohen's d ----
d_disc_emo <- cohens_d(
  disc_emo$Y26SDQcemo1_child,
  disc_emo$Y26SDQcemo1_nochild,
  paired = TRUE
)
d_disc_emo

d_disc_conduct <- cohens_d(
  disc_conduct$Y26SDQcconduct1_child,
  disc_conduct$Y26SDQcconduct1_nochild,
  paired = TRUE
)
d_disc_conduct


# ============================================================================
# Using only MZ discordant pairs only (strongest genetic control)
# ============================================================================

disc_emo_MZ <- disc_emo %>% dplyr::filter(zygos_factor == "MZ")
disc_conduct_MZ <- disc_conduct %>% dplyr::filter(zygos_factor == "MZ")

# ---- Paired t-tests (MZ only) ----
t_test_MZ_emo <- t.test(
  disc_emo_MZ$Y26SDQcemo1_child,
  disc_emo_MZ$Y26SDQcemo1_nochild,
  paired = TRUE
)
t_test_MZ_emo

t_test_MZ_conduct <- t.test(
  disc_conduct_MZ$Y26SDQcconduct1_child,
  disc_conduct_MZ$Y26SDQcconduct1_nochild,
  paired = TRUE
)
t_test_MZ_conduct


# ---- Paired Cohen's d (MZ only) ----
d_MZ_emo <- cohens_d(
  disc_emo_MZ$Y26SDQcemo1_child,
  disc_emo_MZ$Y26SDQcemo1_nochild,
  paired = TRUE
)
d_MZ_emo

d_MZ_conduct <- cohens_d(
  disc_conduct_MZ$Y26SDQcconduct1_child,
  disc_conduct_MZ$Y26SDQcconduct1_nochild,
  paired = TRUE
)
d_MZ_conduct


# ============================================================================
# Build summary table
# ============================================================================

cotwin_summary <- tibble::tibble(
  Sample = c("All discordant", "All discordant",
             "MZ discordant only", "MZ discordant only"),
  
  Comparison = c("SDQ Emotional", "SDQ Conduct",
                 "SDQ Emotional", "SDQ Conduct"),
  
  Mean_child = c(
    mean(disc_emo$Y26SDQcemo1_child, na.rm = TRUE),
    mean(disc_conduct$Y26SDQcconduct1_child, na.rm = TRUE),
    mean(disc_emo_MZ$Y26SDQcemo1_child, na.rm = TRUE),
    mean(disc_conduct_MZ$Y26SDQcconduct1_child, na.rm = TRUE)
  ),
  
  Mean_nochild = c(
    mean(disc_emo$Y26SDQcemo1_nochild, na.rm = TRUE),
    mean(disc_conduct$Y26SDQcconduct1_nochild, na.rm = TRUE),
    mean(disc_emo_MZ$Y26SDQcemo1_nochild, na.rm = TRUE),
    mean(disc_conduct_MZ$Y26SDQcconduct1_nochild, na.rm = TRUE)
  ),
  
  Mean_diff = Mean_child - Mean_nochild,
  
  t_value = c(
    unname(t_test_disc_emo$statistic),
    unname(t_test_disc_conduct$statistic),
    unname(t_test_MZ_emo$statistic),
    unname(t_test_MZ_conduct$statistic)
  ),
  
  df = c(
    unname(t_test_disc_emo$parameter),
    unname(t_test_disc_conduct$parameter),
    unname(t_test_MZ_emo$parameter),
    unname(t_test_MZ_conduct$parameter)
  ),
  
  p_value = c(
    t_test_disc_emo$p.value,
    t_test_disc_conduct$p.value,
    t_test_MZ_emo$p.value,
    t_test_MZ_conduct$p.value
  ),
  
  conf_low = c(
    t_test_disc_emo$conf.int[1],
    t_test_disc_conduct$conf.int[1],
    t_test_MZ_emo$conf.int[1],
    t_test_MZ_conduct$conf.int[1]
  ),
  
  conf_high = c(
    t_test_disc_emo$conf.int[2],
    t_test_disc_conduct$conf.int[2],
    t_test_MZ_emo$conf.int[2],
    t_test_MZ_conduct$conf.int[2]
  ),
  
  cohens_d = c(
    d_disc_emo$Cohens_d,
    d_disc_conduct$Cohens_d,
    d_MZ_emo$Cohens_d,
    d_MZ_conduct$Cohens_d
  ),
  
  d_CI_low = c(
    d_disc_emo$CI_low,
    d_disc_conduct$CI_low,
    d_MZ_emo$CI_low,
    d_MZ_conduct$CI_low
  ),
  
  d_CI_high = c(
    d_disc_emo$CI_high,
    d_disc_conduct$CI_high,
    d_MZ_emo$CI_high,
    d_MZ_conduct$CI_high
  ),
  
  N_pairs = c(
    nrow(disc_emo),
    nrow(disc_conduct),
    nrow(disc_emo_MZ),
    nrow(disc_conduct_MZ)
  )
) %>%
  mutate(across(where(is.numeric), ~round(., 3)))

cotwin_summary


# ---- Save to Excel ----
write.xlsx(
  cotwin_summary,
  "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim4-Postnatalmentalhealth/CoTwinControl-BetweenindvPostnatal-Ttest_results_mentalhealth.xlsx"
)


# ============================================================================
# 3B: As my sample size for discordant sibling pairs are very small (300 pairs) 
# Will try to run a linear mixed effects model 
# ============================================================================


# ============================================================================
# Between-individuals cotwin design: Mixed model on all discordant pairs 
# ============================================================================

# ---- All discordant pairs (MZ + DZ combined) ----
mixed_disc_emo <- lmer(
  Y26SDQcemo1 ~ Havechildbywave26 + (1 | randomfamid),
  data = discordant_all
)
summary(mixed_disc_emo)
confint(mixed_disc_emo, method = "Wald")

mixed_disc_conduct <- lmer(
  Y26SDQcconduct1 ~ Havechildbywave26 + (1 | randomfamid),
  data = discordant_all
)
summary(mixed_disc_conduct)
confint(mixed_disc_conduct, method = "Wald")


# ---- MZ discordant pairs only (strongest genetic control) ----
mixed_MZ_emo <- lmer(
  Y26SDQcemo1 ~ Havechildbywave26 + (1 | randomfamid),
  data = discordant_all %>% filter(zygos_factor == "MZ")
)
summary(mixed_MZ_emo)
confint(mixed_MZ_emo, method = "Wald")

mixed_MZ_conduct <- lmer(
  Y26SDQcconduct1 ~ Havechildbywave26 + (1 | randomfamid),
  data = discordant_all %>% filter(zygos_factor == "MZ")
)
summary(mixed_MZ_conduct)
confint(mixed_MZ_conduct, method = "Wald")



# ============================================================================
#  Within-individual (difference score) co-twin control 
# ============================================================================
# For each discordant pair (one twin with a child by wave 26, one without),
# fill the no-child twin's "prechild" and "postnatal" scores using the same
# measure and time-point that applies to their co-twin (the parent twin),
# then compute difference scores and compare them across twins.
# ----------------------------------------------------------------------------

# ---- 1. Fill postnatal scores for the no-child twin -------------------------
# Use the wave at which the co-twin (parent) has a non-missing "dropped" score

discordant_all <- discordant_all %>%
  group_by(randomfamid) %>%
  mutate(
    # Conduct
    postnatalconduct26_self = case_when(
      Havechildbywave26 == 0 &
        !is.na(Y26SDQcconduct1_dropped[Havechildbywave26 == 1]) ~ Y26SDQcconduct1,
      Havechildbywave26 == 0 &
        !is.na(Y21SDQcconduct1_dropped[Havechildbywave26 == 1]) ~ Y21SDQcconduct1,
      Havechildbywave26 == 0 &
        !is.na(Y16SDQcconduct1_dropped[Havechildbywave26 == 1]) ~ Y16SDQcconduct1,
      TRUE ~ postnatalconduct26_self
    ),
    # Emotional
    postnatalemotional26_self = case_when(
      Havechildbywave26 == 0 &
        !is.na(Y26SDQcemo1_dropped[Havechildbywave26 == 1]) ~ Y26SDQcemo1,
      Havechildbywave26 == 0 &
        !is.na(Y21SDQcemo1_dropped[Havechildbywave26 == 1]) ~ Y21SDQcemo1,
      Havechildbywave26 == 0 &
        !is.na(Y16SDQcemo1_dropped[Havechildbywave26 == 1]) ~ Y16SDQcemo1,
      TRUE ~ postnatalemotional26_self
    )
  ) %>%
  ungroup()

# Sanity checks
describe(discordant_all$postnatalconduct26_self)
describe(discordant_all$postnatalemotional26_self)

discordant_all %>%
  group_by(zygos, Havechildbywave26) %>%
  summarise(
    n = sum(!is.na(postnatalconduct26_self)),
    mean_postnatal_conduct = mean(postnatalconduct26_self, na.rm = TRUE),
    sd_postnatal_conduct   = sd(postnatalconduct26_self, na.rm = TRUE),
    mean_postnatal_emo     = mean(postnatalemotional26_self, na.rm = TRUE),
    sd_postnatal_emo       = sd(postnatalemotional26_self, na.rm = TRUE),
    .groups = "drop"
  )



# ---- 2. Determine the wave in which the parent twin had their child --------
# Then propagate that birth_wave across both twins in the family

discordant_all <- discordant_all %>%
  group_by(randomfamid) %>%
  mutate(
    birth_wave = case_when(
      Havechildbywave26 == 1 & ageatfirstbirth > age26self ~ 26,
      Havechildbywave26 == 1 & ageatfirstbirth > age21self ~ 21,
      Havechildbywave26 == 1 & ageatfirstbirth > age16self ~ 16,
      TRUE ~ NA_real_
    ),
    # Assign the parent twin's birth_wave to both members of the pair
    birth_wave = birth_wave[Havechildbywave26 == 1]
  ) %>%
  ungroup()

describe(discordant_all$birth_wave)


# ---- 3. Fill PRECHILD scores for the no-child twin -------------------------
# Use the wave BEFORE the parent's birth_wave

discordant_all <- discordant_all %>%
  mutate(
    prechildconduct26_self = case_when(
      Havechildbywave26 == 0 & is.na(prechildconduct26_self) & birth_wave == 16 ~ Y16SDQcconduct1,
      Havechildbywave26 == 0 & is.na(prechildconduct26_self) & birth_wave == 21 ~ Y21SDQcconduct1,
      Havechildbywave26 == 0 & is.na(prechildconduct26_self) & birth_wave == 26 ~ Y26SDQcconduct1,
      TRUE ~ prechildconduct26_self
    ),
    prechildemotional26_self = case_when(
      Havechildbywave26 == 0 & is.na(prechildemotional26_self) & birth_wave == 16 ~ Y16SDQcemo1,
      Havechildbywave26 == 0 & is.na(prechildemotional26_self) & birth_wave == 21 ~ Y21SDQcemo1,
      Havechildbywave26 == 0 & is.na(prechildemotional26_self) & birth_wave == 26 ~ Y26SDQcemo1,
      TRUE ~ prechildemotional26_self
    )
  )

# Sanity checks
discordant_all %>%
  group_by(zygos, Havechildbywave26) %>%
  summarise(
    n_conduct              = sum(!is.na(prechildconduct26_self)),
    mean_prechild_conduct  = mean(prechildconduct26_self, na.rm = TRUE),
    sd_prechild_conduct    = sd(prechildconduct26_self, na.rm = TRUE),
    n_emo                  = sum(!is.na(prechildemotional26_self)),
    mean_prechild_emo      = mean(prechildemotional26_self, na.rm = TRUE),
    sd_prechild_emo        = sd(prechildemotional26_self, na.rm = TRUE),
    .groups = "drop"
  )


# ---- 4. Compute within-individual difference scores ------------------------

discordant_all <- discordant_all %>%
  mutate(
    conduct_diff = postnatalconduct26_self  - prechildconduct26_self,
    emo_diff     = postnatalemotional26_self - prechildemotional26_self
  )

# Sanity check
discordant_all %>%
  group_by(zygos, Havechildbywave26) %>%
  summarise(
    n_conduct     = sum(!is.na(conduct_diff)),
    mean_conduct  = mean(conduct_diff, na.rm = TRUE),
    sd_conduct    = sd(conduct_diff,   na.rm = TRUE),
    n_emo         = sum(!is.na(emo_diff)),
    mean_emo      = mean(emo_diff, na.rm = TRUE),
    sd_emo        = sd(emo_diff,   na.rm = TRUE),
    .groups = "drop"
  )


#---------------------------------------------------------------------------------------------------
# Co-twin control design - Mixed effects models on DIFFERENCE SCORES
# Outcome: within-individual change (postnatal - prechild) in SDQ scores
#---------------------------------------------------------------------------------------------------

# To include time-elapsed we need to fill in for the non-parent twin as well
# Clear and rebuild
child_wave_info <- list(
  list(age_var = "age16self", sdq_vars = c("Y16SDQcemo1", "Y16SDQcconduct1")),
  list(age_var = "age21self", sdq_vars = c("Y21SDQcemo1", "Y21SDQcconduct1")),
  list(age_var = "age26self", sdq_vars = c("Y26SDQcemo1", "Y26SDQcconduct1"))
)

discordant_all$Childtime_elapsedQtoAgeatfirstbirth <- NA_real_

# Get pair reference age
discordant_all <- discordant_all %>%
  group_by(randomfamid) %>%
  mutate(ref_ageatfirstbirth = ageatfirstbirth[Havechildbywave26 == 1][1]) %>%
  ungroup()

# Fill for BOTH parents and co-twins using the pair's reference age
for (info in child_wave_info) {
  age_col <- info$age_var
  sdq_cols <- info$sdq_vars
  
  discordant_all <- discordant_all %>%
    mutate(
      Childtime_elapsedQtoAgeatfirstbirth = if_else(
        is.na(Childtime_elapsedQtoAgeatfirstbirth) &
          rowSums(!is.na(across(all_of(sdq_cols)))) > 0 &
          !is.na(.data[[age_col]]),
        as.numeric(ref_ageatfirstbirth - .data[[age_col]]),
        as.numeric(Childtime_elapsedQtoAgeatfirstbirth)
      )
    )
}

# Then standardise
discordant_all$Childtime_elapsedQtoAgeatfirstbirth <- 
  as.numeric(scale(discordant_all$Childtime_elapsedQtoAgeatfirstbirth))


# ---- All discordant pairs (MZ + DZ combined) ----
mixed_disc_emo_diff <- lmer(
  emo_diff ~ Havechildbywave26  + Childtime_elapsedQtoAgeatfirstbirth + (1 | randomfamid),
  data = discordant_all
)
summary(mixed_disc_emo_diff)
confint(mixed_disc_emo_diff, method = "Wald")

mixed_disc_conduct_diff <- lmer(
  conduct_diff ~ Havechildbywave26 + Childtime_elapsedQtoAgeatfirstbirth +(1 | randomfamid),
  data = discordant_all
)
summary(mixed_disc_conduct_diff)
confint(mixed_disc_conduct_diff, method = "Wald")


# ---- MZ discordant pairs only (strongest genetic control) ----
mixed_MZ_emo_diff <- lmer(
  emo_diff ~ Havechildbywave26 + (1 | randomfamid),
  data = discordant_all %>% filter(zygos_factor == "MZ")
)
summary(mixed_MZ_emo_diff)
confint(mixed_MZ_emo_diff, method = "Wald")

mixed_MZ_conduct_diff <- lmer(
  conduct_diff ~ Havechildbywave26 + (1 | randomfamid),
  data = discordant_all %>% filter(zygos_factor == "MZ")
)
summary(mixed_MZ_conduct_diff)
confint(mixed_MZ_conduct_diff, method = "Wald")


# ---- Test whether the effect differs between MZ and DZ pairs ----
mixed_zyg_emo_diff <- lmer(
  emo_diff ~ Havechildbywave26 * zygos_factor + (1 | randomfamid),
  data = discordant_all
)
summary(mixed_zyg_emo_diff)   # interaction term = MZ vs DZ effect difference

mixed_zyg_conduct_diff <- lmer(
  conduct_diff ~ Havechildbywave26 * zygos_factor + (1 | randomfamid),
  data = discordant_all
)
summary(mixed_zyg_conduct_diff)

# ============================================================================
# Build a tidy summary table (Approach 1)
# ============================================================================

extract_lmer <- function(model, outcome, sample) {
  tidy_out <- broom.mixed::tidy(model, effects = "fixed", conf.int = TRUE)
  row <- tidy_out %>% filter(term == "Havechildbywave26")
  tibble::tibble(
    Sample     = sample,
    Comparison = outcome,
    Estimate   = row$estimate,
    SE         = row$std.error,
    conf_low   = row$conf.low,
    conf_high  = row$conf.high,
    t_value    = row$statistic,
    df         = row$df,
    p_value    = row$p.value,
    N_twins    = nobs(model),
    N_families = ngrps(model)
  )
}

cotwin_diff_mixed_summary <- bind_rows(
  extract_lmer(mixed_disc_emo_diff,     "SDQ Emotional (diff)", "All discordant"),
  extract_lmer(mixed_disc_conduct_diff, "SDQ Conduct (diff)",   "All discordant"),
  extract_lmer(mixed_MZ_emo_diff,       "SDQ Emotional (diff)", "MZ discordant only"),
  extract_lmer(mixed_MZ_conduct_diff,   "SDQ Conduct (diff)",   "MZ discordant only")
) %>%
  mutate(across(where(is.numeric), ~round(., 3)))

cotwin_diff_mixed_summary


# ---- Save to Excel ----
write.xlsx(
  cotwin_diff_mixed_summary,
  "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim4-Postnatalmentalhealth/CoTwinControl-WithinindvPostnatal-DiffScore-MixedModel_results.xlsx"
)

# Plotting forest plots — simplified (no MZ-only)

# ============================================================================
# Extract effects from all models
# ============================================================================
extract_main <- function(model, term_name, design_label, outcome_label) {
  if (inherits(model, "lm")) {
    tidy_out <- broom::tidy(model, conf.int = TRUE)
  } else {
    tidy_out <- broom.mixed::tidy(model, effects = "fixed", conf.int = TRUE)
  }
  
  row <- tidy_out %>% filter(term == term_name)
  
  tibble::tibble(
    Design    = design_label,
    Outcome   = outcome_label,
    Estimate  = row$estimate,
    SE        = row$std.error,
    conf_low  = row$conf.low,
    conf_high = row$conf.high,
    t_value   = row$statistic,
    p_value   = row$p.value,
    N         = nobs(model)
  )
}
forest_data <- bind_rows(
  # ---- Between-individuals analyses ----
  extract_main(lm_between_emo,        "Havechildbywave26", "Between-individuals",              "Emotional problems"),
  extract_main(lm_between_conduct,    "Havechildbywave26", "Between-individuals",              "Conduct problems"),
  
  extract_main(mixed_disc_emo,        "Havechildbywave26", "Co-twin between (discordant pairs)", "Emotional problems"),
  extract_main(mixed_disc_conduct,    "Havechildbywave26", "Co-twin between (discordant pairs)", "Conduct problems"),
  
  # ---- Within-individuals analyses ----
  extract_main(lm_within_emo,         "(Intercept)",       "Within-individuals",                 "Emotional problems"),
  extract_main(lm_within_conduct,     "(Intercept)",       "Within-individuals",                 "Conduct problems"),
  
  extract_main(mixed_disc_emo_diff,   "Havechildbywave26", "Co-twin within (discordant pairs)",  "Emotional problems"),
  extract_main(mixed_disc_conduct_diff,"Havechildbywave26","Co-twin within (discordant pairs)",  "Conduct problems")
)


forest_data <- forest_data %>%
  mutate(
    Outcome = recode(Outcome,
                     "Emotional problems" = "Emotional symptoms",
                     "Conduct problems"   = "Conduct symptoms"
    )
  )

forest_data <- forest_data %>%
  mutate(
    Analysis_type = case_when(
      Design %in% c("Between-individuals",
                    "Co-twin between (discordant pairs)") ~ "Between-individuals",
      Design %in% c("Within-individuals",
                    "Co-twin within (discordant pairs)") ~ "Within-individuals"
    ),
    Design = case_when(
      Design %in% c("Between-individuals", "Within-individuals") ~ "Full sample",
      Design %in% c("Co-twin between (discordant pairs)",
                    "Co-twin within (discordant pairs)") ~ "Co-twin control"
    ),
    Design = factor(Design, levels = c(
      "Full sample",
      "Co-twin control"
    )),
    Outcome = factor(Outcome, levels = c("Emotional symptoms", "Conduct symptoms")),
    Analysis_type = factor(Analysis_type,
                           levels = c("Between-individuals", "Within-individuals")),
    sig = ifelse(p_value < 0.05, "Significant", "Non-significant")
  )

# Check if within-indv est for emotional symptoms genuinely differ 
# ============================================================================
# Test whether between- and within-individual estimates genuinely differ
# (discordant twin-pairs, emotional symptoms)
# ============================================================================

compare_estimates <- function(dat, design, outcome) {
  b <- dat %>% filter(Design == design, Outcome == outcome,
                      Analysis_type == "Between-individuals")
  w <- dat %>% filter(Design == design, Outcome == outcome,
                      Analysis_type == "Within-individuals")
  
  diff <- b$Estimate - w$Estimate
  se   <- sqrt(b$SE^2 + w$SE^2)
  z    <- diff / se
  
  tibble::tibble(
    Design     = design,
    Outcome    = outcome,
    est_between = b$Estimate,
    est_within  = w$Estimate,
    difference  = diff,
    SE_diff     = se,
    z           = z,
    p_value     = 2 * pnorm(-abs(z))
  )
}

estimate_comparison <- bind_rows(
  compare_estimates(forest_data, "Co-twin control", "Emotional symptoms"),
  compare_estimates(forest_data, "Co-twin control", "Conduct symptoms"),
  compare_estimates(forest_data, "Full sample",           "Emotional symptoms"),
  compare_estimates(forest_data, "Full sample",           "Conduct symptoms")
) %>%
  mutate(across(where(is.numeric), ~round(., 3)))

estimate_comparison


# ============================================================================
# Build the forest plot
# ============================================================================

forest_plot <- ggplot(forest_data,
                      aes(x = Estimate, y = Design, colour = sig)) +
  geom_vline(xintercept = 0, linetype = "dashed",
             colour = "grey40", linewidth = 0.4) +
  geom_errorbarh(aes(xmin = conf_low, xmax = conf_high),
                 height = 0.2, linewidth = 1.3) +
  geom_point(size = 4.5) +
  geom_text(aes(label = paste0("N = ", format(N, big.mark = ","))),
            hjust = -0.15, vjust = -0.9, size = 5, colour = "grey30") +
  facet_grid(Outcome ~ Analysis_type, scales = "free_x", switch = "y") +
  scale_colour_manual(values = c("Significant"     = "steelblue",
                                 "Non-significant" = "grey60")) +
  labs(
    x = "Standardised estimate (95% CI)",
    y = NULL,
    title = "Effect of Entering Parenthood on Mental Health Symptoms"
  ) +
  theme_classic(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold", size = 19, hjust = 0.5),
    plot.subtitle    = element_text(size = 13, colour = "grey30", hjust = 0.5,
                                    margin = margin(b = 14)),
    plot.caption     = element_text(size = 12, colour = "grey40", hjust = 0.5,
                                    margin = margin(t = 10)),
    strip.background = element_rect(fill = "grey90", colour = NA),
    strip.text       = element_text(face = "bold", size = 17),
    strip.placement  = "outside",
    axis.text.y      = element_text(size = 17, colour = "black"),
    axis.text.x      = element_text(size = 17),
    axis.title.x     = element_text(size = 18, margin = margin(t = 8)),
    axis.title.y     = element_text(size = 17),
    panel.spacing    = unit(1.2, "lines"),
    legend.position  = "none",
    plot.margin      = margin(15, 20, 15, 15)
  )

forest_plot


ggsave(
  filename = "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim4-Postnatalmentalhealth/ForestPlot_AllDesigns.png",
  plot     = forest_plot,
  width    = 12,
  height   = 8,
  dpi      = 600
)



#------------------Moderators--------------------------------------------------------------------
#Apart from having a child that reduces mental health, is the magnitude of this difference affected by other environment factors ? 
#We will only include within-indv differences because we do not have CoTEDS data/moderator data for those without child


#Run SEM on loop, Do not include variables from the same questionnaire to reduce colinearality 

# List of the datasets containing difference scores

vars <- c("AQtsBAR01r", "AQtsBAR05r", "AQtsBAR06r", "AQtsBAR08r",
          "AQtsBAR09r", "AQtsBAR12r", "AQtsBAR14r", "AQtsBAR15r",
          "AQtsBAR16r", "AQtsBAR18r", "AQtsBAR19r",
          "AQtsBAR20r", "AQtsBAR22r")

data$AQ_BAR_total <- rowSums(data[, vars], na.rm = TRUE)

data$AQ_BAR_total_reversed_z <- scale(data$AQ_BAR_total)
data$AQ_BAR_total_reversed_z <- as.numeric(scale(data$AQ_BAR_total))

describe(data$AQ_BAR_total_reversed_z)
describe(data$PatnerHostilityTot)

data_list <- list(
  data = data
)

# List of dependent variables (DVs) to use in the loop
dv_list <- c( "postnatalemotional26_self", "postnatalconduct26_self")

# List of independent variables (IVs) - these are the same across all models
iv_list <- c( "prechildemotional26_self", "prechildconduct26_self", "AQ_BAR_total_reversed_z", "FinancialStrain", "ICQfussyTotal", "AQthHOUDENr", "sex1")

# Initialize an empty data frame to store results
model_summary_data <- data.frame(
  Model = character(),
  DV = character(),
  IV = character(),
  Estimate = numeric(),
  Std_Error = numeric(),
  CI_Lower = numeric(),
  CI_Upper = numeric(),
  p_value = numeric(),
  stringsAsFactors = FALSE
)

# Loop through each DV, IV, and dataset to run univariate regression
for (dv in dv_list) {
  for (iv in iv_list) {
    for (data_name in names(data_list)) {
      data <- data_list[[data_name]]  # Current dataframe
      
      # Check if both DV and IV exist in the current dataframe
      if (dv %in% names(data) && iv %in% names(data)) {
        
        # Create formula string for univariate regression
        formula_str <- paste(dv, "~", iv)
        formula <- as.formula(formula_str)
        
        # Run the regression model
        model <- lm(formula, data = data)
        
        # Get model coefficients
        coefs <- summary(model)$coefficients
        ci <- confint(model)
        
        # Only extract the IV row (skip intercept)
        if (iv %in% rownames(coefs)) {
          estimate <- coefs[iv, "Estimate"]
          std_error <- coefs[iv, "Std. Error"]
          p_value <- coefs[iv, "Pr(>|t|)"]
          ci_lower <- ci[iv, 1]
          ci_upper <- ci[iv, 2]
          
          # Store results
          model_summary_data <- rbind(model_summary_data, data.frame(
            Model = paste(data_name, dv, iv, sep = "_"),
            DV = dv,
            IV = iv,
            Estimate = estimate,
            Std_Error = std_error,
            CI_Lower = ci_lower,
            CI_Upper = ci_upper,
            p_value = p_value
          ))
        }
      } else {
        print(paste("Variable", dv, "or", iv, "not found in", data_name))
      }
    }
  }
}

model_summary_data$FDR_p_value <- p.adjust(model_summary_data$p_value, method = "fdr")


# Save results
write.xlsx(model_summary_data, "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim4-Postnatalmentalhealth/Postnatal_ModeratorsUnivariate_230726.xlsx", rowNames = FALSE)


table(data$sex1)
# GG plot the standardised betas------

plot_df <- model_summary_data


# Rename predictors for plotting
plot_df$IV <- recode(plot_df$IV,
                     ICQfussyTotal = "Infant Fussiness",
                     prechildconduct26_self = "Pre-child Conduct Intercept",
                     prechildemotional26_self= "Pre-child Emotional Intercept",
                     sex1  = "Parent Sex",
                     AQ_BAR_total_reversed_z= "Partner Hostility",
                     FinancialStrain = "Financial Strain",
                     AQthHOUDENr = "Household Density"
                     
)


# Mark FDR significant results
plot_df$SigLabel <- ifelse(plot_df$FDR_p_value < 0.05, "*", "")


# I want the Ns
# Save Ns
Ns <- sapply(c("EPDSTotal",
               "postnatalconduct26_self",
               "postnatalemotional26_self"),
             function(v) sum(!is.na(data[[v]])))
Ns

# Clean DV names
plot_df$DV <- recode(plot_df$DV,
                     postnatalconduct26_self = "Post-Child SDQ Conduct\n(N = 899)",
                     postnatalemotional26_self= "Post-Child SDQ Emotional\n(N = 899)")

# Order predictors nicely
plot_df$IV <- factor(plot_df$IV,
                     levels = rev(unique(plot_df$IV)))

describe(datapostnatal26$postnatalconduct26_self)

# Run GGplot
# Clean DV names with N
plot_df$DV <- recode(plot_df$DV,
                     postnatalconduct26_self = "Post-Child SDQ Conduct (N = 899)",
                     postnatalemotional26_self = "Post-Child SDQ Emotional (N = 899)")

p <- ggplot(plot_df,
            aes(x = Estimate, y = IV)) +
  geom_errorbarh(aes(xmin = CI_Lower, xmax = CI_Upper),
                 height = 0.2, colour = "steelblue", size = 1.5) +
  geom_point(colour = "steelblue", size = 3.5) +
  geom_text(aes(x = CI_Upper, label = SigLabel), 
            nudge_x = 0.02, size = 10, vjust = 0.5) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "gray31") +
  facet_wrap(~DV, scales = "free_x") +
  labs(
    title = "Contextual and Individual Factors on Post-Parenthood Mental Health Symptoms",  
    x = "Standardised estimate (95% CI)", y = NULL) +
  theme_classic(base_size = 13) +
  theme(
    plot.title = element_text(size = 24, face = "bold", hjust = 0.5),
    panel.background = element_rect(fill = "white", colour = NA),
    panel.grid.major = element_line(colour = "white", size = 0.6),
    panel.grid.minor = element_line(colour = "white", size = 0.3),
    strip.background = element_rect(fill = "grey90", colour = NA),
    strip.text = element_text(face = "bold", size = 20, lineheight = 0.9, colour = "black"),
    panel.spacing = unit(1.0, "lines"),
    axis.title.x = element_text(size = 22),
    axis.text.x = element_text(size = 19),
    axis.text.y = element_text(size = 21)
  )

# Export as PNG
ggsave(
  filename = "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim4-Postnatalmentalhealth/Moderators_Plot.png",
  plot = p,
  width = 17,     # width in inches
  height = 10,     # height in inches
  dpi = 600       # resolution
)













