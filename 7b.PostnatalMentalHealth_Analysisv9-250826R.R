# -------------------------------------------------------------------------------
# Early parenthood on postnatal Mental health 
# Script 7b = Run postnatal analysis. 
# V4 --> Edited MZ-differences design codes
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
          "FinancialStrain", "ICQfussyTotal", "Y26SDQcconduct1", "Y26SDQcemo1", "EPDSTotal",
          "Extinterceptself", "Emointerceptself", "Extslopeself", "Emoslopeself")

# ---- Put post-child (_dropped) scores on the same scale as the pre-child scores ----
# Script 3 z-scored the pre-child scores within each wave, but the _dropped scores are still raw (0-10).
# Convert them with the SAME wave mean and SD, so that post minus pre = change relative to the cohort.
raw_scores <- read.csv("Datasets/Earlyparenthood-cleaned.csv")   # scores before script 3 scaled them

for (v in c("Y16SDQcemo1", "Y21SDQcemo1", "Y26SDQcemo1",
            "Y16SDQcconduct1", "Y21SDQcconduct1", "Y26SDQcconduct1")) {
  dropped <- paste0(v, "_dropped")
  data[[dropped]] <- (data[[dropped]] - mean(raw_scores[[v]], na.rm = TRUE)) /
    sd(raw_scores[[v]], na.rm = TRUE)
}
rm(raw_scores)

# Keep the wave-standardised Y26 scores for the pre/post scores, 
# because Y26SDQcemo1 and Y26SDQcconduct1 are residualised and re-scaled below
data$Y26SDQcemo1_wave     <- data$Y26SDQcemo1
data$Y26SDQcconduct1_wave <- data$Y26SDQcconduct1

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
# Between-indv: Mental health at wave 26 as an outcome, comparing those with and without children 
# Run for internalising first 
#---------------------------------------------------------------------------------------------------

# ============================================================================
# 1A. Between-individual data: Parents vs Non-parents on Y26 mental health
# ============================================================================

# ---- Filter to complete cases for each outcome ----
# NOTE (16/12/26): Havechildbywave26 == 1 includes people whose first child was born AFTER they
# answered the Y26 questionnaire. Keep non-parents, and parents whose child was already born.
emo_between <- data %>%
  dplyr::filter(!is.na(Y26SDQcemo1), !is.na(Havechildbywave26)) %>%
  dplyr::filter(Havechildbywave26 == 0 | ageatfirstbirth <= age26self)

conduct_between <- data %>%
  dplyr::filter(!is.na(Y26SDQcconduct1), !is.na(Havechildbywave26)) %>%
  dplyr::filter(Havechildbywave26 == 0 | ageatfirstbirth <= age26self)


#---------------------------------------------------------------------------------------------------
# 1B. Create pre- and post-child scores for the within-individual models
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
    )
    # Not z-scored again here: that would set the pre and post means to 0
  )

describe(data$postnatalemotional26_self) 



# We also then need to create a column for pre-child mental health 

data <- data %>%
  mutate(
    prechildemotional26_self = case_when(
      Havechildbywave26 == 1 ~ case_when(
        # NOTE (16/12/26): use the LAST score before the birth (Y21, otherwise Y16). Previously used the earliest.
        # Y26 is not used as a pre-child score because there is no later wave to compare it with.
        (ageatfirstbirth > age21self) & !is.na(Y21SDQcemo1) ~ Y21SDQcemo1,
        (ageatfirstbirth > age16self) & !is.na(Y16SDQcemo1) ~ Y16SDQcemo1,
        TRUE ~ NA_real_
      ),
      TRUE ~ NA_real_
    )
    # Not z-scored again here: that would set the pre and post means to 0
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
    )
    # Not z-scored again here: that would set the pre and post means to 0
  )

describe(data$postnatalconduct26_self)


# Filling in prechild conduct ----
data <- data %>%
  mutate(
    prechildconduct26_self = case_when(
      Havechildbywave26 == 1 ~ case_when(
        # NOTE (16/12/26): use the LAST score before the birth (Y21, otherwise Y16), as for emotional
        ageatfirstbirth > age21self & !is.na(Y21SDQcconduct1) ~ Y21SDQcconduct1,
        ageatfirstbirth > age16self & !is.na(Y16SDQcconduct1) ~ Y16SDQcconduct1,
        TRUE ~ NA_real_
      ),
      TRUE ~ NA_real_
    )
    # Not z-scored again here: that would set the pre and post means to 0
  )

describe(data$prechildconduct26_self)


#----------------------------------------------
# Keep parents with both a pre- and post-child score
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

# NOTE (16/12/26): time elapsed (years from the pre-child score to the birth) is no longer z-scored
# over all parents. It is centred on the parents in each model, so the intercept = the AVERAGE change.
emo_paired <- emo_paired %>%
  mutate(elapsed_centred = Childtime_elapsedQtoAgeatfirstbirth - mean(Childtime_elapsedQtoAgeatfirstbirth, na.rm = TRUE))
conduct_paired <- conduct_paired %>%
  mutate(elapsed_centred = Childtime_elapsedQtoAgeatfirstbirth - mean(Childtime_elapsedQtoAgeatfirstbirth, na.rm = TRUE))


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
    elapsed_centred + (1 | randomfamid),
  data = emo_paired
)
summary(lm_within_emo)
confint(lm_within_emo)

# Conduct
lm_within_conduct <- lmer(
  # Havechildbywave26 removed (16/12/26): everyone in this model is a parent
  I(postnatalconduct26_self - prechildconduct26_self) ~ 
    elapsed_centred + (1 | randomfamid),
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

# NOTE (16/12/26): for the Y26 co-twin comparison, keep only pairs where the twin with a child
# was already a parent at the Y26 questionnaire. The difference-score models still use discordant_all.
discordant_y26 <- discordant_all %>%
  group_by(randomfamid) %>%
  dplyr::filter(any(Havechildbywave26 == 1 & ageatfirstbirth <= age26self, na.rm = TRUE)) %>%
  ungroup()

# NOTE (16/12/26): the Y26 co-twin models now use COMPLETE PAIRS only (both twins have the Y26 score
# and the pre-child intercept and slope), so the parenthood estimate is a within-pair comparison.
# They also adjust for the pre-child intercept and slope, like the full-sample between models.
complete_pairs <- function(d, vars) {
  d %>%
    dplyr::filter(if_all(all_of(vars), ~ !is.na(.x))) %>%
    group_by(randomfamid) %>%
    dplyr::filter(n() == 2) %>%
    ungroup()
}

cotwin_y26_emo     <- complete_pairs(discordant_y26, c("Y26SDQcemo1", "Emointerceptself", "Emoslopeself"))
cotwin_y26_conduct <- complete_pairs(discordant_y26, c("Y26SDQcconduct1", "Extinterceptself", "Extslopeself"))

# Number of complete pairs, by zygosity
table(cotwin_y26_emo$zygos_factor) / 2
table(cotwin_y26_conduct$zygos_factor) / 2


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


# ============================================================================
# 3B: As my sample size for discordant sibling pairs are very small (300 pairs) 
# Will try to run a linear mixed effects model 
# ============================================================================


# ============================================================================
# Between-individuals cotwin design: Mixed model on all discordant pairs 
# ============================================================================

# ---- All discordant pairs (MZ + DZ combined) ----
mixed_disc_emo <- lmer(
  Y26SDQcemo1 ~ Havechildbywave26 + Emointerceptself + Emoslopeself + (1 | randomfamid),
  data = cotwin_y26_emo
)
summary(mixed_disc_emo)
confint(mixed_disc_emo, method = "Wald")

mixed_disc_conduct <- lmer(
  Y26SDQcconduct1 ~ Havechildbywave26 + Extinterceptself + Extslopeself + (1 | randomfamid),
  data = cotwin_y26_conduct
)
summary(mixed_disc_conduct)
confint(mixed_disc_conduct, method = "Wald")


# ---- MZ discordant pairs only (strongest genetic control) ----
mixed_MZ_emo <- lmer(
  Y26SDQcemo1 ~ Havechildbywave26 + Emointerceptself + Emoslopeself + (1 | randomfamid),
  data = cotwin_y26_emo %>% filter(zygos_factor == "MZ")
)
summary(mixed_MZ_emo)
confint(mixed_MZ_emo, method = "Wald")

mixed_MZ_conduct <- lmer(
  Y26SDQcconduct1 ~ Havechildbywave26 + Extinterceptself + Extslopeself + (1 | randomfamid),
  data = cotwin_y26_conduct %>% filter(zygos_factor == "MZ")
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

# NOTE (16/12/26): both twins now use the same two waves, set by the twin with a child:
#   pre  = the last score BEFORE the birth (Y21, otherwise Y16)
#   post = the first score AFTER the birth (Y16, otherwise Y21, otherwise Y26)
# Previously the no-child twin could be measured at different waves from their co-twin.

# ---- 1. Find the pre and post waves used by the twin with a child ----------
discordant_all <- discordant_all %>%
  mutate(
    pre_wave_emo = case_when(
      Havechildbywave26 == 1 & ageatfirstbirth > age21self & !is.na(Y21SDQcemo1) ~ 21,
      Havechildbywave26 == 1 & ageatfirstbirth > age16self & !is.na(Y16SDQcemo1) ~ 16,
      TRUE ~ NA_real_
    ),
    post_wave_emo = case_when(
      Havechildbywave26 == 1 & ageatfirstbirth <= age16self & !is.na(Y16SDQcemo1_dropped) ~ 16,
      Havechildbywave26 == 1 & ageatfirstbirth <= age21self & !is.na(Y21SDQcemo1_dropped) ~ 21,
      Havechildbywave26 == 1 & ageatfirstbirth <= age26self & !is.na(Y26SDQcemo1_dropped) ~ 26,
      TRUE ~ NA_real_
    ),
    pre_wave_conduct = case_when(
      Havechildbywave26 == 1 & ageatfirstbirth > age21self & !is.na(Y21SDQcconduct1) ~ 21,
      Havechildbywave26 == 1 & ageatfirstbirth > age16self & !is.na(Y16SDQcconduct1) ~ 16,
      TRUE ~ NA_real_
    ),
    post_wave_conduct = case_when(
      Havechildbywave26 == 1 & ageatfirstbirth <= age16self & !is.na(Y16SDQcconduct1_dropped) ~ 16,
      Havechildbywave26 == 1 & ageatfirstbirth <= age21self & !is.na(Y21SDQcconduct1_dropped) ~ 21,
      Havechildbywave26 == 1 & ageatfirstbirth <= age26self & !is.na(Y26SDQcconduct1_dropped) ~ 26,
      TRUE ~ NA_real_
    )
  ) %>%
  # Give both twins the waves of the twin with a child
  group_by(randomfamid) %>%
  mutate(across(c(pre_wave_emo, post_wave_emo, pre_wave_conduct, post_wave_conduct),
                ~ .x[Havechildbywave26 == 1][1])) %>%
  ungroup()

table(pre = discordant_all$pre_wave_emo, post = discordant_all$post_wave_emo)


# ---- 2. Fill POSTNATAL scores for the no-child twin ------------------------
discordant_all <- discordant_all %>%
  mutate(
    postnatalemotional26_self = case_when(
      Havechildbywave26 == 1 ~ postnatalemotional26_self,
      post_wave_emo == 16 ~ Y16SDQcemo1,
      post_wave_emo == 21 ~ Y21SDQcemo1,
      post_wave_emo == 26 ~ Y26SDQcemo1_wave,
      TRUE ~ NA_real_
    ),
    postnatalconduct26_self = case_when(
      Havechildbywave26 == 1 ~ postnatalconduct26_self,
      post_wave_conduct == 16 ~ Y16SDQcconduct1,
      post_wave_conduct == 21 ~ Y21SDQcconduct1,
      post_wave_conduct == 26 ~ Y26SDQcconduct1_wave,
      TRUE ~ NA_real_
    )
  )


# ---- 3. Fill PRECHILD scores for the no-child twin -------------------------
discordant_all <- discordant_all %>%
  mutate(
    prechildemotional26_self = case_when(
      Havechildbywave26 == 1 ~ prechildemotional26_self,
      pre_wave_emo == 16 ~ Y16SDQcemo1,
      pre_wave_emo == 21 ~ Y21SDQcemo1,
      TRUE ~ NA_real_
    ),
    prechildconduct26_self = case_when(
      Havechildbywave26 == 1 ~ prechildconduct26_self,
      pre_wave_conduct == 16 ~ Y16SDQcconduct1,
      pre_wave_conduct == 21 ~ Y21SDQcconduct1,
      TRUE ~ NA_real_
    )
  )

# Sanity check
discordant_all %>%
  group_by(zygos, Havechildbywave26) %>%
  summarise(
    n_pre_emo      = sum(!is.na(prechildemotional26_self)),
    n_post_emo     = sum(!is.na(postnatalemotional26_self)),
    n_pre_conduct  = sum(!is.na(prechildconduct26_self)),
    n_post_conduct = sum(!is.na(postnatalconduct26_self)),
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
# NOTE (16/12/26): time from the pre-child questionnaire actually used (pre_wave) to the birth.
# Previously this was based on the earliest wave with a score.
discordant_all <- discordant_all %>%
  group_by(randomfamid) %>%
  mutate(ref_ageatfirstbirth = ageatfirstbirth[Havechildbywave26 == 1][1]) %>%
  ungroup() %>%
  mutate(
    pre_wave_any = coalesce(pre_wave_emo, pre_wave_conduct),
    Childtime_elapsedQtoAgeatfirstbirth = case_when(
      pre_wave_any == 21 ~ as.numeric(ref_ageatfirstbirth - age21self),
      pre_wave_any == 16 ~ as.numeric(ref_ageatfirstbirth - age16self),
      TRUE ~ NA_real_
    )
  )

# NOTE (16/12/26): time elapsed is kept in years for description only. It is not in the co-twin models,
# because both twins in a pair have (almost) the same value, so it cannot explain a difference between them.

# NOTE (16/12/26): the co-twin change models use COMPLETE PAIRS only (both twins have a change score),
# to match the Y26 co-twin models
cotwin_diff_emo     <- complete_pairs(discordant_all, "emo_diff")
cotwin_diff_conduct <- complete_pairs(discordant_all, "conduct_diff")

# Number of complete pairs, by zygosity
table(cotwin_diff_emo$zygos_factor) / 2
table(cotwin_diff_conduct$zygos_factor) / 2


# ---- All discordant pairs (MZ + DZ combined) ----
mixed_disc_emo_diff <- lmer(
  emo_diff ~ Havechildbywave26 + (1 | randomfamid),
  data = cotwin_diff_emo
)
summary(mixed_disc_emo_diff)
confint(mixed_disc_emo_diff, method = "Wald")

mixed_disc_conduct_diff <- lmer(
  conduct_diff ~ Havechildbywave26 + (1 | randomfamid),
  data = cotwin_diff_conduct
)
summary(mixed_disc_conduct_diff)
confint(mixed_disc_conduct_diff, method = "Wald")


# ---- MZ discordant pairs only (strongest genetic control) ----
mixed_MZ_emo_diff <- lmer(
  emo_diff ~ Havechildbywave26 + (1 | randomfamid),
  data = cotwin_diff_emo %>% filter(zygos_factor == "MZ")
)
summary(mixed_MZ_emo_diff)
confint(mixed_MZ_emo_diff, method = "Wald")

mixed_MZ_conduct_diff <- lmer(
  conduct_diff ~ Havechildbywave26 + (1 | randomfamid),
  data = cotwin_diff_conduct %>% filter(zygos_factor == "MZ")
)
summary(mixed_MZ_conduct_diff)
confint(mixed_MZ_conduct_diff, method = "Wald")


# ---- Test whether the effect differs between MZ and DZ pairs ----
mixed_zyg_emo_diff <- lmer(
  emo_diff ~ Havechildbywave26 * zygos_factor + (1 | randomfamid),
  data = cotwin_diff_emo
)
summary(mixed_zyg_emo_diff)   # interaction term = MZ vs DZ effect difference

mixed_zyg_conduct_diff <- lmer(
  conduct_diff ~ Havechildbywave26 * zygos_factor + (1 | randomfamid),
  data = cotwin_diff_conduct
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
        # Cluster-robust SEs, CIs and p-values (twins nested in families)
        vc    <- sandwich::vcovCL(model, cluster = ~ randomfamid)
        coefs <- lmtest::coeftest(model, vcov. = vc)
        ci    <- lmtest::coefci(model, vcov. = vc)
        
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













