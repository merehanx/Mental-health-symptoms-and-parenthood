# --------------------------------------------------------------------------------------------------------------------------------
# Mental health problems and early parenthood
# Script 1.v2 = Full version of "early parenthood" variable --With troubleshooting
# Data file: 697 Meredith Han mental health and early parenthood v8 Aug2026.sav', missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: SDQ and MFQ all ages, Child vs. no child (by wave 21 and 26) and Ageatfirstbirth
# Date: 080726
# Code by: Meredith Han 
# Output: Columns of "withchildbywave21" and withchildbywave26" are coded as 1 =yes, 0=no; -99 = unsure for withchild, -90 =unsure for without child 

# --------------------------------------------------------------------------------------------------------------------------------

setwd("/Users/meredith/Desktop/Early parenthood project/3. Data analysis")

# Clear environment (run this at the start of a session to delete everything in your R environment - this can be useful)
rm(list = ls())

# install and load R packages that you will use this session
library (OpenMx)
library(psych)
library(mvtnorm)
library(foreign)
library(tidyverse)
library (dplyr)
library(lavaan)
library(openxlsx)
library(ggplot2)
library(corrplot)



# 1. Read SPSS data into R -----------------------------------------------------
TEDSdata<- read.spss("/Users/meredith/Desktop/Early parenthood project/3. Data analysis/Datasets/697 Meredith Han mental health and early parenthood v8 Aug2026.sav", to.data.frame = T, use.value.labels = T) # with value labels
#removal of exclusions for analysis
table(TEDSdata$exclude1, TEDSdata$exclude2)
#Use data with only exclusions labelled as 0
TEDSdatacleaned <-subset(TEDSdata, exclude1==0)
TEDSdatacleaned<-subset(TEDSdatacleaned, exclude2==0)
table(TEDSdatacleaned$exclude1, TEDSdatacleaned$exclude2)


# 2. Recode CoTEDS observations -------------------------------------

#Count observations 
TEDSdatacleaned %>% count(cotedschildren) #number of CoTEDS children as per Aug2026 
TEDSdatacleaned %>% count(cotedswave1data) #668 who completed wave1 questionnaire 

#Make a new column with hascotedschild
df <- TEDSdatacleaned 
df$hascotedschild <- ifelse(df$cotedschildren %in% c("1", "2", "3 or more"), 1, 0)
table(df$coteds)

#09/09/26 - Remove participants with ageatfirstbirth =>30
table(df$cotedsagechl)
describe(df$cotedsagechl)
df <- df %>% filter(cotedsagechl < 30 | is.na(cotedsagechl))

#3. Data cleaning and checks for Coddingtons -------------- 
#Coddington lifeevents at 16, 21 and 26 is string - need to decode as numeric
#Question: In the past year, my child/I have experienced getting pregnant or fathering a pregnancy 
#Only at age 21 and 26 do we have the abortion item "In the past year, I have had an abortion"

#Answers with p = positive response to the event, responses with n =negative response to the event 
#Pcbhlfev15n1/2 (age 16 parent, only negatively affected) 
#U2clfev021/2 (age 21 self) (positive + negative, not differentiated)
#Zmhlifev04p1/2 (age 26 self-positive) and zmhlifev04n1/2 (age 26 self-negative)
  
  df <- df %>%
  mutate(Pcbhlfev15n1cat = recode(pcbhlfev15n1,
                                  "happened with major effect" = 1,
                                  "happened with moderate effect" = 1,
                                  "happened but no effect" = 1,
                                  "did not happen" = 0, ))

  df <- df %>%
  mutate(u2clfev021cat = recode(u2clfev021,
                                "yes affected me a lot" = 1,
                                "yes moderately affected me" = 1,
                                "yes mildly affected me" = 1,
                                "yes but did not affect me" = 1,  
                                "no did not happen" = 0, ))

 #Abortion item at 21-self-reported
   df <- df %>%
  mutate(u2clfev101cat = recode(u2clfev101,
                                "yes affected me a lot" = 1,
                                "yes moderately affected me" = 1,
                                "yes mildly affected me" = 1,
                                "yes but did not affect me" =1, 
                                "no did not happen" = 0,
                                
  ))

   df <- df %>%
  mutate(zmhlifev04p1cat = recode(zmhlifev04p1,
                                  "yes, very positive effects" = 1,
                                  "yes, somewhat positive effects" = 1,
                                  "yes but no positive effect" = 1,
                                  "no, did not happen" = 0,
  ))


   df <- df %>%
  mutate(zmhlifev04n1cat = recode(zmhlifev04n1,
                                  "yes, very negative effects" = 1,
                                  "yes, somewhat negative effects" = 1,
                                  "yes, but no negative effect" = 1,
                                  "no, did not happen" = 0,
  ))

#Abortion self-reported
   df <- df %>%
  mutate(zmhlifev16n1cat = recode(zmhlifev16n1,
                                  "yes, very negative effects" = 1,
                                  "yes, somewhat negative effects" = 1,
                                  "yes, but no negative effect" = 1,
                                  "no, did not happen" = 0,
  ))


#Check and make sure the categories match up to the strings
  #table(df$pcbhlfev15n1)
  #table(df$Pcbhlfev15n1cat)
  #table(df$u2clfev021cat)
  #table(data$u2clfev021)
  #table(df$u2clfev101cat)
  #table(data$u2clfev101)
  #table(data$zmhlifev04p1)
  #table(df$zmhlifev04p1cat)
  #table(df$zmhlifev04n1cat)
  #table(data$zmhlifev04n1)
  #table(data$zmhlifev16n1)
  #table(df$zmhlifev16n1cat)
  
#3. Rename to ageatfirstbirth
# Variable cotedsagechl = age of twin when the first recorded child was born

df$ageatfirstbirth <- df$cotedsagechl
describe(df$ageatfirstbirth)
table(df$cotedsagechl)

#--------------------------------------------------------------------------------------------------------------------------
# 4. Creating dataset of those with 1) children and no children by TEDS wave 21,  2)children and no children by TEDS wave 26  3) Age-at-first-birth 
# We attempt to maximize our data by incorporating 'child/pregnancy' data:
# This includes pregnancy and child reported at Y21 (Parent,Self,Twin), Y26 (Self), Coddington life events at Y16, Y21,Y26 (all self-reported) and current CoTEDS participants
# Identify those with child with 'yes' on questionnaire and removing abortions and/or discordance and/or inconsistencies across waves if they available (pregnant/with child unless stated otherwise)
# CoTEDS recruitment question: do either you/your twin/child have children (child question), Are you/your twin/your child expecting a baby (pregnancy question)
#--------------------------------------------------------------------------------------------------------------------------

# How we create cut-offs to decide who will be in "havechildbywave21"
# Only selecting those in CoTEDS with age at first birth less/equal to the oldest participant in the wave 21
# Identify the oldest twin at wave 21 data collection  
summary(df$u1cage1)
table(df$u1cage1) 

# They all have 1 observation up till 24.7. 
# 30/07/25- Decided to not include those with 1 observation
summary(df$u2cage1) #25.2
summary(df$u1page) #24.9
summary(df$u1cage1) #25.3


# Identify the oldest twin at wave 26 data collection with a child 
summary(df$zmhage1) #29.2


# a) Start with creating Have child by TEDS wave 21 (before age 25) ----

# Identify those with "yes" on any questionnaire (before removing discordance) 
# 1,066
Havechildbywave21_raw <- df %>%
  filter(ageatfirstbirth < 25 | u1pchild1 ==1 | u1cchild1==1 |u1ctchild1==1| 
         u1ppreg1 == 1 | u1cpreg1 == 1 | u1ctpreg1 == 1 | Pcbhlfev15n1cat == 1 | 
         (u2clfev021cat == 1 & (u2clfev101cat==0 | is.na(u2clfev101cat)))) #Cannot include abortions 
         



# Creating column with mutate function

# With child by TEDS wave 21: 499 after removal of those =>25
# Create the 'Havechildbywave21' variable

df <- df %>%
  mutate(Havechildbywave21 = ifelse(
    (
      ageatfirstbirth < 25) |         #Setting the cut-off
      (u1pchild1 == 1 & u1cchild1 == 1) | # No discordance with self-reports when available
      (u1pchild1 == 1 & is.na(u1cchild1) & is.na(u1ctchild1)) |
      (u1cchild1 == 1) |
      (u1ctchild1 == 1 & u1cchild1 == 1) |
      (u1ctchild1 == 1 & is.na(u1pchild1) & is.na(u1cchild1)) |
      #Pregnancies must end up with a live child. Exclude those who reported no child at wave 26 (but allow for missing)
      #I.e., Unless you told us your child did not survive, we will assume that it did
      (u1ppreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & (zmhchild1 != 0 | is.na(zmhchild1))) | # Cannot include those that had an abortion
      (u1ppreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & (zmhchild1 != 0 | is.na(zmhchild1))) |
      (u1cpreg1 == 1 & u2clfev101cat == 0 & (zmhchild1 != 0 | is.na(zmhchild1))) |
      (u1cpreg1 == 1 & is.na(u2clfev101cat) & (zmhchild1 != 0 | is.na(zmhchild1))) |
      (u1ctpreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & (zmhchild1 != 0 | is.na(zmhchild1))) | 
      # One family had twin report of a child but parent-reported no child (no child was present at wave 26)
      (u1ctpreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & (!u1ppreg1 == 0 | is.na(u1ppreg1))) |
      (Pcbhlfev15n1cat == 1 & u1cchild1 == 1 | (u1ctchild1 == 1 & u1cchild1 != 0) | (u1pchild1 == 1 & u1cchild1 != 0)) | # Those with a pregnancy at 15 must have a child reported at 21 
      #Below we had to remove one CoTEDS obs from having a child by wave 21 as the coteds age at first child is older and missing data at wave 26. We think ticking this coddington Q was a mistake. 
      (u2clfev021cat == 1 & u2clfev101cat == 0 & (zmhchild1 != 0 | is.na(zmhchild1)) & (is.na(ageatfirstbirth) | !ageatfirstbirth ==28.5)) | 
      (u2clfev021cat == 1 & is.na(u2clfev101cat & (zmhchild1 != 0 | is.na(zmhchild1)))),
    1, NA_real_
  )
  )

df <- df %>%
  mutate(Havechildbywave21 = ifelse(
    Havechildbywave21 == 1 & (
      (!is.na(ageatfirstbirth) & ageatfirstbirth >= 25) |
        ((u2cage1 >= 25 | is.na(u2cage1)) &
           (u1page  >= 25 | is.na(u1page))  &
           (u1cage1 >= 25 | is.na(u1cage1)))
    ),
    NA_real_,
    Havechildbywave21
  ))


table(df$Havechildbywave21)
table(df$ageatfirstbirth[df$Havechildbywave21==1])

# Count how many participants have no child at wave 21 before accounting for discordance
 # 10,435
 Nochildbywave21_raw <-df  %>% # 
   filter((u1pchild1 == 0 | u1ctchild1 == 0 | u1cchild1 ==0 | hascotedschild ==0) &
               (u1ppreg1 == 0 | u1ctpreg1 == 0 | u1cpreg1==0 | u2clfev021cat == 0 | u2clfev101cat == 1)) 
 

# Edit the column with 0 if they do not have a child by TEDS wave 21: 10,744

 df <- df %>%
   mutate(Havechildbywave21 = ifelse(
     # Recruitment ongoing, ensure CoTEDS data is missing
     is.na(Havechildbywave21) & 
       (hascotedschild==0) & 
       # Conditions for no child at wave 21
       ((u1cchild1 == 0) |
          (u1pchild1 == 0 & u1cchild1 == 0) | # Cannot have discordance
          (u1pchild1 == 0 & is.na(u1cchild1) & is.na(u1ctchild1)) | #Only allow if all other reports are missing
          (u1ctchild1 == 0 & u1cchild1 == 0) | # Cannot have discordance
          (u1ctchild1 == 0 & is.na(u1cchild1) & is.na(u1pchild1))) &  #Participant must not have a child and not be pregnant at wave 21
       ((u1cpreg1 == 0 |(u1cpreg1 == 1 & u2clfev101cat == 1) | 
           (u1ppreg1 == 0 & is.na(u1cpreg1)) |
           (u1ctpreg1 == 0 & u1cpreg1==0) | 
           (u1ppreg1 == 0 & u1cpreg1==0) | 
           (u1ppreg1 == 0 & is.na(u1cpreg1) & is.na(u1ctpreg1) & is.na(u2clfev021cat) & is.na(u2clfev101cat) & zmhchild1 == 0) |  #Not checking for discordance with self-reports if missing
           (u1ctpreg1 == 0 & is.na(u1cpreg1) & is.na(u1ppreg1) & is.na(u2clfev021cat) & is.na(u2clfev101cat) & zmhchild1 == 0) |  #Not checking for discordance with self-reports if missing 
           (is.na(u1cpreg1) & zmhchild1 == 0))) &   # Allow for missing on preg1 but answered Coddingtons, must be concordant with wave26
       #This has to be and & and not | as ~40 participants told us they were NOT pregnant on the coteds recruitment questions but ticked yes on the pregnancy item in Coddington (and 0 on abortion) 
       ((u2clfev021cat == 0 & u2clfev101cat == 0) | (u2clfev021cat == 1 & u2clfev101cat == 1) |  
          (u2clfev021cat == 0 & is.na(u2clfev101cat) | (is.na(u2clfev021cat) & u2clfev101cat == 1) | 
             (u2clfev021cat ==0 & u2clfev101cat == 1) |
             (is.na(u2clfev021cat) & is.na(u2clfev101cat)))), 
     0, Havechildbywave21
   )
   )
 
 table(df$Havechildbywave21)
 
 #Do the same here 
 df <- df %>%
   mutate(Havechildbywave21 = ifelse(
     Havechildbywave21 == 0 & (
       (!is.na(ageatfirstbirth) & ageatfirstbirth >= 25) |
         ((u2cage1 >= 25 | is.na(u2cage1)) &
            (u1page  >= 25 | is.na(u1page))  &
            (u1cage1 >= 25 | is.na(u1cage1)))
     ),
     NA_real_,
     Havechildbywave21
   ))
 
table(df$Havechildbywave21)
 
 
 # Code unsure withchild observations in wave 21 column as -99  --------------
 # This includes:
 # 1) Pregnancies at wave 16 but no child reported in wave 21 and or/wave 26 
 # 2) Discordant cases with child reports or inconsistencies within waves that we have no way of verifying (-99)

  df <- df %>%
   mutate(
     Havechildbywave21 = case_when(
       # Replace NA if criteria are met
       is.na(Havechildbywave21) & 
       (ageatfirstbirth < 25 | u1pchild1 ==1 | u1cchild1==1 |u1ctchild1==1 |
                  u1ppreg1 == 1 | u1cpreg1 == 1 | u1ctpreg1 == 1 | Pcbhlfev15n1cat == 1 | 
                  (u2clfev021cat == 1 & (u2clfev101cat==0 | is.na(u2clfev101cat)))) ~ -99,
       
       # Keep existing values (1 or 0)
       TRUE ~ Havechildbywave21
     )
   )
 
 
 #Do the same here 
 df <- df %>%
   mutate(Havechildbywave21 = ifelse(
     Havechildbywave21 == -99 & (
       (!is.na(ageatfirstbirth) & ageatfirstbirth >= 25) |
         ((u2cage1 >= 25 | is.na(u2cage1)) &
            (u1page  >= 25 | is.na(u1page))  &
            (u1cage1 >= 25 | is.na(u1cage1)))
     ),
     NA_real_,
     Havechildbywave21
   ))
 
 
 table(df$Havechildbywave21)
 
 
 
 
 #Check to make sure the values are right 
 table(df$Havechildbywave21)
 
 
 
 # Code unsure withOUT child observations in wave 21 column as -90  --------------
 # We were informed of no child but we cannot be sure due to reporter/ within wave discrepancies 
 
 df <- df %>%
   mutate(
     Havechildbywave21 = case_when(
       # Replace NA if criteria are met
      hascotedschild ==0 &
         # Replace NA if criteria are met
         is.na(Havechildbywave21) & 
         (u1pchild1 == 0 | u1ctchild1 == 0 | u1cchild1 ==0) &
            (u1ppreg1 == 0 | u1ctpreg1 == 0 | u1cpreg1==0 | u2clfev021cat == 0 | u2clfev101cat == 1 ) ~ -90,
       # Keep existing values (1 or 0)
       TRUE ~ Havechildbywave21
     )
   )
 
 #Do the same here 
 df <- df %>%
   mutate(Havechildbywave21 = ifelse(
     Havechildbywave21 == -90 & (
       (!is.na(ageatfirstbirth) & ageatfirstbirth >= 25) |
         ((u2cage1 >= 25 | is.na(u2cage1)) &
            (u1page  >= 25 | is.na(u1page))  &
            (u1cage1 >= 25 | is.na(u1cage1)))
     ),
     NA_real_,
     Havechildbywave21
   ))
 
 table(df$Havechildbywave21)
 
 
 #Check to make sure the values are right 
 table(df$Havechildbywave21)


# b) Repeat logic and create Have child by TEDS wave 26 ----
 
# Identify those with "yes" on any questionnaire (before removing abortions or discordance) 
# 1,810
 Havechildbywave26_raw <- df %>%
   filter(u1pchild1 ==1 | u1cchild1==1 |u1ctchild1==1| hascotedschild ==1 |
             u1ppreg1 == 1 | u1cpreg1 == 1 | u1ctpreg1 == 1 | Pcbhlfev15n1cat == 1 | 
             (u2clfev021cat == 1 & (u2clfev101cat == 0 | is.na(u2clfev101cat))) | 
             (zmhchild1 ==1 | (zmhlifev04p1cat==1 & (zmhlifev16n1cat==0 | is.na(zmhlifev16n1cat))) | 
             (zmhlifev04n1cat==1 & (zmhlifev16n1cat==0 | is.na(zmhlifev16n1cat))) | zmhpreg1==1))

# With child by TEDS wave 26: 1,560 participants 

 df <- df %>%
  mutate(Havechildbywave26 = if_else(
     (hascotedschild ==1) | 
      (zmhchild1 == 1) | 
      (
        (zmhpreg1 == 1 & zmhlifev16n1cat == 0 & !zmhlifev04p1cat == 0 & !zmhlifev04n1cat == 0) | # Exclude discrepancies
          (zmhpreg1 == 1 & is.na(zmhlifev16n1cat) & !zmhlifev04p1cat == 0 & !zmhlifev04n1cat == 0) | # Accept if missing on abortion data, Pregnant unless otherwise specified
          (zmhpreg1 == 1 & is.na(zmhlifev16n1cat) & is.na(zmhlifev04p1cat) & is.na(zmhlifev04n1cat == 0)) |  
          (zmhlifev04p1cat == 1 & zmhlifev16n1cat == 0) |
          (zmhlifev04p1cat == 1 & is.na(zmhlifev16n1cat)) |
          (zmhlifev04n1cat == 1 & zmhlifev16n1cat == 0) |
          (zmhlifev04n1cat == 1 & is.na(zmhlifev16n1cat)) |
          # Including wave 21 to capture those who did not fill in wave 26 
          (u1cchild1 == 1)  |
          (u1pchild1 == 1 & u1cchild1 ==1) |
          (u1pchild1 == 1 & is.na(u1cchild1) & is.na(u1ctchild1)) |
          (u1ctchild1 == 1 & u1cchild1 == 1) |
          (u1ctchild1 == 1 & is.na(u1pchild1) & is.na(u1cchild1)) |
          # # Pregnancies must end up with a live child. Exclude those who reported no child at wave 26 (but allow for missing)
          # I.e., Unless you told us your child did not survive, we will assume that the child did
          (u1ppreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & (!zmhchild1 == 0 | is.na(zmhchild1))) | # Cannot include those that had an abortion
          (u1ppreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & (!zmhchild1 == 0 | is.na(zmhchild1))) |
          (u1cpreg1 == 1 & u2clfev101cat == 0 & (!zmhchild1 == 0 | is.na(zmhchild1))) |
          (u1cpreg1 == 1 & is.na(u2clfev101cat) & (!zmhchild1 == 0 | is.na(zmhchild1))) |
          (u1ctpreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & (!zmhchild1 == 0 | is.na(zmhchild1))) |
          (u1ctpreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & !u1ppreg1 == 0 & (!zmhchild1 == 0 | is.na(zmhchild1))) | # One family had a parent report not pregnant but twin reported pregnant, no child reported at 26. We will exclude this.
          (Pcbhlfev15n1cat == 1 & (u1cchild1 == 1 | u1ctchild1 == 1 | u1pchild1 == 1 | zmhchild1 == 1)) | # Those with a pregnancy at 15 must have a child reported at 21 and/or 26 
          (u2clfev021cat == 1 & u2clfev101cat == 0 & (zmhchild1 == 1 | is.na(zmhchild1))) | #Even if you answered not pregnant on coteds recruitment Qs but pregnant on coddington, we will keep this obs if it is not discordant with wave 26
          (u2clfev021cat == 1 & is.na(u2clfev101cat) & (zmhchild1 == 1 | is.na(zmhchild1))) 
      ),
    1, NA_real_
  ))



table(df$Havechildbywave26)


# Without child by wave 26 ---------

# Count how many participants have no child at wave 26 before accounting for abortions and discordance
# Cannot include those that only filled out TEDS 21 and not TEDS 26 as we do not know if they are still not parents at wave 26 
# Cannot include if they were missing coteds recruitment question (whether you have a child) but filled in pregnancy -because we do not if it is the first child
# Cannot include those who filled out coteds recruitment question (whether you have a child) but did not fill out pregnancy - because we cannot know for sure that they are not pregnant 

# 7,183 - could also mean that less people filled in TEDS 26 questionnaire (and only self-reports) than TEDS 21 
# There are ~32 participants with no pregnancy and reported pregnant on coddington and did not have an abortion. We cannot include as we have no way of verifying 
# df %>% count((is.na(hascotedschild) & zmhchild1==0 & (u1cchild1 == 0 | is.na(u1cchild1)) & zmhpreg1 == 0 & (zmhlifev04n1cat == 1 | zmhlifev04p1cat == 1) & zmhlifev16n1cat==0)) 

Nochildwave26_raw <- df %>%  #by age 29.5
  filter(hascotedschild ==0 &
           (zmhchild1 == 0 & (zmhpreg1 == 0 | zmhlifev04n1cat==0 | zmhlifev04p1cat == 0 | zmhlifev16n1cat==1)))



  df <- df %>%
  mutate(
    Havechildbywave26 = if_else(
      is.na(Havechildbywave26) & 
        (hascotedschild ==0) & 
        (zmhchild1 == 0 & (u1cchild1 == 0 | is.na(u1cchild1)) &  # Exclude discordance with wave 21 when available.This also helps exclude people with second pregnancies
           # No child = cannot have a child and cannot be pregnant
           # We will accept if they told us on either coddingtons or coteds recruitment question (doesn't have to be both)
           ((zmhpreg1 == 0 & (!zmhlifev04n1cat == 1 | !zmhlifev04p1cat == 1)) | #Cannot be discordant with coddingtons because we have no other ways of checking  
            (zmhpreg1 == 0  & (is.na(zmhlifev04p1cat) & is.na(zmhlifev04n1cat)) & is.na(zmhlifev16n1cat)) | #Accept if no pregnancy reported once but missing in coddington
           ((zmhpreg1 == 0 | is.na(zmhpreg1)) & (zmhlifev04p1cat == 0 | zmhlifev04n1cat == 0) & zmhlifev16n1cat == 0) |     #Coddington not pregnant and did not have an abortion 
           ((zmhpreg1 == 0 | is.na(zmhpreg1)) & (zmhlifev04p1cat == 0 | zmhlifev04n1cat == 0) & zmhlifev16n1cat == 1) |     #Not pregnant but had an abortion  
           ((zmhpreg1 == 0 | is.na(zmhpreg1)) &  (zmhlifev04p1cat == 1 | zmhlifev04n1cat == 1) & zmhlifev16n1cat == 1) |     #Will accept discrepancy with zhmpreg1 if Coddington was pregnant and had an abortion 
           ((zmhpreg1 == 0 | is.na(zmhpreg1)) &  (is.na(zmhlifev04p1cat) | is.na(zmhlifev04n1cat)) & zmhlifev16n1cat == 1) | #Coddington pregnancy item missing but did have an abortion
           ((zmhpreg1 == 0 | is.na(zmhpreg1)) & (zmhlifev04p1cat == 0 | zmhlifev04n1cat==0) & is.na(zmhlifev16n1cat)))),  #Accept if coddington available but zmhpreg missing
      
      0, Havechildbywave26
    )
  )
  
  
  #Check to make sure the values are right 
  table(df$Havechildbywave26)
  

# Code unsure withchild observations in wave 26 column as -99  --------------
# This includes:
# 1) Pregnancies with no abortions but no child reported in later waves 
# 2) Discordant cases with child reports or inconsistencies within waves that we have no way of verifying (-99)

  #Editing the withchild26 column in df
    df <- df %>%
    mutate(
      Havechildbywave26 = case_when(
        # Replace NA if criteria are met
        is.na(Havechildbywave26) & 
        (u1pchild1 ==1 | u1cchild1==1 |u1ctchild1==1| 
         u1ppreg1 == 1 | u1cpreg1 == 1 | u1ctpreg1 == 1 | Pcbhlfev15n1cat == 1 | 
        (u2clfev021cat == 1 & (u2clfev101cat == 0 | is.na(u2clfev101cat))) | 
        (zmhchild1 ==1 | (zmhlifev04p1cat==1 & (zmhlifev16n1cat==0 | is.na(zmhlifev16n1cat))) | 
        (zmhlifev04n1cat==1 & (zmhlifev16n1cat==0 | is.na(zmhlifev16n1cat))) | zmhpreg1==1)) ~ -99,
        
        # Keep existing values (1 or 0)
        TRUE ~ Havechildbywave26
      )
    )
  
  #Check to make sure the values are right 
  table(df$Havechildbywave26)
  
# Code unsure withOUT child observations in wave 26 column as -90  --------------
# We were informed of no child but we cannot be sure due to reporter/ within wave discrepancies 

  
  #Editing the withchild26 column in df
  df <- df %>%
    mutate(
      Havechildbywave26 = case_when(
        # Replace NA if criteria are met
        is.na(Havechildbywave26) & 
        hascotedschild ==0 &
          (zmhchild1 == 0  & (zmhpreg1 == 0 | zmhlifev04n1cat==0 | zmhlifev04p1cat == 0)) ~ -90,
        # Keep existing values (1 or 0)
        TRUE ~ Havechildbywave26
      )
    )
  
  #Check to make sure the values are right 
  table(df$Havechildbywave26)


# Figure out why we have such large obs for withoutchild unsures at wave 26 (above 600) -fixed now 06/12/24
#  #Is it because of between wave discrepancies?
#  df %>% count(zmhchild1 == 0 & u1cchild1 == 1) #4 
#  #Pregnancy empty/missing
#  df %>% count(zmhchild1 == 0 & is.na(zmhpreg1 )) #13 
#Discrepancies within wave
# df %>% count(zmhchild1==0 & zmhpreg1 == 0 & (zmhlifev04n1cat == 1 | zmhlifev04p1cat == 1) & zmhlifev16n1cat==0 ) 
#Answered child but empty for all pregnancy variables
#  df %>% count(zmhchild1 == 0  & is.na(zmhpreg1) & (is.na(zmhlifev04n1cat) | is.na(zmhlifev04p1cat))) #6
#Compare outputs
#  difference <- setdiff( Nochildwave26_raw, Nochildbywave26_filter,)
  
  

# 03/12/24 - Does not match 10,547 - it is only mutating 10,545 
# Investigate why 
# sum(Nochildbywave21$randomtwinid %in% df$randomtwinid[df$Havechildbywave21 == 0]) # Should match 10,547
# sum(duplicated(Nochildbywave21$randomchildid))  #No duplicates in df or in the nochildbywave21

# Find the IDs in Nochildbywave21 but not in df where Havechildbywave21 == 0
# missing_ids <- setdiff(Nochildbywave21$randomtwinid, df$randomtwinid[df$Havechildbywave21 == 0])
# Create a new dataframe with the missing IDs
# missing_ids_df <- df %>%
#   filter(randomtwinid %in% missing_ids)
# View the new dataframe with the missing IDs
# head(missing_ids_df)



#--------------------------------------------------------------------------------------------------------------------------
# 4. Havchild Quality check   
# To make sure there are no overlaps between withchild and nochild groups
# Create dataframes and check for overlaps
#--------------------------------------------------------------------------------------------------------------------------
  
# With child by wave 21
# 669
  
  Havechildbywave21_filter <- df %>%
  filter(
    (ageatfirstbirth < 25) |               #Has to have child reported at wave 26
      (u1pchild1 == 1 & u1cchild1 == 1) | # No discordance with self-reports when available
      (u1pchild1 == 1 & is.na(u1cchild1) & is.na(u1ctchild1)) |
      (u1cchild1 == 1) |
      (u1ctchild1 == 1 & u1cchild1 == 1) |
      (u1ctchild1 == 1 & is.na(u1pchild1) & is.na(u1cchild1)) |
      #Pregnancies must end up with a live child. Exclude those who reported no child at wave 26 (but allow for missing)
      #I.e., Unless you told us your child did not survive, we will assume that it did
      (u1ppreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & (zmhchild1 != 0 | is.na(zmhchild1))) | # Cannot include those that had an abortion
      (u1ppreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & (zmhchild1 != 0 | is.na(zmhchild1))) |
      (u1cpreg1 == 1 & u2clfev101cat == 0 & (zmhchild1 != 0 | is.na(zmhchild1))) |
      (u1cpreg1 == 1 & is.na(u2clfev101cat) & (zmhchild1 != 0 | is.na(zmhchild1))) |
      (u1ctpreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & (zmhchild1 != 0 | is.na(zmhchild1))) | 
      # One family had twin report of a child but parent-reported no child (no child was present at wave 26)
      (u1ctpreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & (!u1ppreg1 == 0 | is.na(u1ppreg1))) |
      (Pcbhlfev15n1cat == 1 & u1cchild1 == 1 | (u1ctchild1 == 1 & u1cchild1 != 0) | (u1pchild1 == 1 & u1cchild1 != 0)) | # Those with a pregnancy at 15 must have a child reported at 21 
      #Below we had to remove one CoTEDS obs from having a child by wave 21 as the coteds age at first child is older and missing data at wave 26. We think ticking this coddington Q was a mistake. 
      (u2clfev021cat == 1 & u2clfev101cat == 0 & (zmhchild1 != 0 | is.na(zmhchild1)) & (is.na(ageatfirstbirth) | !ageatfirstbirth ==28.5)) | 
      (u2clfev021cat == 1 & is.na(u2clfev101cat & (zmhchild1 != 0 | is.na(zmhchild1)))) 
  )

  
  
  Havechildbywave21_filter <- Havechildbywave21_filter %>%
    filter(
      !(
        (!is.na(ageatfirstbirth) & ageatfirstbirth >= 25) |
          ((u2cage1 >= 25 | is.na(u2cage1)) &
             (u1page  >= 25 | is.na(u1page)) &
             (u1cage1 >= 25 | is.na(u1cage1)))
      )
    )
  

# If we do not include the missing at wave 26: N=623
  
  Havechildbywave21_filter_strict <-df %>%
    filter(
     ageatfirstbirth < 25 | 
        (u1pchild1 == 1 & u1cchild1 == 1) | # No discordance with self-reports when available
        (u1pchild1 == 1 & is.na(u1cchild1) & is.na(u1ctchild1)) |
        (u1cchild1 == 1) |
        (u1ctchild1 == 1 & u1cchild1 == 1) |
        (u1ctchild1 == 1 & is.na(u1pchild1) & is.na(u1cchild1)) |
        #Pregnancies must end up with a live child. Exclude those who reported no child at wave 26 (but allow for missing)
        (u1ppreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & zmhchild1 != 0) | # Cannot include those that had an abortion
        (u1ppreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & zmhchild1 != 0) |
        (u1cpreg1 == 1 & u2clfev101cat == 0 & zmhchild1 != 0) |
        (u1cpreg1 == 1 & is.na(u2clfev101cat) & zmhchild1 != 0) |
        (u1ctpreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & zmhchild1 != 0) | 
        # One family had twin report of a child but parent-reported no child (no child was present at wave 26)
        (u1ctpreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & (!u1ppreg1 == 0 | is.na(u1ppreg1)) |
        (Pcbhlfev15n1cat == 1 & u1cchild1 == 1 | (u1ctchild1 == 1 & u1cchild1 != 0) | (u1pchild1 == 1 & u1cchild1 != 0)) | # Those with a pregnancy at 15 must have a child reported at 21 
        (u2clfev021cat == 1 & u2clfev101cat == 0 & zmhchild1 != 0) | 
        (u2clfev021cat == 1 & is.na(u2clfev101cat) & zmhchild1 != 0))
    )
  
  Havechildbywave21_filter_strict <- Havechildbywave21_filter_strict %>%
    filter(
      !(
        (!is.na(ageatfirstbirth) & ageatfirstbirth >= 25) |
          ((u2cage1 >= 25 | is.na(u2cage1)) &
             (u1page  >= 25 | is.na(u1page)) &
             (u1cage1 >= 25 | is.na(u1cage1)))
      )
    )

# With child by wave 26 
  
# 1,684
Havechildbywave26_filter <- df %>%
  filter(
     (hascotedschild ==1 | 
      (zmhchild1 == 1) | 
        (zmhpreg1 == 1 & zmhlifev16n1cat == 0 & !zmhlifev04p1cat == 0 & !zmhlifev04n1cat == 0) | # Exclude discrepancies
          (zmhpreg1 == 1 & is.na(zmhlifev16n1cat) & !zmhlifev04p1cat == 0 & !zmhlifev04n1cat == 0) | # Accept if missing on abortion data, Pregnant unless otherwise specified
          (zmhpreg1 == 1 & is.na(zmhlifev16n1cat) & is.na(zmhlifev04p1cat) & is.na(zmhlifev04n1cat == 0)) |  
          (zmhlifev04p1cat == 1 & zmhlifev16n1cat == 0) |
          (zmhlifev04p1cat == 1 & is.na(zmhlifev16n1cat)) |
          (zmhlifev04n1cat == 1 & zmhlifev16n1cat == 0) |
          (zmhlifev04n1cat == 1 & is.na(zmhlifev16n1cat)) |
          # Including wave 21 to capture those who did not fill in wave 26 
          (u1cchild1 == 1) | # Cannot say you have a child at  21 and said no child at 26
          (u1pchild1 == 1 & u1cchild1 ==1) |
          (u1pchild1 == 1 & is.na(u1cchild1) & is.na(u1ctchild1)) |
          (u1ctchild1 == 1 & u1cchild1 == 1) |
          (u1ctchild1 == 1 & is.na(u1pchild1) & is.na(u1cchild1)) |
          # # Pregnancies must end up with a live child. Exclude those who reported no child at wave 26 (but allow for missing)
          # I.e., Unless you told us your child did not survive, we will assume that the child did
          (u1ppreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & (!zmhchild1 == 0 | is.na(zmhchild1))) | # Cannot include those that had an abortion
          (u1ppreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & (!zmhchild1 == 0 | is.na(zmhchild1))) |
          (u1cpreg1 == 1 & u2clfev101cat == 0 & (!zmhchild1 == 0 | is.na(zmhchild1))) |
          (u1cpreg1 == 1 & is.na(u2clfev101cat) & (!zmhchild1 == 0 | is.na(zmhchild1))) |
          (u1ctpreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & (!zmhchild1 == 0 | is.na(zmhchild1))) |
          (u1ctpreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & !u1ppreg1 == 0 & (!zmhchild1 == 0 | is.na(zmhchild1))) | # One family had a parent report not pregnant but twin reported pregnant, no child reported at 26. We will exclude this.
          (Pcbhlfev15n1cat == 1 & (u1cchild1 == 1 | u1ctchild1 == 1 | u1pchild1 == 1 | zmhchild1 == 1)) | # Those with a pregnancy at 15 must have a child reported at 21 and/or 26 
          (u2clfev021cat == 1 & u2clfev101cat == 0 & (zmhchild1 == 1 | is.na(zmhchild1))) | #Even if you answered not pregnant on coteds recruitment Qs but pregnant on coddington, we will keep this obs if it is not discordant with wave 26
          (u2clfev021cat == 1 & is.na(u2clfev101cat) & (zmhchild1 == 1 | is.na(zmhchild1))) 
      )
  )




# No child by wave 21  
# 10,435
Nochildbywave21_filter <- df %>% # at 25
  filter(
    #!we need to include this as recruitment is ongoing so even if they answered no on the questionnaires they could still be in CoTEDS
    (hascotedschild ==0) & 
      # Conditions for no child at wave 21
      ((u1cchild1 == 0) |
         (u1pchild1 == 0 & u1cchild1 == 0) | # Cannot have discordance
         (u1pchild1 == 0 & is.na(u1cchild1) & is.na(u1ctchild1)) | #Only allow if all other reports are missing
         (u1ctchild1 == 0 & u1cchild1 == 0) | # Cannot have discordance
         (u1ctchild1 == 0 & is.na(u1cchild1) & is.na(u1pchild1))) &  #Participant must not have a child and not be pregnant at wave 21
      ((u1cpreg1 == 0 |(u1cpreg1 == 1 & u2clfev101cat == 1) | 
          (u1ppreg1 == 0 & is.na(u1cpreg1)) |
          (u1ctpreg1 == 0 & u1cpreg1==0) | 
          (u1ppreg1 == 0 & u1cpreg1==0) | 
          (u1ppreg1 == 0 & is.na(u1cpreg1) & is.na(u1ctpreg1) & is.na(u2clfev021cat) & is.na(u2clfev101cat) & zmhchild1 == 0) | #Only allow if all other reports are missing
          (u1ctpreg1 == 0 & is.na(u1cpreg1) & is.na(u1ppreg1) & is.na(u2clfev021cat) & is.na(u2clfev101cat) & zmhchild1 == 0) |  #Only allow if all other reports are missing
          (is.na(u1cpreg1) & zmhchild1 == 0))) &   # Allow for missing on preg1 but answered Coddingtons, must be concordant with wave26
         #This has to be and & and not | as ~40 participants told us they were NOT pregnant on the coteds recruitment questions but ticked yes on the pregnancy item in Coddington (and 0 on abortion) 
         ((u2clfev021cat == 0 & u2clfev101cat == 0) | (u2clfev021cat == 1 & u2clfev101cat == 1) |  
            (u2clfev021cat == 0 & is.na(u2clfev101cat) | (is.na(u2clfev021cat) & u2clfev101cat == 1) | 
            (u2clfev021cat ==0 & u2clfev101cat == 1) |
            (is.na(u2clfev021cat) & is.na(u2clfev101cat)))
      )
  )
Nochildbywave21_filter <- Nochildbywave21_filter %>%
  filter(
    !(
      (!is.na(ageatfirstbirth) & ageatfirstbirth >= 25) |
        ((u2cage1 >= 25 | is.na(u2cage1)) &
           (u1page  >= 25 | is.na(u1page)) &
           (u1cage1 >= 25 | is.na(u1cage1)))
    )
  )


# No child by wave 26 
# 7,143

   Nochildbywave26_filter <- df %>%
   filter(
     (hascotedschild ==0) & 
       (zmhchild1 == 0 & (u1cchild1 == 0 | is.na(u1cchild1)) &  # Exclude discordance with wave 21 when available.This also helps exclude people with second pregnancies
          # No child = cannot have a child and cannot be pregnant
          # We will accept if they told us on either coddingtons or coteds recruitment question (doesn't have to be both)
          ((zmhpreg1 == 0 & (!zmhlifev04n1cat == 1 | !zmhlifev04p1cat == 1)) | #Cannot be discordant with coddingtons because we have no other ways of checking  
             (zmhpreg1 == 0  & (is.na(zmhlifev04p1cat) & is.na(zmhlifev04n1cat)) & is.na(zmhlifev16n1cat)) | #Accept if no pregnancy reported once but missing in coddington
             ((zmhpreg1 == 0 | is.na(zmhpreg1)) & (zmhlifev04p1cat == 0 | zmhlifev04n1cat == 0) & zmhlifev16n1cat == 0) |     #Coddington not pregnant and did not have an abortion 
             ((zmhpreg1 == 0 | is.na(zmhpreg1)) & (zmhlifev04p1cat == 0 | zmhlifev04n1cat == 0) & zmhlifev16n1cat == 1) |     #Not pregnant but had an abortion  
             ((zmhpreg1 == 0 | is.na(zmhpreg1)) &  (zmhlifev04p1cat == 1 | zmhlifev04n1cat == 1) & zmhlifev16n1cat == 1) |     #Will accept discrepancy with zhmpreg1 if Coddington was pregnant and had an abortion 
             ((zmhpreg1 == 0 | is.na(zmhpreg1)) &  (is.na(zmhlifev04p1cat) | is.na(zmhlifev04n1cat)) & zmhlifev16n1cat == 1) | #Coddington pregnancy item missing but did have an abortion
             ((zmhpreg1 == 0 | is.na(zmhpreg1)) & (zmhlifev04p1cat == 0 | zmhlifev04n1cat==0) & is.na(zmhlifev16n1cat)))))
 
 
 

# Double check the with child and no child participants to make sure they do not overlap using the filtered dataset -----
 
 # Add flags to indicate whether a row meets each condition
 df_with_flags <- df %>%
  mutate(
    # Flag for having a child
    have_child = 
     ageatfirstbirth < 25 | 
      (u1pchild1 == 1 & u1cchild1 == 1) | # No discordance with self-reports when available
      (u1pchild1 == 1 & is.na(u1cchild1) & is.na(u1ctchild1)) |
      (u1cchild1 == 1) |
      (u1ctchild1 == 1 & u1cchild1 == 1) |
      (u1ctchild1 == 1 & is.na(u1pchild1) & is.na(u1cchild1)) |
      #Pregnancies must end up with a live child. Exclude those who reported no child at wave 26 (but allow for missing)
      #I.e., Unless you told us your child did not survive, we will assume that it did
      (u1ppreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & (zmhchild1 != 0 | is.na(zmhchild1))) | # Cannot include those that had an abortion
      (u1ppreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & (zmhchild1 != 0 | is.na(zmhchild1))) |
      (u1cpreg1 == 1 & u2clfev101cat == 0 & (zmhchild1 != 0 | is.na(zmhchild1))) |
      (u1cpreg1 == 1 & is.na(u2clfev101cat) & (zmhchild1 != 0 | is.na(zmhchild1))) |
      (u1ctpreg1 == 1 & u2clfev101cat == 0 & u1cpreg1 == 1 & (zmhchild1 != 0 | is.na(zmhchild1))) | 
      # One family had twin report of a child but parent-reported no child (no child was present at wave 26)
      (u1ctpreg1 == 1 & is.na(u2clfev101cat) & is.na(u1cpreg1) & (!u1ppreg1 == 0 | is.na(u1ppreg1))) |
      (Pcbhlfev15n1cat == 1 & u1cchild1 == 1 | (u1ctchild1 == 1 & u1cchild1 != 0) | (u1pchild1 == 1 & u1cchild1 != 0)) | # Those with a pregnancy at 15 must have a child reported at 21 
      (u2clfev021cat == 1 & u2clfev101cat == 0 & (zmhchild1 != 0 | is.na(zmhchild1))) | 
      (u2clfev021cat == 1 & is.na(u2clfev101cat & (zmhchild1 != 0 | is.na(zmhchild1)))),
    
    # Flag for not having a child
       no_child = 
      (hascotedschild ==0) & 
      # Conditions for no child at wave 21
      ((u1cchild1 == 0) |
         (u1pchild1 == 0 & u1cchild1 == 0) | # Cannot have discordance
         (u1pchild1 == 0 & is.na(u1cchild1) & is.na(u1ctchild1)) | #Only allow if all other reports are missing
         (u1ctchild1 == 0 & u1cchild1 == 0) | # Cannot have discordance
         (u1ctchild1 == 0 & is.na(u1cchild1) & is.na(u1pchild1))) &  #Participant must not have a child and not be pregnant at wave 21
      ((u1cpreg1 == 0 |(u1cpreg1 == 1 & u2clfev101cat == 1) | 
          (u1ppreg1 == 0 & is.na(u1cpreg1)) |
          (u1ctpreg1 == 0 & u1cpreg1==0) | 
          (u1ppreg1 == 0 & u1cpreg1==0) | 
          (u1ppreg1 == 0 & is.na(u1cpreg1) & is.na(u1ctpreg1) & is.na(u2clfev021cat) & is.na(u2clfev101cat) & zmhchild1 == 0) | #Only allow if all other reports are missing
          (u1ctpreg1 == 0 & is.na(u1cpreg1) & is.na(u1ppreg1) & is.na(u2clfev021cat) & is.na(u2clfev101cat) & zmhchild1 == 0) |  #Only allow if all other reports are missing
          (is.na(u1cpreg1) & zmhchild1 == 0))) &   # Allow for missing on preg1 but answered Coddingtons, must be concordant with wave26
      #This has to be and & and not | as ~40 participants told us they were NOT pregnant on the coteds recruitment questions but ticked yes on the pregnancy item in Coddington (and 0 on abortion) 
      ((u2clfev021cat == 0 & u2clfev101cat == 0) | (u2clfev021cat == 1 & u2clfev101cat == 1) |  
         (u2clfev021cat == 0 & is.na(u2clfev101cat) | (is.na(u2clfev021cat) & u2clfev101cat == 1) | 
            (u2clfev021cat ==0 & u2clfev101cat == 1) |
            (is.na(u2clfev021cat) & is.na(u2clfev101cat)))
      ))

# Check for overlaps
overlap <- df_with_flags %>%
  filter(have_child & no_child)

# Count the overlaps
overlap_count <- nrow(overlap)

# Print results
print(paste("Number of overlapping rows:", overlap_count))


#--------------------------------------------------------------------------------------------------------------------------
#6. Create another column labelling where the observations of having a child is derived
#--------------------------------------------------------------------------------------------------------------------------


df <- df %>%
  mutate(Havechildbywave21_source= case_when(
    (Havechildbywave21 ==1) & hascotedschild == 1 ~ "Coteds",
    (Havechildbywave21 ==1) & Pcbhlfev15n1cat == 1 ~ "Coddington 16",
    (Havechildbywave21==1) & u1cchild1 == 1 ~   "Child 21 self",
    (Havechildbywave21 ==1) & u1ctchild1 == 1 ~  "Child 21 twin",
    (Havechildbywave21 ==1) & u1pchild1 == 1 ~   "Child 21 parent",
    (Havechildbywave21 ==1) & u1cpreg1 == 1 ~ "Pregnancy 21 self",
    (Havechildbywave21 ==1) & u1ppreg1 == 1 ~ "Pregnancy 21 parent",
    (Havechildbywave21 ==1) & u1ctpreg1 == 1 ~ "Pregnancy 21 twin",
    (Havechildbywave21 ==1) & u2clfev021cat == 1 ~ "Coddington 21",
    TRUE ~ NA_character_
  ))

 df %>%
  count(Havechildbywave21_source) 
 

#Do the same for without child source
df <- df %>%
  mutate(Nochildbywave21_source = case_when(
    (Havechildbywave21 ==0) & u1cchild1 == 0 ~   "Child 21 self",
    (Havechildbywave21 ==0) & u1pchild1 == 0 ~   "Child 21 parent",
    (Havechildbywave21 ==0) & u1ctchild1 == 0 ~  "Child 21 twin",
    (Havechildbywave21 ==0) & u1ppreg1 == 0 ~ "Pregnancy 21 parent",
    (Havechildbywave21 ==0) & u1ctpreg1 == 0 ~ "Pregnancy 21 twin",
    (Havechildbywave21 ==0) & u1cpreg1 == 0 ~ "Pregnancy 21 self",
    (Havechildbywave21 ==0) & Pcbhlfev15n1cat == 0 ~ "Coddington 16",
    (Havechildbywave21 ==0) & u2clfev021cat == 0 ~ "Coddington 21",
    TRUE ~ NA_character_
  ))

 df %>%
  count(Nochildbywave21_source)  
 
# Do the same for TEDS wave 26
# Remember to account for no child in wave 21 despite saying yes on the question (abortions etc.)
 
 df <- df %>%
   mutate(Havechildbywave26_source = case_when(
     (Havechildbywave26 ==1) & hascotedschild == 1 ~ "Coteds",
     (Havechildbywave26 ==1) & zmhchild1 == 1 ~   "Child 26 self",
     (Havechildbywave26  ==1) & u1cchild1 == 1 ~   "Child 21 self",
     (Havechildbywave26 ==1) & u1ctchild1 == 1 ~  "Child 21 twin",
     (Havechildbywave26  ==1) & u1pchild1 == 1 ~   "Child 21 parent",
     (Havechildbywave26 ==1) & u1cpreg1 == 1 & (!Havechildbywave21 == 0)  ~ "Pregnancy 21 self",
     (Havechildbywave26  ==1) & u1ppreg1 == 1 & (!Havechildbywave21 == 0) ~ "Pregnancy 21 parent",
     (Havechildbywave26  ==1) & u1ctpreg1 == 1 & (!Havechildbywave21 == 0) ~ "Pregnancy 21 twin",
     (Havechildbywave26  ==1) & zmhpreg1  ~ "Pregnancy 26 self",
     (Havechildbywave26 ==1) & Pcbhlfev15n1cat == 1 & (!Havechildbywave21 == 0) ~ "Coddington 16",
     (Havechildbywave26 ==1) & u2clfev021cat == 1 & (!Havechildbywave21 == 0) ~ "Coddington 21",
     (Havechildbywave26  ==1) & (zmhlifev04p1cat == 1 | zmhlifev04n1cat == 1) ~ "Coddington 26",
     TRUE ~ NA_character_
   ))
 
 df %>%
   count(Havechildbywave26_source) 
 
 #Do the same for without child source
 
 df <- df %>%
   mutate(withoutchild26_source = case_when(
     (Havechildbywave26 ==0) & zmhchild1 == 0 ~   "Child 26 self",
     (Havechildbywave26  ==0) & zmhpreg1 == 0 ~ "Pregnancy 26 self",
     (Havechildbywave26  ==0) & (zmhlifev04p1cat == 0 | zmhlifev04n1cat == 0) ~ "Coddington 26",
     TRUE ~ NA_character_
   ))
 df %>%
   count(withoutchild26_source) 
 
#Does having being pregnant coddington 21 -38 obs in wave 21 and pregnant coddington 21 in wave 29 obs, mean we only know of 9 live child? 

# Coddingtonpregnancy <- df %>% 
#   filter(Havechildbywave21_source == "Coddington 21" & Havechildbywave26_source == "Coddington 21") 
 
 #Change how the sources are coded --- saying yes on coddington and then having an abortion will cout as no child so if they are pregnant again in wave 26 it should really say that
 
#--------------------------------------------------------------------------------------------------------------------------
# 7. Make Age-at-first-birth column for those "with child = 1" 
# 1,250/1,684 participants will already have age-at-first-birth from CoTEDS 
# To ensure that we avoid overwriting the earlier age of birth (e.g., if the participant has more than one child), we need to start chronologically 
# Start with life events at age 16 (Coddington), then age 21, then age 26
# We need it to only fill in observations up to the eldest twin at wave 26 - 29.5 
# For those with twinagewhenchildborn filled in but it is not their first child, we will recode with the questionnaire completion age when they told us 
# For those who has twinagewhenchidborn filled and no previous data - we set as NA (n= 155)
#--------------------------------------------------------------------------------------------------------------------------

#Check the numbers from CoTEDS
describe(df$ageatfirstbirth[df$Havechildbywave21 == 1])
describe(df$ageatfirstbirth[df$Havechildbywave26 == 1])

# Editing ageatfirstbirth column
# Wave 16 (Coddington life events data)
df$ageatfirstbirth  <- ifelse( is.na(df$ageatfirstbirth) & ((df$Havechildbywave21 == 1 | df$Havechildbywave26 == 1) & df$Pcbhlfev15n1cat == 1),  
  df$pcbhage1, df$ageatfirstbirth)


# Wave 21 (child data - age variable has to change depending on reporter- phase 1 -u1)
df$ageatfirstbirth  <- ifelse(is.na(df$ageatfirstbirth ) & ((df$Havechildbywave21 == 1 | df$Havechildbywave26 == 1) & df$u1cchild1 == 1),  
                                   df$u1cage1, 
                                  df$ageatfirstbirth)

df$ageatfirstbirth  <- ifelse(is.na(df$ageatfirstbirth ) & ((df$Havechildbywave21 == 1 | df$Havechildbywave26 == 1)  & df$u1ctchild1 == 1),  
                                  df$u1cage1, 
                                  df$ageatfirstbirth )

df$ageatfirstbirth  <- ifelse(is.na(df$ageatfirstbirth ) & ((df$Havechildbywave21 == 1 | df$Havechildbywave26 == 1) & df$u1pchild1 == 1),  
                                   df$u1page, 
                                  df$ageatfirstbirth )



# Wave 21 (Pregnancy data) 
df$ageatfirstbirth  <- ifelse(is.na(df$ageatfirstbirth ) & ((df$Havechildbywave21 == 1 | df$Havechildbywave26 == 1) & df$u1ppreg1 == 1),  
                                   df$u1page + 0.5, 
                                  df$ageatfirstbirth)

df$ageatfirstbirth  <- ifelse(is.na(df$ageatfirstbirth ) & ((df$Havechildbywave21 == 1 | df$Havechildbywave26 == 1) & df$u1ctpreg1 == 1),  
                                  df$u1cage1 + 0.5 , 
                                  df$ageatfirstbirth)

# There is one obs here that when we add 0.5 years the age is now above 25 (25.1)
# 31/07/25 --> I think this should be fine if we were to justify our wave 1 cut-off as "oldest age of consistent questionnaire return 24.9" 
df$ageatfirstbirth  <- ifelse(is.na(df$ageatfirstbirth ) & (df$Havechildbywave21 == 1 | df$Havechildbywave26 == 1) & df$u1cpreg1 == 1,  
                                  df$u1cage1 +0.5,
                                  df$ageatfirstbirth)


# Wave 21 (Coddington life events data self-reported in phase 2 - u2)
describe(df$u2cage1)

# Cannot include those who reported pregnant and had an abortion 
df$ageatfirstbirth <- ifelse(is.na(df$ageatfirstbirth ) & ((df$Havechildbywave21 == 1 | df$Havechildbywave26 == 1) & (df$u2clfev021cat == 1 & (df$u2clfev101cat==0 | is.na(df$u2clfev101cat)))) ,  
                             df$u2cage1,  
                             df$ageatfirstbirth )

describe(df$ageatfirstbirth[df$Havechildbywave26 == 1])
describe(df$ageatfirstbirth [df$Havechildbywave21 == 1])


# !! Cannot recode the wave 21s which, we are unsure about (-99) so left as NA

# Wave 26 (Child data)
describe(df$zmhage1)
df$ageatfirstbirth  <- ifelse(is.na(df$ageatfirstbirth) & ((df$Havechildbywave26==1 & (df$Havechildbywave21==0 | is.na(df$Havechildbywave21) | df$Havechildbywave21 ==-90)) & df$zmhchild1 == 1),  
                                  df$zmhage1,
                                  df$ageatfirstbirth )


# Wave 26 (Pregnancy data)
df$ageatfirstbirth  <- ifelse(
  is.na(df$ageatfirstbirth ) & ((df$Havechildbywave26==1 & (df$Havechildbywave21==0 | is.na(df$Havechildbywave21) | df$Havechildbywave21 ==-90)) & df$zmhpreg1 == 1),  
  df$zmhage1 + 0.5 , 
  df$ageatfirstbirth   # Keep the original value if conditions are not met
)


# Life events at 26 (Coddington)
df$ageatfirstbirth  <- ifelse(is.na(df$ageatfirstbirth) & ((df$Havechildbywave26==1 & (df$Havechildbywave21==0 | is.na(df$Havechildbywave21) | df$Havechildbywave21 ==-90)) & 
                                    (df$zmhlifev04p1cat == 1 | df$zmhlifev04n1cat == 1)),  
                                  df$zmhage1 + 0.5 ,  
                                  df$ageatfirstbirth )


# !Think about whether we can actually add 0.5 years - the oldest age has to be <= age of nochildbywave21
# Max age here is 29.7
describe(df$ageatfirstbirth[df$Havechildbywave26 == 1]) 
describe(df$ageatfirstbirth[df$Havechildbywave21 == 1]) 
table(df$Havechildbywave26) 


#Create another column labeling where the datapoints from age-at-first-birth is derived
df <- df %>%
  mutate(age_atfirstbirth_source = case_when(
    !is.na(cotedsagechl) == 1 ~ "Coteds",
    !is.na(ageatfirstbirth) & Pcbhlfev15n1cat == 1 ~ "Coddington 16",
    !is.na(ageatfirstbirth) & u1cchild1 == 1 ~ "Child 21 self",
    !is.na(ageatfirstbirth) & u1ctchild1 == 1 ~ "Child 21 twin",
    !is.na(ageatfirstbirth) & u1pchild1== 1 ~ "Child 21 parent",
    !is.na(ageatfirstbirth) & u1ppreg1 == 1 ~ "Pregnancy 21 parent",
    !is.na(ageatfirstbirth) & u1ctpreg1 == 1 ~ "Pregnancy 21 twin",
    !is.na(ageatfirstbirth) & u1cpreg1 == 1 ~ "Pregnancy 21 self",
    !is.na(ageatfirstbirth) & u2clfev021cat == 1 ~ "Coddington 21",
    !is.na(ageatfirstbirth) & zmhchild1 == 1 ~ "Child 26 self",
    !is.na(ageatfirstbirth) & zmhpreg1 == 1 ~ "Pregnancy 26 self",
    !is.na(ageatfirstbirth) & (zmhlifev04p1cat == 1 | zmhlifev04n1cat == 1) ~ "Coddington 26",
    TRUE ~ NA_character_
  ))


df %>%
  count(age_atfirstbirth_source)

#--------------------------------------------------------------------------------------------------------------------------
# Table 1. Descriptives of the raw SDQ scores (everyone)
# NOTE (16/12/26): made here, BEFORE section 8, so it includes every raw score. Nothing has been dropped for
# parenthood or pregnancy yet. Variables still have their original TEDS names (they are renamed in section 8).
#--------------------------------------------------------------------------------------------------------------------------

table1_vars <- tribble(
  ~variable,      ~Age, ~Measure,             ~Informant,
  "dsdqcont1",     4,   "Conduct problems",   "Parent",
  "dsdqemot1",     4,   "Emotional problems", "Parent",
  "gpsdqcont1",    7,   "Conduct problems",   "Parent",
  "gpsdqemot1",    7,   "Emotional problems", "Parent",
  "gtsdqcont1",    7,   "Conduct problems",   "Teacher",
  "gtsdqemot1",    7,   "Emotional problems", "Teacher",
  "ipsdqcont1",    9,   "Conduct problems",   "Parent",
  "ipsdqemot1",    9,   "Emotional problems", "Parent",
  "icsdqcont1",    9,   "Conduct problems",   "Self",
  "icsdqemot1",    9,   "Emotional problems", "Self",
  "itsdqcont1",    9,   "Conduct problems",   "Teacher",
  "itsdqemot1",    9,   "Emotional problems", "Teacher",
  "lpsdqcont1",   12,   "Conduct problems",   "Parent",
  "lpsdqemot1",   12,   "Emotional problems", "Parent",
  "lcsdqcont1",   12,   "Conduct problems",   "Self",
  "lcsdqemot1",   12,   "Emotional problems", "Self",
  "ltsdqcont1",   12,   "Conduct problems",   "Teacher",
  "ltsdqemot1",   12,   "Emotional problems", "Teacher",
  "ppbhsdqcont1", 16,   "Conduct problems",   "Parent",
  "pcbhsdqcont1", 16,   "Conduct problems",   "Self",
  "pcbhsdqemot1", 16,   "Emotional problems", "Self",
  "u1psdqcont1",  21,   "Conduct problems",   "Parent",
  "u1psdqemot1",  21,   "Emotional problems", "Parent",
  "u1csdqcont1",  21,   "Conduct problems",   "Self",
  "u1csdqemot1",  21,   "Emotional problems", "Self",
  "zmhsdqcont1",  26,   "Conduct problems",   "Self",
  "zmhsdqemot1",  26,   "Emotional problems", "Self"
)

# One row of descriptives per variable (kurtosis is excess kurtosis: normal = 0)
table1_stats <- lapply(table1_vars$variable, function(v) {
  d <- psych::describe(as.numeric(as.character(df[[v]])))
  data.frame(N = d$n, Mean = d$mean, SD = d$sd, Min = d$min, Max = d$max,
             Skewness = d$skew, Kurtosis = d$kurtosis)
})

table1 <- cbind(as.data.frame(table1_vars[c("Age", "Measure", "Informant")]),
                round(do.call(rbind, table1_stats), 2))
print(table1)
write.xlsx(table1, "/Users/meredith/Desktop/Early parenthood project/4. Results/Descriptives /Table1_rawscores_161226.xlsx", rowNames = FALSE)


#--------------------------------------------------------------------------------------------------------------------------
#8.Create dataset, where we only use pre-conception mental health data
# Need to only use data 10M before age of first birth (We are also excluding pregnancy mood)
#--------------------------------------------------------------------------------------------------------------------------


# Create a new column for the cutoff age (10 months before first birth)
df <- df %>%
  mutate(cutoff_age = ageatfirstbirth- 0.83)

describe(df$ageatfirstbirth)
describe(df$cutoff_age)


# Replace mental health data with NA if the ageoffirstbirth > questionnaire age (postnatal already)
# We should start at Y16 because earliest ageoffirstbirth is 16
# ! We only need to do it for var_1 cases because we are using the dataset as long and we will not be using the individual variables in twin analysis


# Rename relevant variables 
# !CoTEDS data, r = reversed coded
df<-rename(df,Y4SDQpconduct1=dsdqcont1, Y4SDQpconduct2=dsdqcont2, Y4SDQpemo1=dsdqemot1, Y4SDQpemo2=dsdqemot2,
           Y7SDQpconduct1=gpsdqcont1, Y7SDQpconduct2=gpsdqcont2, Y7SDQpemo1=gpsdqemot1, Y7SDQpemo2=gpsdqemot2,
           Y7SDQtconduct1=gtsdqcont1, Y7SDQtconduct2=gtsdqcont2, Y7SDQtemo1=gtsdqemot1, Y4SDQtemo2=gtsdqemot2,
           Y9SDQpconduct1=ipsdqcont1, Y9SDQpconduct2=ipsdqcont2, Y9SDQpemo1=ipsdqemot1, Y9SDQpemo2=ipsdqemot2,
           Y9SDQcconduct1=icsdqcont1, Y9SDQcconduct2=icsdqcont2, Y9SDQcemo1=icsdqemot1, Y9SDQcemo2=icsdqemot2,
           Y9SDQtconduct1=itsdqcont1, Y9SDQtconduct2=itsdqcont2, Y9SDQtemo1=itsdqemot1, Y9SDQtemo2=itsdqemot2,
           Y12SDQpconduct1=lpsdqcont1, Y12SDQpconduct2=lpsdqcont2, Y12SDQpemo1=lpsdqemot1, Y12SDQpemo2=lpsdqemot2,
           Y12SDQcconduct1=lcsdqcont1, Y12SDQcconduct2=lcsdqcont2, Y12SDQcemo1=lcsdqemot1, Y12SDQcemo2=lcsdqemot2,
           Y12SDQtconduct1=ltsdqcont1, Y12SDQtconduct2=ltsdqcont2,,Y12SDQtemo1=ltsdqemot1, Y12SDQtemo2=ltsdqemot2,
           Y12MFQc1=lcmfqt1, Y12MFQc2=lcmfqt2, Y12MFQEc1=lcemfqt1, Y12MFQEc2=lcemfqt2, #Enhanced version=2 SDQ more items
           Y16SDQpconduct1=ppbhsdqcont1, Y16SDQpconduct2=ppbhsdqcont2,
           Y16SDQcconduct1=pcbhsdqcont1, Y16SDQcconduct2=pcbhsdqcont2, Y16SDQcemo1=pcbhsdqemot1, Y16SDQcemo2=pcbhsdqemot2, #emo scale includes 1 Q1mfq-miserable and unhappy item
           Y16MFQc1=pcbhmfqt1, Y16MFQc2=pcbhmfqt2,
           Y21SDQpconduct1=u1psdqcont1, Y21SDQpconduct2=u1psdqcont2, Y21SDQpemo1=u1psdqemot1, Y21SDQpemo2=u1psdqemot2,
           Y21SDQcconduct1=u1csdqcont1, Y21SDQcconduct2=u1csdqcont2, Y21SDQcemo1=u1csdqemot1, Y21SDQcemo2=u1csdqemot2,
           Y21MFQc1=u1cmfqt1, Y21MFQc2=u1cmfqt2,
           Y26SDQcconduct1=zmhsdqcont1, Y26SDQcconduct2=zmhsdqcont2, Y26SDQcemo1=zmhsdqemot1, Y26SDQcemo2=zmhsdqemot2,
           Y26MFQc1=zmhmfqt1, Y26MFQc2=zmhmfqt2, PatnerHostilityTot=AQtsBARHOS, PatnerSupportTot=AQtsBARSUP , RelationSatisfaction=AQtsMAQTOT , EPDSTotal=AQttEPDTOT,
           HouseholdDensity=AQthHOUDEN, FinancialStrain=AQttFFQTOT, ICQfussyTotal=AQtcICQFUS )


## Count how many to remove at each time-point 
df %>%
  filter(!is.na(Y16SDQpconduct1) & ppbhage >= cutoff_age) %>%
  count()



df <- df %>%
  mutate(
    # Create the dropped columns, where original values are kept if the condition is met
    Y16SDQpconduct1_dropped = case_when(ppbhage >= cutoff_age ~ Y16SDQpconduct1, TRUE ~ NA_real_),
    Y16SDQcconduct1_dropped = case_when(pcbhage1 >= cutoff_age ~ Y16SDQcconduct1, TRUE ~ NA_real_),
    Y16SDQcemo1_dropped = case_when(pcbhage1 >= cutoff_age ~ Y16SDQcemo1, TRUE ~ NA_real_),
    Y16MFQc1_dropped = case_when(pcbhage1 >= cutoff_age ~ Y16MFQc1, TRUE ~ NA_real_),
    Y21SDQpconduct1_dropped = case_when(u1page >= cutoff_age ~ Y21SDQpconduct1, TRUE ~ NA_real_),
    Y21SDQpemo1_dropped = case_when(u1page >= cutoff_age ~ Y21SDQpemo1, TRUE ~ NA_real_),
    Y21SDQcconduct1_dropped = case_when(u1cage1 >= cutoff_age ~ Y21SDQcconduct1, TRUE ~ NA_real_),
    Y21SDQcemo1_dropped = case_when(u1cage1 >= cutoff_age ~ Y21SDQcemo1, TRUE ~ NA_real_),
    Y21MFQc1_dropped = case_when(u1cage1 >= cutoff_age ~ Y21MFQc1, TRUE ~ NA_real_),
    Y26SDQcconduct1_dropped = case_when(zmhage1 >= cutoff_age ~ Y26SDQcconduct1, TRUE ~ NA_real_),
    Y26SDQcemo1_dropped = case_when(zmhage1 >= cutoff_age ~ Y26SDQcemo1, TRUE ~ NA_real_),
    Y26MFQc1_dropped = case_when(zmhage1 >= cutoff_age ~ Y26MFQc1, TRUE ~ NA_real_), 
    
    # Modify the original columns to set them to NA if age exceeds cutoff
    Y16SDQpconduct1 = case_when(ppbhage >= cutoff_age ~ NA_real_, TRUE ~ Y16SDQpconduct1),
    Y16SDQcconduct1 = case_when(pcbhage1 >= cutoff_age ~ NA_real_, TRUE ~ Y16SDQcconduct1),
    Y16SDQcemo1 = case_when(pcbhage1 >= cutoff_age ~ NA_real_, TRUE ~ Y16SDQcemo1),
    Y16MFQc1 = case_when(pcbhage1 >= cutoff_age ~ NA_real_, TRUE ~ Y16MFQc1),
    Y21SDQpconduct1 = case_when(u1page >= cutoff_age ~ NA_real_, TRUE ~ Y21SDQpconduct1),
    Y21SDQpemo1 = case_when(u1page >= cutoff_age ~ NA_real_, TRUE ~ Y21SDQpemo1),
    Y21SDQcconduct1 = case_when(u1cage1 >= cutoff_age ~ NA_real_, TRUE ~ Y21SDQcconduct1),
    Y21SDQcemo1 = case_when(u1cage1 >= cutoff_age ~ NA_real_, TRUE ~ Y21SDQcemo1),
    Y21MFQc1 = case_when(u1cage1 >= cutoff_age ~ NA_real_, TRUE ~ Y21MFQc1)
    
    # NOTE (16/12/26): Y26 scores are NOT set to NA here any more.
    # Y26 is not used in the growth models (script 3), and script 7b needs parents' Y26 scores
    # to compare parents with non-parents. The Y26 _dropped columns above are still needed for 7b.
    
  
  )


##Should be 0 after removal of postnatal data
# NOTE (16/12/26): changed from Y26 to Y21, because Y26 is no longer set to NA
df %>%
  filter(!is.na(Y21MFQc1) & u1cage1 >= cutoff_age) %>%
  count()


## For these observations of withchild — we need time elapsed 
## from prechild questionnaire to age at first birth
# Have to do it for child reports and parent reports and teacher reports
# Define the mapping for teacher-report waves, variables, and age columns
teacher_wave_info <- list(
  list(wave = "12", age_var = "ltqage1", sdq_vars = c("Y12SDQtconduct1", "Y12SDQtemo1")),
  list(wave = "9",  age_var = "itage1",  sdq_vars = c("Y9SDQtconduct1",  "Y9SDQtemo1")),
  list(wave = "7",  age_var = "gtqage1", sdq_vars = c("Y7SDQtconduct1",  "Y7SDQtemo1"))
)

# Initialize the columns
df$Teachertime_elapsedQtoAgeatfirstbirth <- NA_real_
df$Teacher_wave_used <- NA_character_

# Loop over each wave and fill sequentially
for (info in teacher_wave_info) {
  age_col <- info$age_var
  sdq_cols <- info$sdq_vars
  wave_label <- info$wave
  
  df <- df %>%
    mutate(
      Teachertime_elapsedQtoAgeatfirstbirth = if_else(
        is.na(Teachertime_elapsedQtoAgeatfirstbirth) &
          Havechildbywave26 == 1 &
          rowSums(!is.na(across(all_of(sdq_cols)))) > 0 &  # if any SDQ var non-missing
          !is.na(.data[[age_col]]),
        ageatfirstbirth - .data[[age_col]],                # calculate difference
        Teachertime_elapsedQtoAgeatfirstbirth
      ),
      Teacher_wave_used = if_else(
        is.na(Teacher_wave_used) &
          Havechildbywave26 == 1 &
          rowSums(!is.na(across(all_of(sdq_cols)))) > 0 &
          !is.na(.data[[age_col]]),
        paste0("Wave_", wave_label),
        Teacher_wave_used
      )
    )
}

# Check results
df %>%
  filter(!is.na(Teachertime_elapsedQtoAgeatfirstbirth)) %>%
  select(ageatfirstbirth, ltqage1, itage1, gtqage1, Teachertime_elapsedQtoAgeatfirstbirth, Teacher_wave_used) %>%
  arrange(Teachertime_elapsedQtoAgeatfirstbirth) %>%
  head(50)

# Describe final distribution
describe(df$Teachertime_elapsedQtoAgeatfirstbirth)


#Repeat for parent-reports 
# Define the mapping for waves, variables, and age columns
parent_wave_info <- list(
  list(wave = "21", age_var = "u1page", sdq_vars = c("Y21SDQpconduct1", "Y21SDQpemo1")),
  list(wave = "16", age_var = "ppbhage", sdq_vars = c("Y16SDQpconduct1")),
  list(wave = "12", age_var = "lpqage", sdq_vars = c("Y12SDQpconduct1", "Y12SDQpemo1")),
  # NOTE (17/12/26): added age 9, which was missing by mistake. icpage = age when parent AND child booklets were completed at 9
  list(wave = "9",  age_var = "icpage", sdq_vars = c("Y9SDQpconduct1", "Y9SDQpemo1")),
  list(wave = "7",  age_var = "gpbage", sdq_vars = c("Y7SDQpconduct1", "Y7SDQpemo1")),
  list(wave = "4",  age_var = "dtwbage1", sdq_vars = c("Y4SDQpconduct1", "Y4SDQpemo1"))
)


# Initialize column
df$Parenttime_elapsedQtoAgeatfirstbirth <- NA_real_

# Loop over each wave and fill sequentially
for (info in parent_wave_info) {
  age_col <- info$age_var
  sdq_cols <- info$sdq_vars
  
  df <- df %>%
    mutate(
      Parenttime_elapsedQtoAgeatfirstbirth = if_else(
        is.na(Parenttime_elapsedQtoAgeatfirstbirth) &
          Havechildbywave26 == 1 &
          (
            rowSums(!is.na(across(all_of(sdq_cols)))) > 0  # if any SDQ var non-missing
          ) &
          !is.na(.data[[age_col]]),
        ageatfirstbirth - .data[[age_col]],
        Parenttime_elapsedQtoAgeatfirstbirth
      )
    )
}

# Check the result
describe(df$Parenttime_elapsedQtoAgeatfirstbirth)

#Child reports
# Define the mapping for child-report waves, variables, and age columns
child_wave_info <- list(
  list(wave = "21", age_var = "u1cage1", sdq_vars = c("Y21SDQcconduct1", "Y21SDQcemo1")),
  list(wave = "16", age_var = "pcbhage1", sdq_vars = c("Y16SDQcconduct1", "Y16SDQcemo1")),
  list(wave = "12", age_var = "lcqage1", sdq_vars = c("Y12SDQcconduct1", "Y12SDQcemo1")),
  list(wave = "9",  age_var = "icpage", sdq_vars = c("Y9SDQcconduct1", "Y9SDQcemo1")))

# Initialize the column
df$Childtime_elapsedQtoAgeatfirstbirth <- NA_real_

# Loop over each wave and fill sequentially
for (info in child_wave_info) {
  age_col <- info$age_var
  sdq_cols <- info$sdq_vars
  
  df <- df %>%
    mutate(
      Childtime_elapsedQtoAgeatfirstbirth = if_else(
        is.na(Childtime_elapsedQtoAgeatfirstbirth) &
          Havechildbywave26 == 1 &
          rowSums(!is.na(across(all_of(sdq_cols)))) > 0 &  # if any SDQ var non-missing
          !is.na(.data[[age_col]]),
        ageatfirstbirth - .data[[age_col]],  # calculate difference
        Childtime_elapsedQtoAgeatfirstbirth  # otherwise keep existing value
      )
    )
}

# Optional: Check results
describe(df$Childtime_elapsedQtoAgeatfirstbirth)


#View the dropped cases
describe(df$Y26SDQcconduct1_dropped)
describe(df$ageatfirstbirth)
table(df$ageatfirstbirth)
sd(df$ageatfirstbirth, na.rm = TRUE)

#Export dataframe-df as csv----------
write.csv(df, 'Earlyparenthood-cleaned.csv')

