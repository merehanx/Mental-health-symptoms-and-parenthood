# -------------------------------------------------------------------------------
# Mental health problems and early parenthood
# Script 5 = Make bar graph for ACE estimates 
# Data file: /Users/meredith/Desktop/Early parenthood project/4. Results/Aim3-ACE twin models/uni_ACE_Combined_111024.csv, missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: Age-at-first-birth, Withchild, emotional intercept x3 reporters, emotional slope x3 reporters, externalizing intercept x3 reporters, externalizing slope x3 reporters
# Modified by Meredith Han

# ----------------------------------------------------------------------------------------------------------------------

# Install packages 
library(OpenMx)
library(psych)
library(foreign)
library(Hmisc)
library(dplyr)
library(ggplot2)
library(tidyr)
library(paletteer) #for colour schemes

# Clear research environment 
rm(list = ls())

setwd("/Users/meredith/Desktop/Early parenthood project/4. Results/Aim3-ACE twin models/Univariate/")
outFileStem <- '/Users/meredith/Desktop/Early parenthood project/4. Results/Aim3-ACE twin models/Univariate/'


# Read in datafile 
data<- read.csv("uni_ACE_cont_combined_250826.csv") # with value labels
# Convert data to long format for ggplot2
# First rename the columns
data <- rename(data, A=h2, C=c2, E=e2 )

#data_mentalhealth <- (data$extinterceptparent)

data_mentalhealth <- subset(data, Variable %in% c("Extinterceptparent", "Extslopeparent",
                     "Extinterceptteacher", "Extslopeteacher",
                     "Extinterceptself", "Extslopeself",
                     "Emointerceptparent", "Emoslopeparent",
                     "Emointerceptteacher", "Emoslopeteacher",
                     "Emointerceptself", "Emoslopeself", 
                     "Extinterceptparent_slopeparent", "Extinterceptself_slopeself", "Extinterceptteacher_slopeteacher", "Emointerceptparent_slopeparent", "Emointerceptself_slopeself", "Emointerceptteacher_emoslopeteacher",
                     "Havechildbywave26"))

#Rename variables for readability in mansucript:
data_mentalhealth <- data_mentalhealth %>%
  mutate(Variable= recode(Variable, "Extinterceptparent" = "Externalising intercept parent-report", "Extinterceptself" = "Externalising intercept self-report", "Extinterceptteacher" = "Externalising intercept teacher-report", 
                          "Extslopeparent" ="Externalising slope parent-report", "Extslopeself" ="Externalising slope self-report", "Extslopeteacher" ="Externalising slope teacher-report", "Emointerceptparent" ="Internalising intercept parent-report", "Emointerceptself" = "Internalising intercept self-report", 
                           "Emointerceptteacher"= "Internalising intercept teacher-report",
                           "Extinterceptparent_slopeparent" = "Externalising slope x intercept parent",
                           "Extinterceptself_slopeself" = "Externalising slope x intercept self-report",
                           "Extinterceptteacher_slopeteacher" = "Externalising slope x intercept teacher-report",
                           "Emointerceptparent_slopeparent" = "Internalising slope x intercept parent-report",
                           "Emointerceptself_slopeself" = "Internalising slope x intercept self-report",
                           "Emointerceptteacher_emoslopeteacher" = "Internalising slope x intercept teacher-report",
                           "Emoslopeparent" = "Internalising slope parent-report",
                           "Emoslopeself" = "Internalising slope self-report",
                           "Emoslopeteacher" = "Internalising slope teacher-report",
                           "Havechildbywave26" = "Entered parenthood"))


data_longmentalhealth <- gather(data_mentalhealth, key = "Component", value = "Estimate", A, C, E, na.rm = TRUE)

#Cannot plot age-at-first-birth because inaccurate- its only using both concordant twins -----

#Create One plot for: Mental Health Trajectories + Havechildbywave26 ---------

#Create the plot--------
# Create the stacked bar plot
ggplot(data_longmentalhealth, aes(x = Variable, y = Estimate, fill = Component)) +
  geom_bar(stat = "identity") +  # Stacked bars by default
  geom_text(aes(label = round(Estimate, 2)), 
            position = position_stack(vjust = 0.5), 
            size = 4, color = "black") +  # Add values on the bars
  labs(title = "Univariate ACE Estimates of Mental Health Trajectories", 
       y = "Proportion of Variance", x = "Variables") +
  scale_fill_manual(values = c("A" = "deepskyblue4", "C" = "deepskyblue3", "E" = "cadetblue3")) +  # Correct color mapping
  theme_light() +
  theme(axis.text.y = element_text(hjust = 1, size =12.5),
        axis.text.x = element_text(size = 12.5), # Adjust y-axis label text for readability
        plot.title=element_text(size=16, hjust = 0.5, face = "bold")) +
  coord_flip()  # Flip the coordinates

# Save plot to a file (optional)
ggsave("ACE-Allvariables-Bar.png")

# Make sup material version of the table 
data_clean <- data %>%
  mutate(
    h2_CI = ifelse(
      is.na(A) | is.na(h2.CI.lower) | is.na(h2.CI.upper),
      NA,
      sprintf("%.2f (%.2f, %.2f)", A, h2.CI.lower, h2.CI.upper)
    ),
    c2_CI = ifelse(
      is.na(C) | is.na(c2.CI.lower) | is.na(c2.CI.upper),
      NA,
      sprintf("%.2f (%.2f, %.2f)", C, c2.CI.lower, c2.CI.upper)
    ),
    e2_CI = ifelse(
      is.na(E) | is.na(e2.CI.lower) | is.na(e2.CI.upper),
      NA,
      sprintf("%.2f (%.2f, %.2f)", E, e2.CI.lower, e2.CI.upper)
    )
  )

# Check output
head(data[, c("Variable", "h2_CI", "c2_CI", "e2_CI")])

# Save to Excel
write.xlsx(data_clean, 
           "TwinModelResults_formatted.xlsx")

cat("Saved to TwinModelResults_formatted.xlsx\n")




#Make bargraph using ggplot 
# get the palette
my_colors <- paletteer::paletteer_d("nationalparkcolors::Acadia")
#https://pmassicotte.github.io/paletteer_gallery/
