# -------------------------------------------------------------------------------
# Mental health problems and early parenthood
# Script 2 = Descriptives 
# Data file: /Users/meredith/Desktop/Early parenthood project/3. Data analysis/Datasets/Earlyparenthood-cleaned.csv, missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: SDQ and MFQ at any age, Child vs. no child. 
# Date: 23/07/26
# ----------------------------------------------------------------------------------------------------------------------

setwd("/Users/meredith/Desktop/Early parenthood project/3. Data analysis/")

# Clear environment (run this at the start of a session to delete everything in your R environment - this can be useful)
rm(list = ls())

# install and load R packages that you will use this session
library (OpenMx)
library(psych)
library(mvtnorm)
library(psych)
library(foreign)
library(tidyverse)
library (dplyr)
library(lavaan)
library(openxlsx)
library(ggplot2)
library(corrplot)
library(tableone)

library(pwr)
pwr.f2.test(u = 3, f2 = 0.02, sig.level = 0.05, v = 861)


# 1. Read csv data into R -----------------------------------------------------
data<- read.csv("Datasets/Earlyparenthood-cleaned.csv") # with value labels

# For this analysis we will only be using withchild labelled as 0 and 1 (ignore those -90, -99)
data$Havechildbywave21[data$Havechildbywave21== -90 | data$Havechildbywave21 == -99] <- NA
data$Havechildbywave26[data$Havechildbywave26 == -90 | data$Havechildbywave26 == -99] <- NA

# Provide visualisation of how many people have a child by wave 26-----------------------
# For these plots we want to exclude NAs

# Remove rows with NAs in 'Havechildbywave26' column
withchildcounts_clean <- data %>%
  filter(!is.na(Havechildbywave26))

# Count occurrences of each value (1 and 0)
withchildcounts_clean <- withchildcounts_clean %>%
  count(Havechildbywave26) %>%
  mutate(percentage = n / sum(n) * 100)


table(data$ageatfirstbirth)
table(data$Havechildbywave26)
table(data$sex1 ==1 & data$cotedsagechl > 30)
table(data$cotedsagechl)

# Create the pie chart for withchild
ggplot(withchildcounts_clean, aes(x = "", y = n, fill = factor(Havechildbywave26))) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar(theta = "y") +
  labs(fill = "Has at least one child", 
       title = "Propotion of TEDS participants with a child by the age of 30 ") +
  theme_void() +
  geom_text(aes(label = paste0(round(percentage, 1), "%")), 
            position = position_stack(vjust = 0.5), size = 5) +
  theme(
    plot.title = element_text(hjust = -1 , size = 14, face = "bold"),  # Center title, bold, and blue
    legend.position = "right",  # Position legend on the right
    plot.background = element_rect(fill = "white", color = NA) 
  ) +
  scale_fill_manual(values = c("skyblue3", "skyblue"))  # Custom colors for 0 and 1

ggsave("/Users/meredith/Desktop/Early parenthood project/4. Results/Descriptives /Withchildpiechart.png", bg = "white")

# Calculate percentages and get source for withchild == 1
percentage_data <- data %>%
  filter(Havechildbywave26 == 1) %>%  # Filter for withchild == 1
  group_by(Havechildbywave26_source) %>%  # Group by source
  summarize(count = n()) %>%
  mutate(percentage = count / sum(count) * 100) %>%
  ungroup()

# Create the pie chart for the sources
# Define colors for specific sources
source_colors <- c("Child 21 parent" = "deepskyblue4",
                   "Child 21 self" = "deepskyblue3",
                   "Child 21 twin" = "deepskyblue",
                   "Child 26 self" = "cadetblue2",
                   "Coddington 16" = "darkturquoise",
                   "Coddington 21" = "cyan4",
                   "Coddington 26" = "cadetblue",
                   "Coteds" = "lightblue2",
                   "Pregnancy 21 parent" = "darkseagreen4",
                   "Pregnancy 21 self" = "darkseagreen3",
                   "Pregnancy 21 twin" = "darkseagreen1",
                   "Pregnancy 26 self" = "aquamarine3")

ggplot(percentage_data, aes(x = "", y=count, fill = Havechildbywave26_source)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  labs(fill = "Source", title = "Where did reports of a child come from?") +
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.8 , size = 14, face = "bold"),
    legend.position = "right"
  ) +
  scale_fill_manual(values=source_colors)

ggsave("/Users/meredith/Desktop/Early parenthood project/4. Results/Descriptives /Childsourcespiechart.png", bg= "white")


#Table 1. Demographics-----
# Define the variables to include in the table
summary(data$zmhage1)
summary(data$ageatfirstbirth)
sd(data$ageatfirstbirth, na.rm = TRUE)


categorical_vars <- c("sex1", "aethnic")
continuous_vars <- c("ases", "zmhage1")

# Define the grouping variable (i.e., whether they have a child)
grouping_var <- "Havechildbywave26"

# Create the table
table1 <- CreateTableOne(vars = c(categorical_vars, continuous_vars), 
                         strata = grouping_var, 
                         data = data, 
                         factorVars = categorical_vars, 
                         test = TRUE,
                         argsNormal = list(var.equal = FALSE),         # Welch's t-test because unequal obs
                         argsExact = list(simulate.p.value = TRUE))    # Fisher's exact test unequal obs 

print(table1, showAllLevels = TRUE)
table1_df <- as.data.frame(print(table1, showAllLevels = TRUE))
write.xlsx(table1_df, "/Users/meredith/Desktop/Early parenthood project/4. Results/Descriptives /Demographic_table.xlsx",  rowNames = TRUE, colNames = TRUE)


#Table 2. Descriptives----Describe and check my Ns for each timepoint

#datwide <- data %>%
#  filter(random == 0) # select only twins given 0 on 'random' variable

# Install and load the necessary package
library(e1071)

# Your vector of variable names
datadescribe <- c("Y4SDQpconduct1", "Y4SDQpemo1", "Y7SDQpconduct1", "Y7SDQpemo1", 
                  "Y7SDQtconduct1", "Y7SDQtemo1", "Y9SDQpconduct1", "Y9SDQpemo1", 
                  "Y9SDQcconduct1", "Y9SDQcemo1", "Y9SDQtconduct1", "Y9SDQtemo1", 
                  "Y12SDQpconduct1", "Y12SDQpemo1", "Y12SDQcconduct1", "Y12SDQcemo1", 
                  "Y12SDQtconduct1", "Y12SDQtemo1", "Y16SDQpconduct1", "Y16SDQcconduct1", 
                  "Y16SDQcemo1", "Y21SDQpconduct1", "Y21SDQpemo1", "Y21SDQcconduct1", 
                  "Y21SDQcemo1", "Y26SDQcconduct1", "Y26SDQcemo1")

data[datadescribe] <- lapply(data[datadescribe], function(x) as.numeric(as.character(x)))
# Scale the selected columns in your data frame
data[datadescribe] <- scale(data[datadescribe])
describe(data$Y4SDQpconduct1)

# Create an empty data frame to store the results
summary_df <- data.frame(
  Variable = character(),
  N = integer(),
  Min = numeric(),
  Max = numeric(),
  Skewness = numeric(),
  Kurtosis = numeric(),
  stringsAsFactors = FALSE
)

# Loop through each variable in 'datadescribe' and calculate statistics
for (var_name in datadescribe) {
  # Check if the variable exists in the data frame
  if (var_name %in% names(data)) {
    # Calculate the number of non-missing values (N)
    N_val <- sum(!is.na(data[[var_name]]))
    
    # Calculate the minimum and maximum values
    min_val <- min(data[[var_name]], na.rm = TRUE)
    max_val <- max(data[[var_name]], na.rm = TRUE)
    
    # Calculate skewness and kurtosis
    skew_val <- skewness(data[[var_name]], na.rm = TRUE)
    kurt_val <- kurtosis(data[[var_name]], na.rm = TRUE)
    
    # Add the results to the data frame
    summary_df <- rbind(summary_df, data.frame(
      Variable = var_name,
      N = N_val,
      Min = min_val,
      Max = max_val,
      Skewness = skew_val,
      Kurtosis = kurt_val,
      stringsAsFactors = FALSE
    ))
  } else {
    cat("Variable", var_name, "not found in the data frame.\n")
  }
}

# Print the resulting summary data frame
#! Remember to rename variables so it make sense

print(summary_df)
write.xlsx(summary_df, "/Users/meredith/Desktop/Early parenthood project/4. Results/Descriptives / DescriptivesVariablesv2_311025.xlsx",  rowNames = TRUE, colNames = TRUE)






