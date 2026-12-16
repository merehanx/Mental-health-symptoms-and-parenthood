# -------------------------------------------------------------------------------
# Mental health problems and early parenthood
# Script 4 = Create scatterplots and perform correlations
# Data file: /Users/meredith/Desktop/Early parenthood project/3. Data analysis/Datasets/Earlyparenthood-cleaned.csv, missing values are 'NA', Data is wide (scores ending with 1= twin1, 2=twin2)
# Phenotype: SDQ and MFQ at any age, Child vs. no child. 
# Date: 24/08/26
# ----------------------------------------------------------------------------------------------------------------------

setwd("/Users/meredith/Desktop/Early parenthood project/3. Data analysis/")

# Clear environment (run this at the start of a session to delete everything in your R environment - this can be useful)
rm(list = ls())

# install and load R packages that you will use this session
library(psych)
library(mvtnorm)
library(foreign)
library(tidyverse)
library(lavaan)
library(openxlsx)
library(ggplot2)
library(corrplot)
library(Hmisc)  # For rcorr function to calculate correlations and p-values
library(ltm)
library(reshape2)
library(dplyr)

#----------------------
#Read data
data<- read.csv("Datasets/Earlyparenthood-LGCMscoresv4_240826.csv") # with value labels

# Need to scale predictors for analysis----
# Not z-standardised
vars <- c("Extinterceptparent", "Extinterceptself", "Extinterceptteacher", "Emoslopeparent16", "Emointerceptparent16",
          "Extslopeparent16", "Extinterceptparent16", "Emointerceptself16", "Emoslopeself16",
          "Extslopeparent", "Extslopeself", "Extslopeteacher","Emointerceptparent", "Emointerceptself", "Emointerceptteacher", 
          "Emoslopeparent", "Emoslopeself", "Emoslopeteacher", "EPDSTotal")


data[vars] <- scale(data[vars])

#Run descriptive for LGCM 
hist(data$Extinterceptparent)
describe(data$Extinterceptparent)
hist(data$Extinterceptself)
hist(data$Extinterceptteacher) #Non-normal, right skewed/positive
hist(data$Extinterceptparent16)


hist(data$Extslopeparent)
hist(data$Extslopeparent16)
hist(data$Extslopeself)
describe(data$Extslopeself)
hist(data$Extslopeteacher)

hist(data$Emointerceptparent) #non-normal, right skewed/positive
hist(data$Emointerceptself)
hist(data$Emointerceptself16)

hist(data$Emoslopeparent)
hist(data$Emoslopeself)
hist(data$Emoslopeteacher) #non-normal, left skewed/negative

hist(data$ageatfirstbirth) #odd distribution, you get three peaks - before 18, early 20s, late 20s.
describe(data$ageatfirstbirth)


#Count how many twins we have if age-at-first-birth is =<26
Wave26only <-data %>% 
  filter(ageatfirstbirth <= 26 & !is.na(Havechildbywave26))

# For this analysis we will only be using Havechildbywave26 labelled as 0 and 1 (ignore those -90, -99)
data$Havechildbywave21[data$Havechildbywave21== -90 | data$Havechildbywave21 == -99] <- NA
data$Havechildbywave26[data$Havechildbywave26 == -90 | data$Havechildbywave26 == -99] <- NA


# Run correlations with age-at-first-birth, intercept, slope, with child
# Correlation Matrix 


# Correlation Matrix 
# Pearson can handle both 1 continuous and 1 binary variable 

datacorr <- data[, c('Havechildbywave26',
                     'Extinterceptparent', 'Extslopeparent',
                     'Extinterceptteacher', 'Extslopeteacher',
                     'Extinterceptself', 'Extslopeself',
                     'Emointerceptparent', 'Emoslopeparent',
                     'Emointerceptteacher', 'Emoslopeteacher',
                     'Emointerceptself', 'Emoslopeself',
                     "EPDSTotal")]


# Step 2: Compute correlation matrix and p-values using Hmisc::rcorr
cor_results <- rcorr(as.matrix(datacorr), type = "pearson")
Correlate <- cor_results$r  # Extract correlation matrix
p_values <- cor_results$P   # Extract p-value matrix

# Step 3: Modified function to add stars based on p-values, handling NA values
add_stars <- function(r_value, p_value) {
  if (is.na(p_value)) {
    return(format(round(r_value, 3), nsmall = 3))  # Return the correlation without stars if p-value is NA
  } else if (p_value < 0.001) {
    return(paste0(format(round(r_value, 3), nsmall = 3), "***"))
  } else if (p_value < 0.01) {
    return(paste0(format(round(r_value, 3), nsmall = 3), "**"))
  } else if (p_value < 0.05) {
    return(paste0(format(round(r_value, 3), nsmall = 3), "*"))
  } else {
    return(format(round(r_value, 3), nsmall = 3))
  }
}

# Step 4: Apply stars to the correlation matrix
Correlate_with_stars <- matrix(NA, nrow = nrow(Correlate), ncol = ncol(Correlate))
for (i in 1:nrow(Correlate)) {
  for (j in 1:ncol(Correlate)) {
    Correlate_with_stars[i, j] <- add_stars(Correlate[i, j], p_values[i, j])
  }
}

# Step 5: Convert to a data frame
C_df <- as.data.frame(Correlate_with_stars)
rownames(C_df) <- rownames(Correlate)
colnames(C_df) <- colnames(Correlate)

# Step 6: Add row names as a variable and reorder columns
C_df$Variable <- rownames(C_df)
C_df <- C_df[, c(ncol(C_df), 1:(ncol(C_df) - 1))]

# Step 7: Print the correlation matrix with stars
print(C_df)

#Rename the variables for readability in manuscript
C_df <- C_df %>%
  mutate(Variable= recode(Variable, "Extinterceptparent" = "Conduct intercept parent-report", "Extinterceptself" = "Conductintercept self-report", "Extinterceptteacher" = "Conductintercept teacher-report", 
                          "Extslopeparent" ="Conductslope parent-report", "Extslopeself" ="Conductslope self-report", "Extslopeteacher" ="Conductslope teacher-report", "Emointerceptparent" ="Emotional intercept parent-report", "Emointerceptself" = "Emotional intercept self-report", "Emointerceptteacher"= "Emotional intercept teacher-report", 
                          "Emoslopeparent" = "Emotional slope parent-report", "Emoslopeself" ="Emotional slope self-report", "Emoslopeteacher" = "Emotional slope teacher-report", "EPDSTotal" = "CoTEDS EPDS total"))


# Step 8: Write to an Excel file
write.xlsx(C_df, '/Users/meredith/Desktop/Early parenthood project/4. Results/Aim1-Agecutoff/CorrelationMat-LGCM-continuousvar-wholedataset-271025.xlsx', rowNames = FALSE)



#Create scatterplots-------------------------------------

# 1. Conduct 
# Select the necessary columns for intercepts and slopes
# Select the relevant columns for each reporter
parent_ext_intercept <- dplyr::select(data, ageatfirstbirth,Extinterceptparent)
self_ext_intercept <- dplyr::select(data, ageatfirstbirth,Extinterceptself)
teacher_ext_intercept <- dplyr::select(data,ageatfirstbirth,Extinterceptteacher)

parent_ext_slope <- dplyr::select(data, ageatfirstbirth, Extslopeparent)
self_ext_slope <- dplyr::select(data, ageatfirstbirth, Extslopeself)
teacher_ext_slope <- dplyr::select(data, ageatfirstbirth, Extslopeteacher)

# Create scatter plot for Extinterceptparent
ggplot(parent_ext_intercept, aes(x = Extinterceptparent , y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="cyan4") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "darkslategray3") + # Optional trend line
  labs(title = "Externalizing Mean (Parent) and age at First Birth",
       x = "Externalizing Intercept (Parent)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_ExtIntercept_Parent.png")

# Create scatter plot for Extintercept self-report
ggplot(self_ext_intercept, aes(x = Extinterceptself, y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="burlywood1") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "burlywood3") + # Optional trend line
  labs(title = "Externalizing Mean (Self) and age at First Birth",
       x = "Externalizing Intercept (Self)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_ExtIntercept_Self.png")

# Create scatter plot for Extintercept teacher-report
ggplot(teacher_ext_intercept, aes(x = Extinterceptteacher, y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="darkseagreen3") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "darkseagreen4") + # Optional trend line
  labs(title = "Externalizing Mean (Teacher) and age at First Birth",
       x = "Externalizing Intercept (Teacher)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_ExtIntercept_Teacher.png")

# Create scatter plot for Extslopeparent
ggplot(parent_ext_slope, aes(x = Extslopeparent , y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="cyan4") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "darkslategray3") + # Optional trend line
  labs(title = "Externalizing Slope (Parent) and age at First Birth",
       x = "Externalizing Slope (Parent)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_ExtSlope_Parent.png")

# Create scatter plot for Extintercept self-report
ggplot(self_ext_slope, aes(x = Extslopeself, y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="burlywood1") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "burlywood3") + # Optional trend line
  labs(title = "Externalizing Slope (Self) and age at First Birth",
       x = "Externalizing Slope (Self)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_ExtSlope_Self.png")

# Create scatter plot for Extintercept teacher-report
ggplot(teacher_ext_slope, aes(x = Extslopeteacher, y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="darkseagreen3") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "darkseagreen4") + # Optional trend line
  labs(title = "Externalizing Slope (Teacher) and age at First Birth",
       x = "Externalizing Slope (Teacher)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_ExtSlope_Teacher.png")

# 2. Emotional scatterplots---------------

# Select the necessary columns for intercepts and slopes
# Select the relevant columns for each reporter
parent_emo_intercept <- dplyr::select(data, ageatfirstbirth, Emointerceptparent)
self_emo_intercept <- dplyr::select(data, ageatfirstbirth, Emointerceptself)
teacher_emo_intercept <- dplyr::select(data, ageatfirstbirth, Emointerceptteacher)

parent_emo_slope <- dplyr::select(data, ageatfirstbirth, Emoslopeparent)
self_emo_slope <- dplyr::select(data, ageatfirstbirth, Emoslopeself)
teacher_emo_slope <- dplyr::select(data, ageatfirstbirth, Emoslopeteacher)

# Create scatter plot for Emointerceptparent
ggplot(parent_emo_intercept, aes(x = Emointerceptparent , y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="cyan4") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "darkslategray3") + # Optional trend line
  labs(title = "Emotional Mean (Parent) and age at First Birth",
       x = "Emotional Intercept (Parent)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_EmoIntercept_Parent.png")

# Create scatter plot for Emointercept self-report
ggplot(self_emo_intercept, aes(x = Emointerceptself, y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="burlywood1") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "burlywood3") + # Optional trend line
  labs(title = "Emotional Mean (Self) and age at First Birth",
       x = "Emotional Intercept (Self)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_EmoIntercept_Self.png")

# Create scatter plot for Extintercept teacher-report
ggplot(teacher_emo_intercept, aes(x = Emointerceptteacher, y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="darkseagreen3") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "darkseagreen4") + # Optional trend line
  labs(title = "Emootional Mean (Teacher) and age at First Birth",
       x = "Externalizing Intercept (Teacher)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_EmoIntercept_Teacher.png")

# Create scatter plot for EmoSlopeparent
ggplot(parent_emo_slope, aes(x = Emoslopeparent , y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="cyan4") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "darkslategray3") + # Optional trend line
  labs(title = "Emotional Slope (Parent) and age at First Birth",
       x = "Emotional Slope (Parent)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_EmoSlope_Parent.png")

# Create scatter plot for Emointercept self-report
ggplot(self_emo_slope, aes(x = Emoslopeself, y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="burlywood1") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "burlywood3") + # Optional trend line
  labs(title = "Emotional Slope(Self) and age at First Birth",
       x = "Emotional Slope (Self)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_EmoSlope_Self.png")

# Create scatter plot for Emoslope teacher-report
ggplot(teacher_emo_slope, aes(x = Emoslopeteacher, y = ageatfirstbirth)) +
  geom_point(size = 1.5, color="darkseagreen3") +                  # Scatter plot points
  geom_smooth(method = "lm", se = FALSE, color = "darkseagreen4") + # Optional trend line
  labs(title = "Emotional slope (Teacher) and age at First Birth",
       x = "Emotional Slope (Teacher)",
       y = "Age at First Birth") +
  theme_light() +
  theme(plot.title=element_text(size=16, hjust = 0.5, face = "bold")) 

# Save plot to a file (optional)
ggsave("ScatterPlot_EmoSlope_Teacher.png")


# Perform a Welch's T-test (variance and sample size are unequal across two-groups) for LGCM -------------------
# Like the correlation matrix, we will compare no child group with each yearly cut-off 
summary(data$ageatfirstbirth) #lowest 16.1, highest 29.7
summary(data$ageatfirstbirth <= 18 & !is.na(data$Emointerceptparent)) #We only have 9 obs 

# Define your list of variables to compare (mental health factor scores)
# Place the same models together 

variables <- c('Extinterceptparent', 'Extslopeparent',
               'Extinterceptteacher', 'Extslopeteacher',
               'Extinterceptself', 'Extslopeself',
               'Emointerceptparent', 'Emoslopeparent',
               'Emointerceptteacher', 'Emoslopeteacher',
               'Emointerceptself', 'Emoslopeself')

# Define the different age groups for comparisons (before age 28, 27, 26....)
age_limits <- c( 30, 29, 28, 27, 26, 25, 24, 23, 22, 21, 20, 19, 18)

# Initialize an empty list to store results for all comparisons
t_test_results <- list()

# Loop through each age group and run t-tests
for (age in age_limits) {
  
# Create the subset for participants with first child before the specific age
before_age <- data %>% filter(Havechildbywave26 == 1 & ageatfirstbirth <= age)
  
# Subset for participants with no child
no_child <- data %>% filter(Havechildbywave26 == 0)
  
# Create an empty list to store t-test results for each age group
age_group_results <- list()
  
# Loop through each variable and perform t-test
    for (var in variables) {
# Perform the t-test for the specific mental health factor score
  t_test_result <- t.test(before_age[[var]], no_child[[var]], var.equal = FALSE)
  
  # Calculate sample sizes
  N_child <- sum(!is.na(before_age[[var]]))
  N_no_child <- sum(!is.na(no_child[[var]]))
    
# Extract and store the t-test results in a data frame
    result <- data.frame(
    Age_Comparison = paste0("No Child vs. Child", age), 
    Age_Comparison_Label = paste0("No Child vs. Child", age, " (N=", N_child, " vs ", N_no_child, ")"),  # for legend text or labeling
    Variable = var,                                        # Mental health variable
    t_value = t_test_result$statistic,                     # t-statistic
    p_value = t_test_result$p.value,                       # p-value
    mean_child = mean(before_age[[var]], na.rm = TRUE),    # Mean for 'before age X' group
    mean_no_child = mean(no_child[[var]], na.rm = TRUE),   # Mean for 'no child' group
    conf_low = t_test_result$conf.int[1],                  # Lower bound of confidence interval
    conf_high = t_test_result$conf.int[2],                  # Upper bound of confidence interval
    N_child = N_child,
    N_no_child = N_no_child
    
    )

# Append result to the list for this age group
    age_group_results[[var]] <- result
  }
  
# Combine all results for this age group into one data frame
    age_group_df <- do.call(rbind, age_group_results)
  
# Add this age group's results to the overall list of t-test results
    t_test_results[[paste0("Before_", age)]] <- age_group_df
}

# Combine all results into one data frame
final_t_test_results <- do.call(rbind, t_test_results)

# Write the results to an Excel file 
write.xlsx(final_t_test_results, "/Users/meredith/Desktop/Early parenthood project/4. Results/Aim2-LGCM and earlyparenthood/t_test_comparisons30to18.xlsx")

# Print a message confirming save
cat("T-test results for multiple comparisons saved to 't_test_comparisons.xlsx'\n")

# Plot the results of the T-test to visualise -------------

#Rename the variables for readability in manuscript
final_t_test_results <- final_t_test_results %>%
  mutate(Variable= recode(Variable, "Extinterceptparent" = "Conduct intercept parent-report", "Extinterceptself" = "Conduct intercept self-report", "Extinterceptteacher" = "Conduct intercept teacher-report", 
          "Extslopeparent" ="Conduct slope parent-report", "Extslopeself" ="Conduct slope self-report", "Extslopeteacher" ="Conduct slope teacher-report", "Emointerceptparent" ="Emotional intercept parent-report", "Emointerceptself" = "Emotional intercept self-report", "Emointerceptteacher"= "Emotional intercept teacher-report", 
          "Emoslopeparent" = "Emotional slope parent-report", "Emoslopeself" ="Emotional slope self-report", "Emoslopeteacher" = "Emotional slope teacher-report"))

# Create a new column to split into "Conduct" vs "Emotional"
final_t_test_results <- final_t_test_results %>%
  mutate(MentalHealthType = case_when(
    str_detect(Variable, "Conduct intercept parent-report") ~ "Conduct parent-report",
    str_detect(Variable, "Conduct slope parent-report") ~ "Conduct parent-report",
    
    str_detect(Variable, "Emotional intercept parent-report") ~ "Emotional parent-report",
    str_detect(Variable, "Emotional slope parent-report") ~ "Emotional parent-report",
    
    str_detect(Variable, "Conduct intercept self-report") ~ "Conduct self-report",
    str_detect(Variable, "Conduct slope self-report") ~ "Conduct self-report",
    
    str_detect(Variable, "Emotional intercept self-report") ~ "Emotional self-report",
    str_detect(Variable, "Emotional slope self-report") ~ "Emotional self-report",
    
    str_detect(Variable, "Conduct intercept teacher-report") ~ "Conduct teacher-report",
    str_detect(Variable, "Conduct slope teacher-report") ~ "Conduct teacher-report",
    
    str_detect(Variable, "Emotional intercept teacher-report") ~ "Emotional teacher-report",
    str_detect(Variable, "Emotional slope teacher-report") ~ "Emotional teacher-report"
    
  ))

# Create another column to split into "Intercept" vs "Slope"
final_t_test_results <- final_t_test_results %>%
  mutate(MeasurementType = case_when(
    str_detect(Variable, "intercept") ~ "Intercept",
    str_detect(Variable, "slope") ~ "Slope"
  ))

# Set the 'Variable' as a factor and arrange it in the correct order
final_t_test_results$Variable <- factor(final_t_test_results$Variable, 
                                        levels = c("Conduct intercept parent-report", 
                                                   "Conduct slope parent-report",
                                                   "Conduct intercept self-report", 
                                                   "Conduct slope self-report", 
                                                   "Conduct intercept teacher-report", 
                                                   "Conduct slope teacher-report", 
                                                   "Emotional intercept parent-report", 
                                                   "Emotional slope parent-report", 
                                                   "Emotional intercept self-report", 
                                                   "Emotional slope self-report", 
                                                   "Emotional intercept teacher-report", 
                                                   "Emotional slope teacher-report"))

# Create a plot to compare the mean differences with confidence intervals
# Colours for slopes and intercepts be different 

# Now you can plot the graph
ggplot(final_t_test_results, 
       aes(x = MeasurementType, 
           y = mean_child - mean_no_child, 
           color = Age_Comparison)) +
  geom_point(position = position_dodge(width = 0.5), size = 2.5) +
  geom_errorbar(aes(ymin = conf_low, ymax = conf_high), 
                width = 0.3, position = position_dodge(width = 0.5)) +
  labs(
    title = "T-test Mean Differences in Mental Health Between Those Who Entered Parenthood and Those Who Remained Childless by Age 30",
    x = "Measurement Type",
    y = "Mean Difference (Entered parenthood - Childless)",
    color = "Age Comparison Groups"
  ) +
  scale_color_manual(
    name = "Age Comparison Groups",
    labels = function(x) {
      # replace each clean label with the version that includes Ns
      label_lookup <- final_t_test_results %>%
        group_by(Age_Comparison) %>%
        summarise(label = first(Age_Comparison_Label)) %>%
        deframe()
      label_lookup[x]
    },
    values = c("darkblue", "blue3", "cornflowerblue", "deepskyblue4", "deepskyblue3", 
               "deepskyblue", "cadetblue4", "cadetblue3", "darkslategray1", "lightskyblue3", 
               "turquoise4", "turquoise", "aquamarine2", "aquamarine", "blue")
  ) +
  theme_light() +
  theme(
    axis.text.x = element_text(size = 13),
    axis.title.x = element_text(size = 14),
    axis.text.y = element_text(size = 13),
    axis.title.y = element_text(size = 14),
    legend.text = element_text(size = 11),
    legend.title = element_text(size = 13),
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    strip.text = element_text(size = 13),
    strip.background = element_rect(fill = "slategrey")
  ) +
  facet_wrap(~ MentalHealthType, nrow = 1, scales = "free_x")


ggsave("/Users/meredith/Desktop/Early parenthood project/4. Results/Aim2-LGCM and earlyparenthood/T-test_comparisonsacross30to18.png", width =20, height = 10 , dpi = 500,)

# Plotting mean scores of those with and without children
# Reshape to long dataframe first 
plot_data <- final_t_test_results %>%
  pivot_longer(
    cols = c(mean_child, mean_no_child),
    names_to = "Group",
    values_to = "Mean"
  ) %>%
  mutate(
    Age_Cutoff = as.numeric(gsub("No Child vs. Child", "", Age_Comparison)),
    Group = recode(Group,
                   "mean_child" = "Entered Parenthood",
                   "mean_no_child" = "Childless")
  )


#Plotting 
ggplot(plot_data, aes(x = Age_Cutoff, y = Mean, color = Group)) +
  geom_line(size = 1.2) +
  geom_point(size = 2.5) +
  facet_wrap(~ Variable, scales = "free_y", ncol = 4) +
  scale_x_reverse(breaks = sort(unique(plot_data$Age_Cutoff))) +  # Age decreasing on x-axis
  labs(
    title = "Mean Mental Health Scores by Age of Parenthood Entry vs. Childless",
    x = "Age Threshold for First Child (Younger → Older)",
    y = "Mean Mental Health Score",
    color = "Group"
  ) +
  theme_light() +
  theme(
    axis.text = element_text(size = 11),
    axis.title = element_text(size = 13),
    legend.title = element_text(size = 13),
    legend.text = element_text(size = 11),
    plot.title = element_text(size = 15, hjust = 0.5, face = "bold"),
    strip.text = element_text(size = 12)
  )



# Try to plot bar graphs instead -------1) Mean difference 2) Mean sidebyside

# Filter only relevant mental health variables
target_vars <- c("Emotional intercept self-report", "Emotional intercept parent-report", 
                 "Emotional intercept teacher-report", "Emotional slope self-report",
                 "Emotional slope parent-report", "Emotional slope teacher-report")

# Filter emotional variables and add significance + Ns
subset_results <- final_t_test_results %>%
  filter(Variable %in% target_vars) %>%
  mutate(
    Age_Cutoff = as.numeric(gsub("No Child vs. Child", "", Age_Comparison)),
    Significant = ifelse(p_value < 0.05 & conf_low * conf_high > 0, "Significant", "Not Significant"),
    Variable = factor(Variable, levels = target_vars)
  )



# Define legend label lookup (maps clean labels -> versions with Ns)
# --- Create lookup for Ns legend ---
label_lookup <- final_t_test_results %>%
  group_by(Age_Comparison) %>%
  summarise(label = first(Age_Comparison_Label)) %>%
  deframe()

# --- Main plot ---
ggplot(subset_results, aes(x = factor(Age_Cutoff),
                           y = mean_child - mean_no_child)) +
  
  # Bars show significance (blue vs. grey)
  geom_bar(aes(fill = Significant),
           stat = "identity", color = "black", width = 0.8) +
  
  # Error bars
  geom_errorbar(aes(ymin = conf_low, ymax = conf_high), width = 0.25) +
  
  # Add dummy invisible points to trigger second legend (Age Comparison)
  geom_point(aes(color = Age_Comparison), size = 0, alpha = 0) +
  
  # Reference line
  geom_hline(yintercept = 0, linetype = "dashed") +
  
  # Facets
  facet_wrap(~ Variable, scales = "free_y", ncol = 3, nrow = 2) +
  
  # Fill scale for significance
  scale_fill_manual(
    values = c("Significant" = "steelblue", "Not Significant" = "lightgrey"),
    name = "Statistical Significance"
  ) +
  
  # Color scale for the second legend (Age Cutoffs with Ns)
  scale_color_manual(
    name = "Age Comparison",
    values = rep("black", length(label_lookup)), # all black (no colors)
    labels = label_lookup
  ) +
  
  # Fix y-axis range
  coord_cartesian(ylim = c(-1.2, 1.7)) +
  
  # Labels and theme
  labs(
    title = "Mean Difference in Emotional Problems by Age-of-First-Birth Threshold",
    subtitle = "Grey bars = not significant; Blue bars = significant; Ns in legend refer to group sizes",
    x = "Age-of-First-Birth Threshold (<= This Age)",
    y = "Mean Difference (Child – No Child)"
  ) +
  
  theme_light(base_size = 13) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
    axis.title.x = element_text(size = 18),
    axis.text.y = element_text(size = 16),
    plot.title = element_text(hjust = 0.5, size = 20, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 18),
    strip.text = element_text(size = 16),
    strip.background = element_rect(fill = "steelblue"),
    legend.text = element_text(size = 15),
    legend.title = element_text(size = 18),
    legend.box = "vertical",      # stack legends vertically
    legend.position = "right"     # or "bottom" if you prefer
  )



ggsave("/Users/meredith/Desktop/Early parenthood project/4. Results/Aim2-LGCM and earlyparenthood/emotionalproblems-18to30.jpg", width =20, height = 10 , dpi = 500,)


# Repeat for externalising 

# Filter only relevant mental health variables
target_vars <- c("Conduct intercept self-report", "Conduct intercept parent-report", 
                 "Conduct intercept teacher-report", "Conduct slope self-report",
                 "Conduct slope parent-report", "Conduct slope teacher-report")

# --- Create Age Comparison labels including Ns ---
label_lookup <- final_t_test_results %>%
  group_by(Age_Comparison) %>%
  summarise(label = first(Age_Comparison_Label)) %>%
  deframe()

# --- Filter for Conduct variables and mark significance ---
subset_results <- final_t_test_results %>%
  filter(Variable %in% target_vars) %>%
  mutate(
    Age_Cutoff = as.numeric(gsub("No Child vs. Child", "", Age_Comparison)),
    Significant = ifelse(p_value < 0.05 & conf_low * conf_high > 0, "Significant", "Not Significant"),
    Variable = factor(Variable, levels = target_vars)
  )

# --- Plot ---
ggplot(subset_results, aes(x = factor(Age_Cutoff),
                           y = mean_child - mean_no_child)) +
  
  geom_bar(aes(fill = Significant),
           stat = "identity", color = "black", width = 0.8) +
  
  geom_errorbar(aes(ymin = conf_low, ymax = conf_high), width = 0.25) +
  
  geom_point(aes(color = Age_Comparison), size = 0, alpha = 0) +
  
  geom_hline(yintercept = 0, linetype = "dashed") +
  
  facet_wrap(~ Variable, scales = "free_y", ncol = 3, nrow = 2) +
  
  scale_fill_manual(
    values = c("Significant" = "steelblue", "Not Significant" = "lightgrey"),
    name = "Statistical Significance"
  ) +
  
  scale_color_manual(
    name = "Age Comparison",
    values = rep("black", length(label_lookup)),
    labels = label_lookup
  ) +
  
  coord_cartesian(ylim = c(-1.3, 1.5)) +
  
  labs(
    title = "Mean Differences in Conduct Problems by Age-of-First-Birth Threshold",
    subtitle = "Grey bars indicate non-significant differences; Ns show group sample sizes for each age threshold",
    x = "Age-of-First-Birth Threshold (<= This Age)",
    y = "Mean Difference (Child – No Child)"
  ) +
  
  theme_light(base_size = 13) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
    axis.title.x = element_text(size = 18),
    axis.text.y = element_text(size = 16),
    plot.title = element_text(hjust = 0.5, size = 20, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5, size = 18),
    strip.text = element_text(size = 16),
    strip.background = element_rect(fill = "steelblue"),
    legend.text = element_text(size = 15),
    legend.title = element_text(size = 18),
    legend.box = "vertical",
    legend.position = "right"
  )


ggsave("/Users/meredith/Desktop/Early parenthood project/4. Results/Aim2-LGCM and earlyparenthood/conductproblems-18to30.jpg", 
       width = 20, height = 10, dpi = 500)







