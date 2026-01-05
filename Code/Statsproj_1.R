
############################################################
mydata$DOB = as.Date(mydata$DOB)
mydata[[11]] = as.Date(mydata$sample_date)
print(mydata)

print(mydata$ID[!is.na(mydata$NfL_CSF) & !is.na(mydata$GFAP_CSF)])
length(print(mydata$ID[!is.na(mydata$NfL_CSF) & !is.na(mydata$GFAP_CSF) & !is.na(mydata$S_NfL) & !is.na(mydata$S_GFAP) & !is.na(mydata$S_pTau217)]))

?boxplot
quartz()
boxplot(mydata$S_pTau217~diagnosis, ylab='pTau217', main='pTau217 levels')

install.packages('tidyverse')
library(tidyverse)
library(ggplot2)

pTau217_subset <- mydata %>%
  filter(!is.na(S_pTau217), !is.na(age), !is.na(sex))
length(!is.na(S_pTau217), !is.na(age), !is.na(sex))  
view(mydata)

length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD"]) # 173 - Pts w/ AD
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "NAD"]) # 80 - Pts w/ NAD
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "HC"]) # 180 - Healthy control

length(print(mydata$age[!is.na(mydata$NfL_CSF) & !is.na(mydata$GFAP_CSF) & !is.na(mydata$S_NfL) & !is.na(mydata$S_GFAP) & !is.na(mydata$S_pTau217)]))
# ages of patients without considering null values in NfL_CSF, GFAP_CSF, S_NfL, S_GFAP, S_pTau217
mean(mydata$age[!is.na(mydata$age)]) 

sum(mydata$age[!is.na(mydata$age)])/552 #mean age 71.57
mydata$ID[!is.na(mydata$NfL_CSF) & !is.na(mydata$GFAP_CSF) & !is.na(mydata$S_NfL) & !is.na(mydata$S_GFAP) & !is.na(mydata$S_pTau217)]
length(mydata$ID[!is.na(mydata$NfL_CSF) & !is.na(mydata$GFAP_CSF) & !is.na(mydata$S_NfL) & !is.na(mydata$S_GFAP) & !is.na(mydata$S_pTau217)]) # 67 pts that do not have null values for the biomarkers that are being considered
# range of the age of the patients
range(mydata$age[!is.na(mydata$age) & !is.na(mydata$S_pTau217) & !is.na(mydata$diagnosis)]) # 27 - 98 
mean(mydata$age[!is.na(mydata$age) & !is.na(mydata$S_pTau217) & !is.na(mydata$sex)])

#-------------------------
# let's make some subsets of data that we will be analyzing

# first, we take all patients with a sample of pTau217
pTau217_subset <- mydata %>%
  filter(!is.na(S_pTau217), !is.na(age), !is.na(sex))

print(pTau217_subset)

# how many NAD, HC, and AD we have
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD"]) # 173
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "NAD"]) # 80
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "HC"]) # 180
# male and female with alz?
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD" & pTau217_subset$sex == 0]) # 107
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD" & pTau217_subset$sex == 1]) # 66

# how many of each diagnosis group do we have <73 or >=73
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD" & pTau217_subset$age < 73]) # 68
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD" & pTau217_subset$age >= 73]) # 105

length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "NAD" & pTau217_subset$age < 73]) # 35
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "NAD" & pTau217_subset$age >= 73]) # 45

length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "HC" & pTau217_subset$age < 73]) # 136
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "HC" & pTau217_subset$age >= 73]) # 44

# add new column to pTau217_subset called "dementia_group"
pTau217_subset <- pTau217_subset %>%
  mutate(dementia_group = case_when(
    diagnosis == "AD" ~ "AD",  # If diagnosis is NAD or AD, set to "D"
    diagnosis %in% c("NAD", "HC") ~ "NA"))

pTau181_subset <- pTau217_subset %>%
  mutate(dementia_group = case_when(
    diagnosis == "AD" ~ "AD",  # If diagnosis is NAD or AD, set to "D"
    diagnosis %in% c("NAD", "HC") ~ "NA"))

# add new column to pTau181_subset called "age_group"
pTau217_subset <- pTau217_subset %>%
  mutate(age_group = case_when(
    age < 73 ~ "UNDER",  # if age is less than 73, assign "UNDER"
    age >= 73 ~ "OVER"))  # if age is 73 or greater, assign "OVER"
print(pTau217_subset)

## scatter plots (want to put age on x axis and pTau 217 on y axis, and make the dots of the scatter plot
## different colors for the 3 diagnosis)
pTau217_subset$diagnosis <- factor(pTau217_subset$diagnosis, levels = c("AD", "HC", "NAD"))
pl1 <- ggplot(pTau217_subset, aes(x = age, y = S_pTau217, color = diagnosis)) +
  geom_point() +  # Add scatter points
  labs(title = "Scatter Plot of pTau217 by Age and Diagnosis", 
       x = "Age", 
       y = "pTau217 (pg/ml)",
       color = "Diagnosis") +  # Label the legend for 'Diagnosis'
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))
pl1

## histogram of different diagnosis
# faceted by the different diagnoses
pl2 <- ggplot(pTau217_subset, aes(x = S_pTau217)) +
  geom_histogram(binwidth = 0.1, color = "black", fill = "skyblue") +
  facet_wrap(~ diagnosis) +  # Facet by diagnosis
  labs(title = "Histogram of pTau217 by Diagnosis",
       x = "pTau217 Quantification",
       y = "Frequency") +
  theme_minimal()
pl2
pTau217_subset$diagnosis <- factor(pTau217_subset$diagnosis, levels = c("HC", "AD", "NAD"))
# overlayed histograms
pl3 <- ggplot(pTau217_subset, aes(x = S_pTau217, fill = diagnosis)) +
  geom_histogram(binwidth = 0.1, alpha = 0.5, position = "identity", color = "black") +
  labs(title = "Overlayed Histogram of pTau217 by Diagnosis",
       x = "pTau217 (ug/ml)",
       y = "Frequency") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold")) +
  scale_fill_manual(values = c("AD" = "red", "NAD" = "blue", "HC" = "green"))
pl3
# histogram faceted by age of different diagnosis
pl4 <- ggplot(pTau217_subset) +
  geom_histogram(aes(x = age), binwidth = 5, fill = "lightblue", color = "black", alpha = 0.7) +
  facet_wrap(~ diagnosis) + 
  labs(title = "Histograms of Age by Diagnosis",
       x = "Age",
       y = "Frequency") +
  theme_minimal()
pl4

## box plots
# plot of pTau217 comparing 3 groups of diagnosis
pl5 <- ggplot(pTau217_subset, aes(x = diagnosis, y = S_pTau217, fill = diagnosis)) +
  geom_boxplot() +  # Create the box plot
  labs(title = "Box Plot of pTau217 by Diagnosis",
       x = "Diagnosis",
       y = "pTau217 (ug/ml)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold")) +
  scale_fill_manual(values = c("AD" = "red", "NAD" = "blue", "HC" = "green"))
pl5
# plot by age
pl6 <- ggplot(pTau217_subset, aes(x = diagnosis, y = age, fill = diagnosis)) +
  geom_boxplot() +  # Create the box plot
  labs(title = "Box Plot of Age by Diagnosis",
       x = "Diagnosis",
       y = "Age") +
  theme_minimal() +
  scale_fill_manual(values = c("AD" = "red", "NAD" = "blue", "HC" = "green"))
theme(plot.title = element_text(hjust = 0.5), plot.title.position = "plot")
pl6

# plot of pTau217 from only alz patients comparing male/female
AD_data <- pTau217_subset[pTau217_subset$diagnosis == "AD", ] # create the subset of only alz (AD) patients
AD_data$sex <- factor(AD_data$sex, levels = c(0, 1), labels = c("Female", "Male"))
head(AD_data)

pl7 <- ggplot(AD_data, aes(x = sex, y = S_pTau217, fill = sex)) +
  geom_boxplot() +
  labs(title = "Box Plot of pTau217 in AD Patients by Sex",
       x = "Sex",
       y = "pTau217") +
  scale_fill_manual(values = c("Male" = "blue", "Female" = "pink")) +  # Custom colors (CHECK WHICH IS MALE AND FEMALE)
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"))  # Center title
pl7

# now do same for NAD
NAD_data <- pTau217_subset[pTau217_subset$diagnosis == "NAD", ] # create the subset of only alz (AD) patients
NAD_data$sex <- factor(NAD_data$sex, levels = c(0, 1), labels = c("Female", "Male"))
head(NAD_data)

pl8 <- ggplot(NAD_data, aes(x = sex, y = S_pTau217, fill = sex)) +
  geom_boxplot() +
  labs(title = "Box Plot of pTau217 in NAD Patients by Sex",
       x = "Sex",
       y = "pTau217") +
  scale_fill_manual(values = c("Male" = "blue", "Female" = "pink")) +  # Custom colors (CHECK WHICH IS MALE AND FEMALE)
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"))  # Center title
pl8

## instead of doing them separately, I can just work with the whole table
## and put them side-by-side using facet wrap

pTau217_subset$sex <- factor(pTau217_subset$sex, levels = c(0,1), labels = c("Female","Male"))
pTau217_subset$diagnosis <- factor(pTau217_subset$diagnosis, levels = c("AD", "NAD", "HC"))

## boxplot
pl_sex_217 <- ggplot(pTau217_subset, aes(x = sex, y = S_pTau217, fill = sex)) +
  geom_boxplot() +
  labs(title = "Box Plot of pTau217 by Sex and Diagnosis",
       x = "Sex",
       y = "pTau217") +
  scale_fill_manual(values = c( "Female" = "pink", "Male" = "blue")) +  # Custom colors
  facet_wrap(~ diagnosis, scales = "free_y") +  # Facet by diagnosis
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),  # Center title
        strip.text = element_text(size = 14),   # Customize facet label size
        axis.title = element_text(size = 14))   # Customize axis title size
pl_sex_217

# plot comparing pTau217 for age group and dementia group
# create the boxplots
pTau217_subset$age_group <- factor(pTau217_subset$age_group, levels = c("UNDER", "OVER"))

ggplot(pTau217_subset %>% filter(dementia_group %in% c("AD", "NA")), # make it a LOGICAL vector
       aes(x = dementia_group, y = S_pTau217, fill = dementia_group)) +
  geom_boxplot() +
  labs(title = "S_pTau217 Comparison by Age Group and Dementia", 
       x = "Dementia Group", 
       y = "S_pTau217 Value") +
  scale_fill_manual(values = c("AD" = "red", "NA" = "blue")) +
  facet_wrap(~ age_group) +  # facet by the 'age_group' column (under 73 vs over 73)
  theme_minimal() #+
#theme(plot.title = element_text(hjust = 0.5))

# plot of pTau 217 from only HC patients comparing male/female
# decided to wait on this one

## -----------------------------------------------------------------------------
# first, we take all patients with a sample of pTau231
pTau231_subset <- my_data %>%
  filter(!is.na(S_pTau231), !is.na(age), !is.na(sex))

print(pTau231_subset)

# how many NAD, HC, and AD we have
length(pTau231_subset$diagnosis[pTau231_subset$diagnosis == "AD"]) # 137
length(pTau231_subset$diagnosis[pTau231_subset$diagnosis == "NAD"]) # 67
length(pTau231_subset$diagnosis[pTau231_subset$diagnosis == "HC"]) # 111
# male and female with alz?
length(pTau231_subset$diagnosis[pTau231_subset$diagnosis == "AD" & pTau231_subset$sex == 0]) # 89 - female
length(pTau231_subset$diagnosis[pTau231_subset$diagnosis == "AD" & pTau231_subset$sex == 1]) # 48 - male

## scatter plots (want to put age on x axis and pTau 231 on y axis, and make the dots of the scatter plot
## different colors for the 3 diagnosis)
pl1a <- ggplot(pTau231_subset, aes(x = age, y = S_pTau231, color = diagnosis)) +
  geom_point() +  # Add scatter points
  labs(title = "Scatter Plot of pTau231 by Age and Diagnosis", 
       x = "Age", 
       y = "pTau231 Quantification",
       color = "Diagnosis") +  # Label the legend for 'Diagnosis'
  theme_minimal()  # Use a minimal theme for a clean plot
pl1a

# overlayed histograms
pl3a <- ggplot(pTau231_subset, aes(x = S_pTau231, fill = diagnosis)) +
  geom_histogram(binwidth = 0.3, alpha = 0.5, position = "identity", color = "black") +
  labs(title = "Overlayed Histogram of pTau231 by Diagnosis",
       x = "pTau231 Quantification",
       y = "Frequency") +
  theme_minimal() +
  scale_fill_manual(values = c("AD" = "red", "NAD" = "blue", "HC" = "green"))
pl3a

## box plots
# plot of pTau231 comparing 3 groups of diagnosis
pl5a <- ggplot(pTau217_subset, aes(x = diagnosis, y = S_pTau231, fill = diagnosis)) +
  geom_boxplot() +  # Create the box plot
  labs(title = "Box Plot of pTau231 by Diagnosis",
       x = "Diagnosis",
       y = "pTau231 Quantification") +
  theme_minimal() +
  scale_fill_manual(values = c("AD" = "red", "NAD" = "blue", "HC" = "green"))
pl5a

## -----------------------------------------------------------------------------
# first, we take all patients with a sample of pTau181
pTau181_subset <- mydata %>%
  filter(!is.na(S_pTau181), !is.na(age), !is.na(sex))

print(pTau181_subset)

# how many NAD, HC, and AD we have
length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "AD"]) # 171
length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "NAD"]) # 89
length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "HC"]) # 159

# how many of each diagnosis group do we have <73 or >=73
length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "AD" & pTau181_subset$age < 73]) # 67
length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "AD" & pTau181_subset$age >= 73]) # 104

length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "NAD" & pTau181_subset$age < 73]) # 35
length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "NAD" & pTau181_subset$age >= 73]) # 54

length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "HC" & pTau181_subset$age < 73]) # 123
length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "HC" & pTau181_subset$age >= 73]) # 36

# add new column to pTau181_subset called "dementia_group"
pTau181_subset <- pTau181_subset %>%
  mutate(dementia_group = case_when(
    diagnosis %in% c("NAD", "AD") ~ "D",  # If diagnosis is NAD or AD, set to "D"
    diagnosis == "HC" ~ "HC"))
print(pTau181_subset)

# add new column to pTau181_subset called "age_group"
pTau181_subset <- pTau181_subset %>%
  mutate(age_group = case_when(
    age < 73 ~ "UNDER",  # if age is less than 73, assign "UNDER"
    age >= 73 ~ "OVER"))  # if age is 73 or greater, assign "OVER"
print(pTau181_subset)

# male and female with alz?
length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "AD" & pTau181_subset$sex == 0]) # 107 - female
length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "AD" & pTau181_subset$sex == 1]) # 64 - male

## scatter plots (want to put age on x axis and pTau 231 on y axis, and make the dots of the scatter plot
## different colors for the 3 diagnosis)
pTau181_subset$diagnosis <- factor(pTau181_subset$diagnosis, levels = c("AD", "HC", "NAD"))
pl1b <- ggplot(pTau181_subset, aes(x = age, y = S_pTau181, color = diagnosis)) +
  geom_point() +  # Add scatter points
  labs(title = "Scatter Plot of pTau181 by Age and Diagnosis", 
       x = "Age", 
       y = "pTau181 (pg/ml)",
       color = "Diagnosis") +  # Label the legend for 'Diagnosis'
  theme_minimal() +  # Use a minimal theme for a clean plot
  theme(plot.title = element_text(face = "bold"))
pl1b

# overlayed histograms
pl3b <- ggplot(pTau181_subset, aes(x = S_pTau181, fill = diagnosis)) +
  geom_histogram(binwidth = 0.2, alpha = 0.5, position = "identity", color = "black") +
  labs(title = "Overlayed Histogram of pTau181 by Diagnosis",
       x = "pTau181 Quantification",
       y = "Frequency") +
  theme_minimal() +
  scale_fill_manual(values = c("AD" = "red", "NAD" = "blue", "HC" = "green"))
pl3b

## box plots
# plot of pTau181 comparing 3 groups of diagnosis
pl5b <- ggplot(pTau181_subset, aes(x = diagnosis, y = S_pTau181, fill = diagnosis)) +
  geom_boxplot() +  # Create the box plot
  labs(title = "Box Plot of pTau181 by Diagnosis",
       x = "Diagnosis",
       y = "pTau181 (ug/ml)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold")) +
  scale_fill_manual(values = c("AD" = "red", "NAD" = "blue", "HC" = "green"))
pl5b

mean_value_AD_181 <- mean(pTau181_subset$S_pTau181[pTau181_subset$diagnosis == "AD"])
sd_value_AD_181 <- sd(pTau181_subset$S_pTau181[pTau181_subset$diagnosis == "AD"])
cat("Mean:", mean_value_AD_181, "\nStD:", sd_value_AD_181)
cat("Standard Deviation:", sd_value_AD_181, "\n")

## box plots
# plot of pTau181 comparing 2 groups of dementia (YES dementia or healthy control)
pl5b <- ggplot(pTau181_subset, aes(x = diagnosis, y = S_pTau181, fill = diagnosis)) +
  geom_boxplot() +  # Create the box plot
  labs(title = "Box Plot of pTau181 by Diagnosis",
       x = "Diagnosis",
       y = "pTau181 Quantification") +
  theme_minimal() +
  scale_fill_manual(values = c("AD" = "red", "NAD" = "blue", "HC" = "green"))
pl5b

## box plots -- plot D vs. HC quantification side-by-side separated by age groups
under_73_data_181 <- pTau181_subset %>% filter(age_group == "UNDER")
over_73_data_181 <- pTau181_subset %>% filter(age_group == "OVER")

# filter for dementia (D) vs healthy controls (HC)
under_73_data_181 <- under_73_data_181 %>% filter(dementia_group %in% c("D", "HC"))
over_73_data_181 <- over_73_data_181 %>% filter(dementia_group %in% c("D", "HC"))

# create the boxplot
pTau181_subset$age_group <- factor(pTau181_subset$age_group, levels = c("UNDER", "OVER"))

ggplot(pTau181_subset %>% filter(dementia_group %in% c("D", "HC")), # make it a LOGICAL vector
       aes(x = dementia_group, y = S_pTau181, fill = dementia_group)) +
  geom_boxplot() +
  labs(title = "S_pTau181 Comparison by Age Group and Dementia", 
       x = "Dementia Group", 
       y = "S_pTau181 Value") +
  scale_fill_manual(values = c("D" = "red", "HC" = "blue")) +
  facet_wrap(~ age_group) +  # facet by the 'age_group' column (Under 73 vs Over 73)
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

## boxplot comparing for sex
pTau181_subset$sex <- factor(pTau181_subset$sex, levels = c(0,1), labels = c("Female","Male"))
pTau181_subset$diagnosis <- factor(pTau181_subset$diagnosis, levels = c("AD", "NAD", "HC"))

## boxplot
pl_sex_181 <- ggplot(pTau181_subset, aes(x = sex, y = S_pTau181, fill = sex)) +
  geom_boxplot() +
  labs(title = "Box Plot of pTau181 by Sex and Diagnosis",
       x = "Sex",
       y = "pTau217") +
  scale_fill_manual(values = c( "Female" = "pink", "Male" = "blue")) +  # Custom colors
  facet_wrap(~ diagnosis, scales = "free_y") +  # Facet by diagnosis
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),  # Center title
        strip.text = element_text(size = 14),   # Customize facet label size
        axis.title = element_text(size = 14))   # Customize axis title size
pl_sex_181

## -----------------------------------------------------------------------------
# now create subset for NfL
NfL_subset <- mydata %>%
  filter(!is.na(NfL_CSF), !is.na(S_NfL), !is.na(age), !is.na(sex))
print(NfL_subset)

# changing diagnosis and sex variables to factor for easier plotting/comparison
NfL_subset$sex <- factor(NfL_subset$sex, levels = c(0,1), labels = c("Female","Male"))
NfL_subset$diagnosis <- factor(NfL_subset$diagnosis, levels = c("AD", "NAD", "HC"))

NfL_subset_long <- NfL_subset %>%
  pivot_longer(cols = c(NfL_CSF, S_NfL), 
               names_to = "measurement_method", 
               values_to = "NfL_value")

NfL_subset_long$diagnosis <- factor(NfL_subset_long$diagnosis, levels = c("AD", "NAD", "HC"))
NfL_subset_long$sex <- factor(NfL_subset_long$sex, levels = c(0, 1), labels = c("Female", "Male"))


# numbers from NfL subset
## AD
length(NfL_subset$ID[NfL_subset$diagnosis == "AD"]) # 76
# male
length(NfL_subset$ID[NfL_subset$diagnosis == "AD" & NfL_subset$sex == "Male"]) # 76
# female
## NAD
# male
# female
## HC
# male
# female


# create the boxplot
pl_NfL_diag <- ggplot(NfL_data_long, aes(x = sex, y = NfL_value, fill = sex)) +
  geom_boxplot() +
  labs(title = "Box Plot of NfL Levels by Sex and Diagnosis",
       x = "Sex",
       y = "NfL Value") +
  scale_fill_manual(values = c("Female" = "pink", "Male" = "blue")) +  # Custom colors
  facet_wrap(~ diagnosis + measurement_method, scales = "free_y", ncol = 2) +  # Facet by diagnosis and method
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),  # Center title
        strip.text = element_text(size = 14),   # Customize facet label size
        axis.title = element_text(size = 14))   # Customize axis title size
pl_NfL_diag #####$#### LOOKS REALLY BAD UNTIL WE CAN DO LOG TRANSFORMATION OF THE DATA

# create the plot for NfL_CSF
pl_CSF <- ggplot(NfL_subset, aes(x = sex, y = NfL_CSF, fill = sex)) +
  geom_boxplot() +
  labs(title = "Box Plot of NfL (CSF) by Sex and Diagnosis",
       x = "Sex",
       y = "NfL (CSF)") +
  scale_fill_manual(values = c("Female" = "pink","Male" = "blue")) +
  facet_wrap(~ diagnosis, scales = "free_y") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
        strip.text = element_text(size = 14),
        axis.title = element_text(size = 14))

# Create the plot for S_NfL - NfL by Sex and Diagnosis
pl_S_NfL <- ggplot(NfL_subset, aes(x = sex, y = S_NfL, fill = sex)) +
  geom_boxplot() +
  labs(title = "Box Plot of NfL (Blood) by Sex and Diagnosis",
       x = "Sex",
       y = "NfL (Blood)") +
  scale_fill_manual(values = c("Female" = "pink","Male" = "blue")) +
  facet_wrap(~ diagnosis, scales = "free_y") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
        strip.text = element_text(size = 14),
        axis.title = element_text(size = 14))

pl_CSF
pl_S_NfL



#---------------------------------------------------------------
### My data
setwd("/Users/giuliadivirgilio/Desktop/stat project R")
getwd()
library(readxl)
install.packages('tidyverse')
library(tidyverse)
library(ggplot2)

mydata <- read_excel("/Users/giuliadivirgilio/Desktop/stat project R/data_bio_rid.xlsx", sheet = "Sheet1")
mydata$Sex=as.factor(mydata$sex)
   #mydata <- mydata %>%
     # mutate(by_sex = ifelse(sex == 0, "Female", "Male"))
colnames(mydata)[colnames(mydata) == "sample date"] <- "sample_date"
colnames(mydata)[colnames(mydata) == "sub category"] <- "sub_category"
mydata$DOB = as.Date(mydata$DOB)
mydata[[11]] = as.Date(mydata$sample_date)

# Add a sex label column to assign Female to 0 and Male to 1
mydata$sex_label <- ifelse(mydata$sex == 0, "Female", "Male")
pTau217_subset <- ifelse(pTau217_subset$sex == 0, "Female","Male")
summary(mydata)
print(mydata)
view(mydata)
head(mydata)

# filtering the data
mydata <- mydata %>%
  filter(!is.na(age) & !is.na(S_pTau217) & !is.na(S_pTau181) & !is.na(sex) & !is.na(diagnosis))
mydata$diagnosis <- factor(mydata$diagnosis, levels = c("AD", "NAD", "HC"))

length(mydata$ID)

print(mydata)
view(mydata)
table(mydata$by_sex)
summary(mydata)

print(mydata$ID[!is.na(mydata$NfL_CSF) & !is.na(mydata$GFAP_CSF)])
length(print(mydata$ID[!is.na(mydata$NfL_CSF) & !is.na(mydata$GFAP_CSF) & !is.na(mydata$S_NfL) & !is.na(mydata$S_GFAP) & !is.na(mydata$S_pTau217) & !is.na(mydata$diagnosis)]))

pTau217_sex <- mydata %>%
  filter(!is.na(S_pTau217), !is.na(age), !is.na(sex))



view(mydata)
length(mydata[mydata$diagnosis == "AD"])
summary(mydata)


# how many patients per dignosis in mydata
length(mydata$ID[mydata$diagnosis])
length(mydata$ID[mydata$diagnosis == "AD"]) #169
length(mydata$ID[mydata$diagnosis == "NAD"]) # 77
length(mydata$ID[mydata$diagnosis == "HC"]) # 158
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD"])



# pTau217 subset
pTau217_subset = mydata %>%
  filter(!is.na(S_pTau217), !is.na(age), !is.na(sex))
length(!is.na(S_pTau217), !is.na(age), !is.na(sex))  
head(pTau217_subset)
str(pTau217_subset)
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD",])
pTau217_subset       
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD"])



# pTau181 subset

pTau181_subset <- mydata %>%
  filter(!is.na(S_pTau181), !is.na(age), !is.na(sex))
pTau181_subset
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "NAD"])
length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD",])


# dementia subset



# ---------------
# boxplot of pTau217 by age, maybe violin plot, 
# 2. check for normality w/ Shapiro test: if the data is normal, t-test
# if not normal, wilcoxon test
# 
# 3. 


#summary by sex
summary_stats <-  mydata %>%
  group_by(sex) %>%
  summarise(
    count = n(),
    mean = mean(S_pTau217, na.rm = TRUE),
    median = median(S_pTau217, na.rm = TRUE),
    sd = sd(S_pTau217, na.rm = TRUE),
    min = min(S_pTau217, na.rm = TRUE),
    max = max(S_pTau217, na.rm = TRUE),
    IQR = IQR(S_pTau217, na.rm = TRUE)
  )
summary_stats




# pTau217 boxplot by sex

p1 <- ggplot(mydata, aes(x = sex_label, y = S_pTau217, fill = sex_label)) +
  geom_boxplot(outlier.shape = NA) +
  labs( title = "Levels of pTau217 by sex",
        x = 'Sex',
        y = 'pTau217 (µg/ml)',
        fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = 'bold'))

p1

# violin plot pTau217 by sex
p2 <- ggplot(mydata, aes(x = sex_label, y = S_pTau217, fill = sex_label)) +
  geom_violin(outlier.shape = NA) +
  labs( title = "Levels of pTau217 by sex",
        x = 'Sex',
        y = 'pTau217 (µg/ml)',
        fill = 'Sex') +
  theme_minimal()

p2

# 
#dementias_subset <- mydata %>%
 # filter(!is.na(S_pTau217), !is.na(age), !is.na(sex) & !is.na(S-pTau281))

# the title of p3 is based on p8 (combination of p3 and p5)
p3 <- ggplot(mydata, aes(x = sex_label, y = S_pTau217, fill = sex_label)) +
  geom_boxplot(outlier.shape = NA) +
  coord_cartesian(ylim=c(0, 2.5)) +
  labs(title = "Box Plot of pTau217 vs. pTau181 by Sex and Diagnosis",
       x = "Sex",
       y = "pTau217 (ug/ml)",
       fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold")) +
  facet_wrap(~ diagnosis)
  
p3

# boh


# similar to p3 but grouped by sex, comparing pTau217 levels by diagnosis

p7 <- ggplot(mydata, aes(x = diagnosis, y = S_pTau217, fill = sex_label)) +
  geom_boxplot() +
  labs(title = "Box Plot of pTau217 by Sex and Diagnosis",
       x = "Diagnosis",
       y = "pTau217 (ug/ml)",
       fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold")) +
  facet_wrap(~ sex_label)
p7


view(mydata)


p4 <- ggplot(mydata, aes(x = S_pTau217, fill = sex_label)) +
  geom_histogram(alpha = 0.8, bins = 40, binwidth = 1) +
  labs(title = "Histogram of pTau217 by Sex and Diagnosis",
       x = "pTau217 (µg/ml)",
       y = 'Frequency ',
       fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold")) +
  facet_wrap(~ diagnosis) +
  scale_fill_manual(values = c("Female" = "salmon", "Male" = "cornflowerblue"))

p4

length(mydata$sex[mydata$sex == "0"]) # 232 female patients; there's 34% more females than males
length(mydata$sex[mydata$sex == "1"]) # 172 male patients

# check for normality
shapiro.test(mydata$S_pTau217[mydata$sex_label == "Female"])
shapiro.test(mydata$S_pTau217[mydata$sex_label == "Male"])

ggplot(mydata, aes(sample = S_pTau217)) +
  geom_qq() +
  geom_qq_line() +
  facet_wrap(~sex_label) +
  labs(title = "QQ Plot of pTau217 by Sex")

t.test(mydata, pTau217 ~ sex_label)

#pTau217 vs pTau281 by sex, grouped by diagnosis

p5 <-  ggplot(mydata, aes(x = sex_label, y = S_pTau181, fill = sex_label)) +
  geom_boxplot(outlier.shape = NA) +
  coord_cartesian(ylim=c(0, 7)) +
  labs(x = "Sex",
       y = "pTau181 (ug/ml)",
       fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold")) +
  facet_wrap(~ diagnosis)
p5

# p3 + p5
install.packages("patchwork")
library(patchwork)
p8 <- p3 | p5

p8

p6 <- ggplot(mydata, aes(x1 = sex_label, x2 = diagnosis, 
                         y1 = S_pTau217, 
                         #y2 = S_pTau181,
                         fill =sex_label)) +
  geom_boxplot() +
  labs(title = 'Diagnoses by Sex',
       x = 'Diagnosis by Sex',
       y = 'pTau217',
       fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = 'bold')) +
  facet_wrap(~ diagnosis)
p6

# Outliers ?
pTau217_out = boxplot.stats(mydata$S_pTau217)$out
mydata
pTau217_out = boxplot.stats(mydata$S_pTau217)$out
pTau217_out
dem_out = boxplot.stats(mydata$S_pTau217)$out
pTau181_out = boxplot.stats(mydata$S_pTau181)$out
pTau181_out


pTau217_subset$diagnosis <- factor(mydata$diagnosis, levels = c("AD", "NAD", "HC"))
view(mydata)
# AD outliers
# plot of pTau217 from only alz patients comparing male/female
AD_data = pTau217_subset[pTau217_subset$diagnosis == "AD", ] # create the subset of only alz (AD) patients
AD_data$sex <- factor(AD_data$sex, levels = c(0, 1), labels = c("Female", "Male"))
head(AD_data)

AD_data
str(AD_data)

length(AD_data)
##############
AD_outliers = boxplot(AD_data$S_pTau217, plot=FALSE)$out
AD_outliers

# NAD outliers
NAD_data = pTau217_subset[pTau217_subset$diagnosis == "NAD", ] # create the subset of only alz (AD) patients
NAD_data$sex <- factor(NAD_data$sex, levels = c(0, 1), labels = c("Female", "Male"))
head(NAD_data)
length(NAD_data)
#############
NAD_outliers = boxplot(NAD_data, plot=FALSE)$out

# HC outliers
HC_data = pTau217_subset[pTau217_subset$diagnosis == "HC", ]
HC_data$sex <- factor(HC_data$sex, levels = c(0, 1), labels = c("Female", "Male"))
head(HC_data)
length(HC_data)
############ error
HC_outliers = boxplot(HC_data,plot=FALSE)$out

# remove outliers ###############
AD_data.sel = AD_data[!AD_data$S_pTau217 %in% AD_outliers,]
NAD_data.sel = NAD_data[!NAD_data %in% NAD_outliers]
HC_data.sel = HC_data[!HC_data %in% HC_outliers]



###### ?
view(pTau181_subset)
mydata_dem <- mydata %>%
  mutate(dementia_group = case_when(
    diagnosis == "AD" ~ "AD",  # If diagnosis is NAD or AD, set to "D"
    diagnosis %in% c("NAD", "HC") ~ "NA"))
view(mydata_dem)


