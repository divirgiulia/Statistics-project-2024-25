
setwd("/Users/giuliadivirgilio/Desktop/stat project R")
getwd()
summary(mydata)
library(readxl)
library(tidyverse)
library(ggplot2)


# don't use any of the code below apart from the first line, which should be used in the "Import Data and Clean" script and then save the final result as your table "mydata"
mydata <- read_excel("/Users/giuliadivirgilio/Desktop/stat project R/data_bio_rid.xlsx", sheet = "Sheet1")
#mydata$Gender=as.factor(mydata$sex)
#mydata$Sex=as.factor(mydata$sex)
#mydata <- mydata %>%
#  mutate(by_sex = ifelse(sex == 0, "Female", "Male"))
#colnames(mydata)[colnames(mydata) == "sample date"] <- "sample_date"
#colnames(mydata)[colnames(mydata) == "sub category"] <- "sub_category"
#mydata$DOB = as.Date(mydata$DOB)
#mydata[[11]] = as.Date(mydata$sample_date)
#print(mydata)
#view(mydata)
#table(mydata$by_sex)



# now you can bring in the mydata table, which I did here just by making it equal to my table that i got from the "Import Data and Clean" script
mydata = mydata_new



# we make our subset using all rows with
pTau217_subset <- mydata %>%
  filter(!is.na(S_pTau217), !is.na(age), !is.na(sex))

pTau181_subset <- mydata %>%
  filter(!is.na(S_pTau181), !is.na(age), !is.na(sex))

# check the values match
n.AD.217 = length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "AD"]) # 173 
n.NAD.217 = length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "NAD"]) # 80
n.HC.217 = length(pTau217_subset$diagnosis[pTau217_subset$diagnosis == "HC"]) # 180
n.AD.217  #amount of pts with AD in the pTau217 subset 
n.NAD.217
n.HC.217



# check the values match
n.AD.181 = length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "AD"]) # 171
n.NAD.181 = length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "NAD"]) # 89
n.HC.181 = length(pTau181_subset$diagnosis[pTau181_subset$diagnosis == "HC"]) # 159
n.AD.181 #amount of pts with AD from the pTau181 subset
n.NAD.181
n.HC.181

# if both don't match, and your 'mydata' variable is the one outputted from the "Import Data and Clean" script, text me

#this line changes the sex column to type "factor" rather than "int", which allows you to assign labels as female/male
#it just means that you can check for female or male by using 0 and 1 but now you can also check using "Female" or "Male"
pTau217_subset$sex <- factor(pTau217_subset$sex, levels = c(0, 1), labels = c("Female", "Male"))
pTau181_subset$sex <- factor(pTau181_subset$sex, levels = c(0, 1), labels = c("Female", "Male"))

# check that these values match!
length(pTau217_subset$diagnosis[pTau217_subset$sex == "Female"]) # 255
length(pTau217_subset$diagnosis[pTau217_subset$sex == "Male"]) # 178
length(pTau181_subset$diagnosis[pTau181_subset$sex == "Female"]) # 239
length(pTau181_subset$diagnosis[pTau181_subset$sex == "Male"]) # 180
# check that these values match!


# now can go on

############################# ORIGINAL PLOTS ###################################
install.packages("patchwork")
library(patchwork)
# boxplot of all PTAU217 compared by SEX
quartz()
ggplot(pTau217_subset, aes(x = sex, y = S_pTau217, fill = sex)) +    # replaced "mydata" with "pTau217_subset"
geom_boxplot() +                                                             # also replaced "sex_label" with "sex" because now it's a labeled
labs( title = "Levels of pTau217 by sex",                                    # and removed the outlier.shape = NA from boxplot
        x = 'Sex',                                                             # so that you can do the same later and see if the remove of outliers was successful
        y = 'pTau217 (µg/ml)',
        fill = 'Sex') +
theme_minimal() +
theme(plot.title = element_text(face = 'bold'))

pl1 <- ggplot(pTau217_subset, aes(x = sex, y = S_pTau217, fill = sex)) +    # replaced "mydata" with "pTau217_subset"
  geom_boxplot() +                                                             # also replaced "sex_label" with "sex" because now it's a labeled
  labs( title = "Levels of pTau217 by sex",                                    # and removed the outlier.shape = NA from boxplot
        x = 'Sex',                                                             # so that you can do the same later and see if the remove of outliers was successful
        y = 'pTau217 (µg/ml)',
        fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = 'bold'))
pl1

# boxplot of all PTAU181 compared by SEX
quartz()
ggplot(pTau181_subset, aes(x = sex, y = S_pTau181, fill = sex)) +    # replaced "mydata" with "pTau181_subset"
  geom_boxplot() +                                                             # also replaced "sex_label" with "sex" because now it's a labeled
  labs( title = "Levels of pTau181 by sex",                                    # and removed the outlier.shape = NA from boxplot
        x = 'Sex',                                                             # so that you can do the same later and see if the remove of outliers was successful
        y = 'pTau181 (µg/ml)',
        fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = 'bold'))

pl2 <- ggplot(pTau181_subset, aes(x = sex, y = S_pTau181, fill = sex)) +    # replaced "mydata" with "pTau181_subset"
  geom_boxplot() +                                                             # also replaced "sex_label" with "sex" because now it's a labeled
  labs( title = "Levels of pTau181 by sex",                                    # and removed the outlier.shape = NA from boxplot
        x = 'Sex',                                                             # so that you can do the same later and see if the remove of outliers was successful
        y = 'pTau181 (µg/ml)',
        fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = 'bold'))
pl2

p1A <- (pl1 + pl2) +
  plot_layout(guides = "collect") # to have a shared legend
p1A
###################### SIMPLIFY DATA TO REMOVE OUTLIERS ########################

# for removing outliers, I would now suggest that you separate each data into their own sets
# sets: AD, F; AD, M; NAD, F; NAD, M; HC, F; HC, M (6 total)
# to put them all together in the same plot, use par() -- I'll show you -- then you don't need to use one table with everything in order to put them in one separated plot

AD.F.data.pTau217 = pTau217_subset$S_pTau217[pTau217_subset$diagnosis == "AD" & pTau217_subset$sex == "Female"]
AD.M.data.pTau217 = pTau217_subset$S_pTau217[pTau217_subset$diagnosis == "AD" & pTau217_subset$sex == "Male"]
NAD.F.data.pTau217 = pTau217_subset$S_pTau217[pTau217_subset$diagnosis == "NAD" & pTau217_subset$sex == "Female"]
NAD.M.data.pTau217 = pTau217_subset$S_pTau217[pTau217_subset$diagnosis == "NAD" & pTau217_subset$sex == "Male"]
HC.F.data.pTau217 = pTau217_subset$S_pTau217[pTau217_subset$diagnosis == "HC" & pTau217_subset$sex == "Female"]
HC.M.data.pTau217 = pTau217_subset$S_pTau217[pTau217_subset$diagnosis == "HC" & pTau217_subset$sex == "Male"]

length(AD.F.data.pTau217) # 107
length(AD.M.data.pTau217) # 66 (sum = 173) -- this checks out with the value above (line 39)
length(NAD.F.data.pTau217) # 32
length(NAD.M.data.pTau217) # 48 (sum = 80) -- this checks out with the value above (line 39)
length(HC.F.data.pTau217) # 116
length(HC.M.data.pTau217) # 64 (sum = 180) -- this checks out with the value above (line 39)

######################## NOW TO REMOVE OUTLIERS ################################

# find outliers' values
AD.F.data.pTau217.outliers = boxplot(AD.F.data.pTau217,plot=FALSE)$out
AD.M.data.pTau217.outliers = boxplot(AD.M.data.pTau217,plot=FALSE)$out

NAD.F.data.pTau217.outliers = boxplot(NAD.F.data.pTau217,plot=FALSE)$out
NAD.M.data.pTau217.outliers = boxplot(NAD.M.data.pTau217,plot=FALSE)$out

HC.F.data.pTau217.outliers = boxplot(HC.F.data.pTau217,plot=FALSE)$out
HC.M.data.pTau217.outliers = boxplot(HC.M.data.pTau217,plot=FALSE)$out

# remove outliers
AD.F.data.pTau217.sel = AD.F.data.pTau217[!AD.F.data.pTau217 %in% AD.F.data.pTau217.outliers]
AD.M.data.pTau217.sel = AD.M.data.pTau217[!AD.M.data.pTau217 %in% AD.M.data.pTau217.outliers]

NAD.F.data.pTau217.sel = NAD.F.data.pTau217[!NAD.F.data.pTau217 %in% NAD.F.data.pTau217.outliers]
NAD.M.data.pTau217.sel = NAD.M.data.pTau217[!NAD.M.data.pTau217 %in% NAD.M.data.pTau217.outliers]

HC.F.data.pTau217.sel = HC.F.data.pTau217[!HC.F.data.pTau217 %in% HC.F.data.pTau217.outliers]
HC.M.data.pTau217.sel = HC.M.data.pTau217[!HC.M.data.pTau217 %in% HC.M.data.pTau217.outliers]

# sample sizes after removing outliers for pTau217
length(AD.F.data.pTau181.sel) # 99
length(AD.M.data.pTau217.sel) # 66
length(NAD.F.data.pTau217.sel) # 32
length(NAD.M.data.pTau217.sel) # 42
length(HC.F.data.pTau217.sel)  # 107
length(HC.M.data.pTau217.sel) # 56
length(AD.F.data.pTau217.sel) + length(NAD.F.data.pTau217.sel)+length(HC.F.data.pTau217.sel) # 240 F
length(AD.M.data.pTau217.sel) + length(NAD.M.data.pTau217.sel)+length(HC.M.data.pTau217.sel) # 164 M

# Create a dataframe for each group and sex --------- pTau217
AD.F <- data.frame(Group = "AD", Sex = "Female", pTau217 = AD.F.data.pTau217.sel)
AD.M <- data.frame(Group = "AD", Sex = "Male", pTau217 = AD.M.data.pTau217.sel)

NAD.F <- data.frame(Group = "NAD", Sex = "Female", pTau217 = NAD.F.data.pTau217.sel)
NAD.M <- data.frame(Group = "NAD", Sex = "Male", pTau217 = NAD.M.data.pTau217.sel)

HC.F <- data.frame(Group = "HC", Sex = "Female", pTau217 = HC.F.data.pTau217.sel)
HC.M <- data.frame(Group = "HC", Sex = "Male", pTau217 = HC.M.data.pTau217.sel)

## pTau181





##################### PUT DATA BACK INTO SIMPLE TABLES ######################### 

# all AD
AD.data.pTau217 = data.frame( # remember this variable name as the one with all AD data (including sex) without outliers
                      "S_pTau217" = c(AD.F.data.pTau217.sel,AD.M.data.pTau217.sel),
                      "sex" = c(rep(0, times = length(AD.F.data.pTau217.sel)),rep(1, times = length(AD.M.data.pTau217.sel))),
                      "Diagnosis" = "AD"
                         )
view(AD.data.pTau217)
AD.data.pTau217$sex <- factor(AD.data.pTau217$sex, levels = c(0, 1), labels = c("Female", "Male"))

# all NAD
NAD.data.pTau217 = data.frame( # remember this variable name as the one with all NAD data (including sex) without outliers
  "S_pTau217" = c(NAD.F.data.pTau217.sel,NAD.M.data.pTau217.sel),
  "sex" = c(rep(0, times = length(NAD.F.data.pTau217.sel)),rep(1, times = length(NAD.M.data.pTau217.sel))),
  "Diagnosis" = "NAD"
)
NAD.data.pTau217$sex <- factor(NAD.data.pTau217$sex, levels = c(0, 1), labels = c("Female", "Male"))

# all HC
HC.data.pTau217 = data.frame( # remember this variable name as the one with all HC data (including sex) without outliers
  "S_pTau217" = c(HC.F.data.pTau217.sel,HC.M.data.pTau217.sel),
  "sex" = c(rep(0, times = length(HC.F.data.pTau217.sel)),rep(1, times = length(HC.M.data.pTau217.sel))),
  "Diagnosis" = "HC"
)
HC.data.pTau217$sex <- factor(HC.data.pTau217$sex, levels = c(0, 1), labels = c("Female", "Male"))
# all the numbers check out


# pTau217 no outliers
# Combine all datasets into one
pTau217_clean <- rbind(AD.data.pTau217,NAD.data.pTau217,HC.data.pTau217)
pTau217_clean

# pTau217 data with no outliers, combined

?rbind
pTau217_clean2 <- rbind(AD.data.pTau217,NAD.data.pTau217,HC.data.pTau217)
pTau217_clean2




############### the same for pTau181 - remove outliers
AD.F.data.pTau181 = pTau181_subset$S_pTau181[pTau181_subset$diagnosis == "AD" & pTau181_subset$sex == "Female"]
AD.M.data.pTau181 = pTau181_subset$S_pTau181[pTau181_subset$diagnosis == "AD" & pTau181_subset$sex == "Male"]
NAD.F.data.pTau181 = pTau181_subset$S_pTau181[pTau181_subset$diagnosis == "NAD" & pTau181_subset$sex == "Female"]
NAD.M.data.pTau181 = pTau181_subset$S_pTau181[pTau181_subset$diagnosis == "NAD" & pTau181_subset$sex == "Male"]
HC.F.data.pTau181 = pTau181_subset$S_pTau181[pTau181_subset$diagnosis == "HC" & pTau181_subset$sex == "Female"]
HC.M.data.pTau181 = pTau181_subset$S_pTau181[pTau181_subset$diagnosis == "HC" & pTau181_subset$sex == "Male"]

length(AD.F.data.pTau181) # 107
length(AD.M.data.pTau181) # 64 
length(NAD.F.data.pTau181) # 35
length(NAD.M.data.pTau181) # 54
length(HC.F.data.pTau181) # 97
length(HC.M.data.pTau181) # 62

######################## NOW TO REMOVE OUTLIERS ################################

# find outliers' values
AD.F.data.pTau181.outliers = boxplot(AD.F.data.pTau181,plot=FALSE)$out
AD.M.data.pTau181.outliers = boxplot(AD.M.data.pTau181,plot=FALSE)$out

NAD.F.data.pTau181.outliers = boxplot(NAD.F.data.pTau181,plot=FALSE)$out
NAD.M.data.pTau181.outliers = boxplot(NAD.M.data.pTau181,plot=FALSE)$out

HC.F.data.pTau181.outliers = boxplot(HC.F.data.pTau181,plot=FALSE)$out
HC.M.data.pTau181.outliers = boxplot(HC.M.data.pTau181,plot=FALSE)$out

# remove outliers
AD.F.data.pTau181.sel = AD.F.data.pTau181[!AD.F.data.pTau181 %in% AD.F.data.pTau181.outliers]
AD.M.data.pTau181.sel = AD.M.data.pTau181[!AD.M.data.pTau181 %in% AD.M.data.pTau181.outliers]

NAD.F.data.pTau181.sel = NAD.F.data.pTau181[!NAD.F.data.pTau181 %in% NAD.F.data.pTau181.outliers]
NAD.M.data.pTau181.sel = NAD.M.data.pTau181[!NAD.M.data.pTau217 %in% NAD.M.data.pTau181.outliers]

HC.F.data.pTau181.sel = HC.F.data.pTau181[!HC.F.data.pTau181 %in% HC.F.data.pTau181.outliers]
HC.M.data.pTau181.sel = HC.M.data.pTau181[!HC.M.data.pTau181 %in% HC.M.data.pTau181.outliers]

# Create a dataframe for each group and sex --------- pTau181
AD.F.181 <- data.frame(Group = "AD", Sex = "Female", pTau217 = AD.F.data.pTau181.sel)
AD.M.181 <- data.frame(Group = "AD", Sex = "Male", pTau217 = AD.M.data.pTau181.sel)

NAD.F.181 <- data.frame(Group = "NAD", Sex = "Female", pTau217 = NAD.F.data.pTau181.sel)
NAD.M.181 <- data.frame(Group = "NAD", Sex = "Male", pTau217 = NAD.M.data.pTau181.sel)

HC.F.181 <- data.frame(Group = "HC", Sex = "Female", pTau217 = HC.F.data.pTau181.sel)
HC.M.181 <- data.frame(Group = "HC", Sex = "Male", pTau217 = HC.M.data.pTau181.sel)

##################### PUT DATA BACK INTO SIMPLE TABLES ######################### 

# all AD
AD.data.pTau181 = data.frame( # remember this variable name as the one with all AD data (including sex) without outliers
  "S_pTau181" = c(AD.F.data.pTau181.sel,AD.M.data.pTau181.sel),
  "sex" = c(rep(0, times = length(AD.F.data.pTau181.sel)),rep(1, times = length(AD.M.data.pTau181.sel))),
  "Diagnosis" = "AD"
)
view(AD.data.pTau181)
AD.data.pTau181$sex <- factor(AD.data.pTau181$sex, levels = c(0, 1), labels = c("Female", "Male"))

# all NAD
NAD.data.pTau181 = data.frame( # remember this variable name as the one with all NAD data (including sex) without outliers
  "S_pTau181" = c(NAD.F.data.pTau181.sel,NAD.M.data.pTau181.sel),
  "sex" = c(rep(0, times = length(NAD.F.data.pTau181.sel)),rep(1, times = length(NAD.M.data.pTau181.sel))),
  "Diagnosis" = "NAD"
)
NAD.data.pTau181$sex <- factor(NAD.data.pTau181$sex, levels = c(0, 1), labels = c("Female", "Male"))

# all HC
HC.data.pTau181 = data.frame( # remember this variable name as the one with all HC data (including sex) without outliers
  "S_pTau181" = c(HC.F.data.pTau181.sel,HC.M.data.pTau181.sel),
  "sex" = c(rep(0, times = length(HC.F.data.pTau181.sel)),rep(1, times = length(HC.M.data.pTau181.sel))),
  "Diagnosis" = "HC"
)
HC.data.pTau181$sex <- factor(HC.data.pTau181$sex, levels = c(0, 1), labels = c("Female", "Male"))
# all the numbers check out


# pTau181 no outliers
# Combine all datasets into one
pTau181_clean <- rbind(AD.data.pTau181,NAD.data.pTau181,HC.data.pTau181)
pTau181_clean





##################### PUT DATA BACK INTO SIMPLE TABLES ######################### 

# all AD
AD.data.pTau217 = data.frame( # remember this variable name as the one with all AD data (including sex) without outliers
  "S_pTau217" = c(AD.F.data.pTau217.sel,AD.M.data.pTau217.sel),
  "sex" = c(rep(0, times = length(AD.F.data.pTau217.sel)),rep(1, times = length(AD.M.data.pTau217.sel))),
  "Diagnosis" = "AD"
)
view(AD.data.pTau217)
AD.data.pTau217$sex <- factor(AD.data.pTau217$sex, levels = c(0, 1), labels = c("Female", "Male"))

# all NAD
NAD.data.pTau217 = data.frame( # remember this variable name as the one with all NAD data (including sex) without outliers
  "S_pTau217" = c(NAD.F.data.pTau217.sel,NAD.M.data.pTau217.sel),
  "sex" = c(rep(0, times = length(NAD.F.data.pTau217.sel)),rep(1, times = length(NAD.M.data.pTau217.sel))),
  "Diagnosis" = "NAD"
)
NAD.data.pTau217$sex <- factor(NAD.data.pTau217$sex, levels = c(0, 1), labels = c("Female", "Male"))

# all HC
HC.data.pTau217 = data.frame( # remember this variable name as the one with all HC data (including sex) without outliers
  "S_pTau217" = c(HC.F.data.pTau217.sel,HC.M.data.pTau217.sel),
  "sex" = c(rep(0, times = length(HC.F.data.pTau217.sel)),rep(1, times = length(HC.M.data.pTau217.sel))),
  "Diagnosis" = "HC"
)
HC.data.pTau217$sex <- factor(HC.data.pTau217$sex, levels = c(0, 1), labels = c("Female", "Male"))
# all the numbers check out
#################### PLOT WIHTOUT OUTLIERS #####################################

quartz()
par(mfrow=c(1,3))
boxplot(S_pTau217 ~ sex, data = AD.data.pTau217,
        col=c('pink', 'blue'), names=c("Female", "Male"), main="AD S_pTau217")
boxplot(S_pTau217 ~ sex, data = NAD.data.pTau217,
        col=c('pink', 'blue'), names=c("Female", "Male"), main="NAD S_pTau217")
boxplot(S_pTau217 ~ sex, data = HC.data.pTau217,
        col=c('pink', 'blue'), names=c("Female", "Male"), main="HC S_pTau217")

# ggplot?


# Next:
# pTau217 M vs F for each diagnosis
# pTau181: M vs F for each diagnosis
#
# 
palette.colors()

###### Histograms for population numbers
# barplot M vs F 217
pl1 <-ggplot(pTau217_clean2, aes(x = sex, fill = sex)) +
  geom_bar(alpha = 0.83) +
  labs(title = "Distribution of patients (pTau217)",
       x = "Sex",
       y = "Count",
       fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl1

# barplot M vs F 181
pl2 <-ggplot(pTau181_clean, aes(x = sex, fill = sex)) +
  geom_bar(alpha = 0.83) +
  labs(title = "Distribution of patients (pTau181)",
       x = "Sex",
       y = "Count",
       fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl2
# pTau217 histogram
pl3 <-ggplot(pTau217_clean2, aes(x = sex, fill = sex)) +
  geom_bar(alpha = 0.83) +
  labs(title = "Distribution of patients by Diagnosis and Sex (pTau217)",
       x = "Sex",
       y = "Count",
       fill = 'Sex') +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  facet_wrap(~ Diagnosis) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl3

# pTau181 histogram
pl4 <- ggplot(pTau181_clean, aes(x= sex, fill=sex)) +
  geom_bar(alpha = 0.835) +
  labs(title = "Distribution of patients for Diagnosis and Sex (pTau181)",
       x = "Sex",
       y = "Count",
       fill = "Sex") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  facet_wrap(~ Diagnosis) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl4

### Boxplots no outliers
# transforming the diagnosis column into a factor
pTau217_clean2$Diagnosis <- factor(pTau217_clean2$Diagnosis, levels = c("AD", "NAD", "HC"))
pTau181_clean$Diagnosis <-  factor(pTau181_clean$Diagnosis, levels = c("AD", "NAD", "HC"))

# pTau217
pl5 <- ggplot(pTau217_clean2, aes(x = sex, y = S_pTau217, fill = sex)) +
  geom_boxplot(alpha = 0.835) +
  labs(title = "pTau217 levels by Diagnosis and Sex",
       x = "Sex",
       y = "pTau217 (µg/ml)",
       fill = "Sex") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  facet_wrap(~ Diagnosis) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl5


# pTau181
pl6 <- ggplot(pTau181_clean, aes(x = sex, y = S_pTau181, fill = sex)) +
  geom_boxplot(alpha = 0.83) +
  labs(title = "pTau181 levels by Diagnosis and Sex",
       x = "Sex",
       y = "pTau181 (µg/ml)",
       fill = "Sex") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  facet_wrap(~ Diagnosis) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl6

# pTau217 by sexes
pl7 <-  ggplot(pTau217_clean2, aes(x = Diagnosis, y = S_pTau217, fill = sex)) +
  geom_boxplot(alpha = 0.83) +
  labs(title = "pTau217 levels by Diagnosis and Sex",
    x = "Diagnosis",
       y = "pTau217 (µg/ml)",
       fill = "Sex") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  facet_wrap(~ sex) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl7


# further NAD diagnosis for pTau217 M vs F
pl8 <-  ggplot(NAD.data.pTau217, aes(x = Diagnosis, y = S_pTau217, fill = sex)) +
  geom_boxplot(alpha = 0.83) +
  labs(title = "Comparison of pTau217 levels by Sex in patients with NAD",
    x = "Diagnosis",
       y = "pTau217 (µg/ml)",
       fill = "Sex") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  facet_wrap(~ sex) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl8

# same but for pTau181
pl11 <-  ggplot(NAD.data.pTau181, aes(x = Diagnosis, y = S_pTau181, fill = sex)) +
  geom_boxplot(alpha = 0.83) +
  labs(title = "Comparison of pTau181 levels by Sex in patients with NAD",
       x = "Diagnosis",
       y = "pTau181 (µg/ml)",
       fill = "Sex") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  facet_wrap(~ sex) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl11

# boxplot of pTau217 by sex no diagnoses

pl9 <-  ggplot(pTau217_clean2, aes(x = sex, y = S_pTau217, fill = sex)) +
  geom_boxplot(alpha = 0.83) +
  labs(title = "pTau217 levels by Sex",
    x = "Sex",
       y = "pTau217 (µg/ml)",
       fill = "Sex") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl9

# the same bu pTau181
pl10 <-  ggplot(pTau181_clean, aes(x = sex, y = S_pTau181, fill = sex)) +
  geom_boxplot(alpha = 0.83) +
  labs(title = "pTau181 levels by Sex",
       x = "Sex",
       y = "pTau181 (µg/ml)",
       fill = "Sex") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 19)) +
  scale_fill_manual(values = c("Female" = "darkorange", "Male" = "deepskyblue"))
pl10




########################## STATS #################


# sample means

sample.mean.AD.f = mean(AD.data.pTau217$S_pTau217[AD.data.pTau217$sex == "Female"])
sample.mean.AD.f # 1.019401
sample.mean.AD.m = mean(AD.data.pTau217$S_pTau217[AD.data.pTau217$sex == "Male"])
sample.mean.AD.m # 1.019682
sample.mean.NAD.f=mean(NAD.data.pTau217$S_pTau217[NAD.data.pTau217$sex == "Female"])
sample.mean.NAD.f # 0.6679185
sample.mean.NAD.m = mean(NAD.data.pTau217$S_pTau217[NAD.data.pTau217$sex == "Male"])
sample.mean.NAD.m # 0.2781194
sample.mean.HC.f = mean(HC.data.pTau217$S_pTau217[HC.data.pTau217$sex == "Female"])
sample.mean.HC.f # 0.2455824
sample.mean.HC.m = mean(HC.data.pTau217$S_pTau217[HC.data.pTau217$sex == "Male"])
sample.mean.HC.m # 0.2788022

#sample.diff=sample.mean.f-sample.mean.m
#sample.diff

sample.diff.AD=sample.mean.AD.f - sample.mean.AD.m
sample.diff.AD # -0.0002806535

# Shapiro test to check the normality
shapiro.test(AD.F.data.pTau217.sel) # W = 0.96761, p-value = 0.01384
shapiro.test(AD.M.data.pTau217.sel) # W = 0.95338, p-value = 0.01458
shapiro.test(NAD.F.data.pTau217.sel) # W = 0.8902, p-value = 0.003518
shapiro.test(NAD.M.data.pTau217.sel) # W = 0.89827, p-value = 0.001278
shapiro.test(HC.F.data.pTau217.sel) # W = 0.95855, p-value = 0.002081
shapiro.test(HC.M.data.pTau217.sel) # W = 0.90251, p-value = 0.0002683

# sample sizes after removing outliers

n.AD.F = length(AD.F.data.pTau217.sel) # 101
n.AD.M = length(AD.M.data.pTau217.sel) # 66
n.NAD.F = length(NAD.F.data.pTau217.sel) # 32
n.NAD.M = length(NAD.M.data.pTau217.sel) # 42
n.HC.F = length(HC.F.data.pTau217.sel)  # 107
n.HC.M = length(HC.M.data.pTau217.sel) # 56

total_F = length(AD.F.data.pTau217.sel) + length(NAD.F.data.pTau217.sel)+length(HC.F.data.pTau217.sel) # 240 F
total_M = length(AD.M.data.pTau217.sel) + length(NAD.M.data.pTau217.sel)+length(HC.M.data.pTau217.sel) # 164 M
total_F
total_M

# TEST 1 AD f vs Ad m
# H0: sample.mean.AD.f = sample.mean.AD.m     H1: sample.mean.AD.f > sample.mean.AD.m

# TEST 2 NAD f vs NAD m !!!! possibility of a higher chance of a false pos
# H0: sample.mean.NAD.f = sample.mean.NAD.m     H1: sample.mean.NAD.f > sample.mean.NAD.m

# TEST 3 HC f vs HC m
# H0: sample.mean.HC.f = sample.mean.HC.m      H1: sample.mean.HC.f > sample.mean.HC.m

# TEST 4 AD vs NAD f
# H0: sample.mean.AD.f = sample.mean.NAD.f     H1: sample.mean.AD.f > sample.mean.NAD.f

# TEST 5 AD vs NAD m could pTau 217 be more specific for men to detect AD?
# H0: sample.mean.AD.m = sample.mean.NAD.m     H1: sample.mean.AD.m > sample.mean.NAD.m

# sample means for pTau181
sample.mean.AD.f.181 = mean(AD.data.pTau181$S_pTau181[AD.data.pTau181$sex == "Female"])
sample.mean.AD.f.181 # 3.129179
sample.mean.AD.m.181 = mean(AD.data.pTau181$S_pTau181[AD.data.pTau181$sex == "Male"])
sample.mean.AD.m.181 # 2.983496
sample.mean.NAD.f.181=mean(NAD.data.pTau181$S_pTau181[NAD.data.pTau181$sex == "Female"])
sample.mean.NAD.f.181 # 2.762029
sample.mean.NAD.m.181 = mean(NAD.data.pTau181$S_pTau181[NAD.data.pTau181$sex == "Male"])
sample.mean.NAD.m.181 # 2.099121
sample.mean.HC.f.181 = mean(HC.data.pTau181$S_pTau181[HC.data.pTau181$sex == "Female"])
sample.mean.HC.f.181 # 1.432401
sample.mean.HC.m.181 = mean(HC.data.pTau181$S_pTau181[HC.data.pTau181$sex == "Male"])
sample.mean.HC.m.181 # 1.658505

# sample sizes
n.AD.F.181 = length(AD.F.data.pTau181.sel) # 99
n.AD.M.181 = length(AD.M.data.pTau181.sel) # 62
n.NAD.F.181 = length(NAD.F.data.pTau181.sel) # 34
n.NAD.M.181 = length(NAD.M.data.pTau181.sel) # 54
n.HC.F.181 = length(HC.F.data.pTau181.sel)  # 91
n.HC.M.181 = length(HC.M.data.pTau181.sel) # 60
total_F.181 = length(AD.F.data.pTau181.sel) + length(NAD.F.data.pTau181.sel)+length(HC.F.data.pTau181.sel) # 240 F
total_M.181 = length(AD.M.data.pTau181.sel) + length(NAD.M.data.pTau181.sel)+length(HC.M.data.pTau181.sel) # 164 M
total_F.181 # 224
total_M.181 # 176

##### sample var for pTau217
# now that we have sample mean we have to take the sample pooled variance 
sample.var.AD.f = var(AD.F.data.pTau217.sel)
sample.var.AD.f # 0.2599811
sample.var.AD.m = var(AD.M.data.pTau217.sel)
sample.var.AD.m # 0.2932479
sample.var.NAD.f = var(NAD.M.data.pTau217.sel)
sample.var.NAD.f # 0.02254543
sample.var.NAD.m = var(NAD.M.data.pTau217.sel)
sample.var.NAD.m # 0.02254543
sample.var.HC.f = var(HC.F.data.pTau217.sel)
sample.var.HC.f # 0.008144369
sample.var.HC.m = var(HC.M.data.pTau217.sel)
sample.var.HC.m # 0.01356123

### now for pTau181
sample.var.AD.f.181 = var(AD.F.data.pTau181.sel)
sample.var.AD.f.181 # 1.478849
sample.var.AD.m.181 = var(AD.M.data.pTau181.sel)
sample.var.AD.m.181 # 1.856677
sample.var.NAD.f.181 = var(NAD.M.data.pTau181.sel)
sample.var.NAD.f.181 # 2.618672
sample.var.NAD.m.181 = var(NAD.M.data.pTau181.sel)
sample.var.NAD.m.181 # 2.618672
sample.var.HC.f.181 = var(HC.F.data.pTau181.sel)
sample.var.HC.f.181 # 0.267386
sample.var.HC.m.181 = var(HC.M.data.pTau181.sel)
sample.var.HC.m.181 # 0.6519005


#################### ADf vs. ADm ################
# TEST 1 AD f vs Ad m
# H0: sample.mean.AD.f = sample.mean.AD.m     H1: sample.mean.AD.f > sample.mean.AD.m
sd.AD.f.217 = sd(AD.F.data.pTau217.sel)
sd.AD.f.217 # 0.5098834
sd.AD.m.217 = sd(AD.M.data.pTau217.sel)
sd.AD.m.217 # 0.5415237

# next we calculate the pooled standard error
pooled_se_ADf.ADm <- sqrt((sd.AD.f.217^2 / n.AD.F) + (sd.AD.m.217^2 / n.AD.M))
pooled_se_ADf.ADm # 0.08376885
# Calculate the z-statistic
z_stat_ADf.ADm <- (sample.mean.AD.f - sample.mean.AD.m) / pooled_se_ADf.ADm
z_stat_ADf.ADm # -0.003350333
# Calculating the p-value (for a two-tailed test)
p_value_ADf.ADm <- 2 * (1 - pnorm(abs(z_stat_ADf.ADm)))
p_value_ADf.ADm # 0.9973268

################# NADf vs. NADm #################
# TEST 2 NAD f vs NAD m !!!! possibility of a higher chance of a false pos
# H0: sample.mean.NAD.f = sample.mean.NAD.m     H1: sample.mean.NAD.f > sample.mean.NAD.m
sd.NAD.f.217 = sd(NAD.F.data.pTau217.sel)
sd.NAD.f.217 # 0.491114
sd.NAD.m.217 = sd(NAD.M.data.pTau217.sel)
sd.NAD.m.217 # 0.1501513

# next we calculate the pooled standard error
pooled_se_NADf.NADm <- sqrt((sd.NAD.f.217^2 / n.NAD.F) + (sd.NAD.m.217^2 / n.NAD.M))
pooled_se_NADf.NADm # 0.08985586
# Calculate the z-statistic
z_stat_NADf.NADm <- (sample.mean.NAD.f - sample.mean.NAD.m) / pooled_se_NADf.NADm
z_stat_NADf.NADm # 4.338049
# Calculating the p-value (for a two-tailed test)
p_value_NADf.NADm <- 2 * (1 - pnorm(abs(z_stat_NADf.NADm)))
p_value_NADf.NADm # 1.437532e-05

#################  HCf vs. HCm ############## TEST 3
# TEST 3 HC f vs HC m
# H0: sample.mean.HC.f = sample.mean.HC.m      H1: sample.mean.HC.f > sample.mean.HC.m
sd.HC.f.217 = sd(HC.F.data.pTau217.sel)
sd.HC.f.217 # 0.09024616
sd.HC.m.217 = sd(HC.M.data.pTau217.sel)
sd.HC.m.217 # 0.1164527

# next we calculate the pooled standard error
pooled_se_HCf.HCm <- sqrt((sd.HC.f.217^2 / n.HC.F) + (sd.HC.m.217^2 / n.HC.M))
pooled_se_HCf.HCm # 0.01784042
# Calculate the z-statistic
z_stat_HCf.HCm <- (sample.mean.HC.f - sample.mean.HC.m) / pooled_se_HCf.HCm
z_stat_HCf.HCm # -1.862049
# Calculating the p-value (for a two-tailed test)
p_value_HCf.HCm <- 2 * (1 - pnorm(abs(z_stat_HCf.HCm)))
p_value_HCf.HCm # 0.06259615

######################### M vs F - pTau217 ########################
# sample means
sample.mean.f = mean(pTau217_clean2$S_pTau217[pTau217_clean2$sex == "Female"])
sample.mean.f # 0.6275426
sample.mean.m = mean(pTau217_clean2$S_pTau217[pTau217_clean2$sex == "Male"])
sample.mean.m # 0.5767862

sd.f.217 = sd(pTau217_clean2$S_pTau217[pTau217_clean2$sex == "Female"])
sd.f.217 # 0.5235462
sd.m.217 = sd(pTau217_clean2$S_pTau217[pTau217_clean2$sex == "Male"])
sd.m.217 # 0.5100021

# next we calculate the pooled standard error
pooled_se_f.m <- sqrt((sd.f.217^2 / total_F) + (sd.m.217^2 / total_M))
pooled_se_f.m # 0.05223097

# Calculate the z-statistic
z_stat_f.m <- (sample.mean.f - sample.mean.m) / pooled_se_f.m
z_stat_f.m # 0.9717689
# Calculating the p-value (for a two-tailed test)
p_value_f.m <- 2 * (1 - pnorm(abs(z_stat_f.m)))
p_value_f.m # 0.3311655



######################## M vs F - pTau181 ############# 
# sample means
sample.mean.f.181 = mean(pTau181_clean$S_pTau181[pTau181_clean$sex == "Female"])
sample.mean.f.181 # 2.384135
sample.mean.m.181 = mean(pTau181_clean$S_pTau181[pTau181_clean$sex == "Male"])
sample.mean.m.181 # 2.260452

sd.f.181 = sd(pTau181_clean$S_pTau181[pTau181_clean$sex == "Female"])
sd.f.181 # 1.331341
sd.m.181 = sd(pTau181_clean$S_pTau181[pTau181_clean$sex == "Male"])
sd.m.181 # 1.406247

# next we calculate the pooled standard error
pooled_se_f.m.181 <- sqrt((sd.f.181^2 / total_F.181) + (sd.m.181^2 / total_M.181))
pooled_se_f.m.181 # 0.1383791

# Calculate the z-statistic
z_stat_f.m.181 <- (sample.mean.f.181 - sample.mean.m.181) / pooled_se_f.m.181
z_stat_f.m.181 # 0.8937955
# Calculating the p-value (for a two-tailed test)
p_value_f.m.181 <- 2 * (1 - pnorm(abs(z_stat_f.m.181)))
p_value_f.m.181 # 0.3714313


########################## AD vs NAD f 217
# TEST 4 AD vs NAD f
# H0: sample.mean.AD.f = sample.mean.NAD.f     H1: sample.mean.AD.f > sample.mean.NAD.f
sd.NAD.f.217 = sd(NAD.F.data.pTau217.sel)
sd.NAD.f.217 # 0.491114
sd.AD.f.217 # 0.5098834

# next we calculate the pooled standard error
pooled_se_ADf.NADf <- sqrt((sd.AD.f.217^2 / n.AD.F) + (sd.NAD.f.217^2 / n.NAD.F))
pooled_se_ADf.NADf # 0.1005552
# Calculate the z-statistic
z_stat_ADf.NADf <- (sample.mean.AD.f - sample.mean.NAD.f) / pooled_se_ADf.NADf
z_stat_ADf.NADf # 3.495419
# Calculating the p-value (for a two-tailed test)
p_value_ADf.NADf <- 2 * (1 - pnorm(abs(z_stat_ADf.NADf)))
p_value_ADf.NADf # 0.0004733175



###################### AD vs NAD m 217

# next we calculate the pooled standard error
pooled_se_ADm.NADm <- sqrt((sd.AD.m.217^2 / n.AD.M) + (sd.NAD.m.217^2 / n.NAD.M))
pooled_se_ADm.NADm # 0.07056873
# Calculate the z-statistic
z_stat_ADm.NADm <- (sample.mean.AD.m - sample.mean.NAD.m) / pooled_se_ADm.NADm
z_stat_ADm.NADm # 10.50837
# Calculating the p-value (for a two-tailed test)
p_value_ADm.NADm <- 2 * (1 - pnorm(abs(z_stat_ADm.NADm)))
p_value_ADm.NADm # 0
# TEST 5 AD vs NAD m could pTau 217 be more specific for men to detect AD?
# H0: sample.mean.AD.m = sample.mean.NAD.m     H1: sample.mean.AD.m > sample.mean.NAD.m

z.test(x = AD.data.sel.pTau181, y = NAD.data.sel.pTau181, 
       sigma.x = sqrt(sample.var.AD.pTau181), 
       sigma.y = sqrt(sample.var.NAD.pTau181), 
       alternative = "greater")

# NAD m vs HC m
# next we calculate the pooled standard error
pooled_se_NADm.HCm <- sqrt((sd.NAD.m.217^2 / n.NAD.M) + (sd.HC.m.217^2 / n.HC.M))
pooled_se_NADm.HCm # 0.02790987
# Calculate the z-statistic
z_stat_NADm.HCm <- (sample.mean.NAD.m - sample.mean.HC.m) / pooled_se_NADm.HCm
z_stat_NADm.HCm # -0.02446389
# Calculating the p-value (for a two-tailed test)
p_value_NADm.HCm <- 2 * (1 - pnorm(abs(z_stat_NADm.HCm)))
p_value_NADm.HCm # 0.9804826

# AD m vs HC m
# next we calculate the pooled standard error
pooled_se_ADm.HCm <- sqrt((sd.AD.m.217^2 / n.AD.M) + (sd.HC.m.217^2 / n.HC.M))
pooled_se_ADm.HCm # 0.06844936
# Calculate the z-statistic
z_stat_ADm.HCm <- (sample.mean.AD.m - sample.mean.HC.m) / pooled_se_ADm.HCm
z_stat_ADm.HCm # 10.82376
# Calculating the p-value (for a two-tailed test)
p_value_ADm.HCm <- 2 * (1 - pnorm(abs(z_stat_ADm.HCm)))
p_value_ADm.HCm # 0

######## NAD f vs HC f
# H0: sample.mean.NAD.f = sample.mean.HC.f
pooled_se_NADf.HCf <- sqrt((sd.NAD.f.217^2 / n.NAD.F) + (sd.HC.f.217^2 / n.HC.F))
pooled_se_NADf.HCf # 0.08725477

z_stat_NADf.HCf <- (sample.mean.NAD.f - sample.mean.HC.f) / pooled_se_NADf.HCf
z_stat_NADf.HCf # 4.840263
# Calculating the p-value (for a two-tailed test)
p_value_NADf.HCf <- 2 * (1 - pnorm(abs(z_stat_NADf.HCf)))
p_value_NADf.HCf # 1.296673e-06

######## AD f vs HC f
# H0: sample.mean.NAD.f = sample.mean.HC.f
pooled_se_ADf.HCf <- sqrt((sd.AD.f.217^2 / n.AD.F) + (sd.HC.f.217^2 / n.HC.F))
pooled_se_ADf.HCf # 0.05147996

z_stat_ADf.HCf <- (sample.mean.AD.f - sample.mean.HC.f) / pooled_se_ADf.HCf
z_stat_ADf.HCf # 15.03146
# Calculating the p-value (for a two-tailed test)
p_value_ADf.HCf <- 2* (1 - pnorm(abs(z_stat_ADf.HCf)))
p_value_ADf.HCf # 0
################################### pTau181 ##############################################
#################### ADf vs. ADm ################
# TEST 1 AD f vs Ad m 181
# H0: sample.mean.AD.f = sample.mean.AD.m     H1: sample.mean.AD.f > sample.mean.AD.m
sd.AD.f.181 = sd(AD.F.data.pTau181.sel)
sd.AD.f.181 # 1.21608
sd.AD.m.181 = sd(AD.M.data.pTau181.sel)
sd.AD.m.181 # 1.362599

# next we calculate the pooled standard error
pooled_se_ADf.ADm.181 <- sqrt((sd.AD.f.181^2 / n.AD.F.181) + (sd.AD.m.181^2 / n.AD.M.181))
pooled_se_ADf.ADm.181 # 0.2118591
# Calculate the z-statistic
z_stat_ADf.ADm.181 <- (sample.mean.AD.f.181 - sample.mean.AD.m.181) / pooled_se_ADf.ADm.181
z_stat_ADf.ADm.181 # 0.6876423
# Calculating the p-value (for a two-tailed test)
p_value_ADf.ADm.181 <- 2 * (1 - pnorm(abs(z_stat_ADf.ADm.181)))
p_value_ADf.ADm.181 # 0.4916781

################# NADf vvs. NADm #################
# TEST 2 NAD f vs NAD m !!!! possibility of a higher chance of a false pos
# H0: sample.mean.NAD.f = sample.mean.NAD.m     H1: sample.mean.NAD.f > sample.mean.NAD.m
sd.NAD.f.181 = sd(NAD.F.data.pTau181.sel)
sd.NAD.f.181 # 1.595751
sd.NAD.m.181 = sd(NAD.M.data.pTau181.sel)
sd.NAD.m.181 # 1.618231

# next we calculate the pooled standard error
pooled_se_NADf.NADm.181 <- sqrt((sd.NAD.f.181^2 / n.NAD.F.181) + (sd.NAD.m.181^2 / n.NAD.M.181))
pooled_se_NADf.NADm.181 # 0.3512672
# Calculate the z-statistic
z_stat_NADf.NADm.181 <- (sample.mean.NAD.f.181 - sample.mean.NAD.m.181) / pooled_se_NADf.NADm.181
z_stat_NADf.NADm.181 # 1.88719
# Calculating the p-value (for a two-tailed test)
p_value_NADf.NADm.181 <- 2 * (1 - pnorm(abs(z_stat_NADf.NADm.181)))
p_value_NADf.NADm.181 # 0.05913474

#################  HCf vs. HCm ############## TEST 3     ##### go on from here
# TEST 3 HC f vs HC m
# H0: sample.mean.HC.f = sample.mean.HC.m      H1: sample.mean.HC.f > sample.mean.HC.m
sd.HC.f.181 = sd(HC.F.data.pTau181.sel)
sd.HC.f.181 # 0.5170938
sd.HC.m.181 = sd(HC.M.data.pTau181.sel)
sd.HC.m.181 # 0.8074036

# next we calculate the pooled standard error
pooled_se_HCf.HCm.181 <- sqrt((sd.HC.f.181^2 / n.HC.F.181) + (sd.HC.m.181^2 / n.HC.M.181))
pooled_se_HCf.HCm.181 # 0.1174875
# Calculate the z-statistic
z_stat_HCf.HCm.181 <- (sample.mean.HC.f.181 - sample.mean.HC.m.181) / pooled_se_HCf.HCm.181
z_stat_HCf.HCm.181 # -1.924496
# Calculating the p-value (for a two-tailed test)
p_value_HCf.HCm.181 <- 2 * (1 - pnorm(abs(z_stat_HCf.HCm.181)))
p_value_HCf.HCm.181 # 0.05429241

######################### M vs F - pTau217 ########################
# sample means
sample.mean.f.181 = mean(pTau181_clean$S_pTau181[pTau181_clean$sex == "Female"])
sample.mean.f.181 # 2.384135
sample.mean.m.181 = mean(pTau181_clean$S_pTau181[pTau181_clean$sex == "Male"])
sample.mean.m.181 # 2.260452

sd.f.181 = sd(pTau181_clean$S_pTau181[pTau181_clean$sex == "Female"])
sd.f.181 # 1.331341
sd.m.181 = sd(pTau181_clean$S_pTau181[pTau181_clean$sex == "Male"])
sd.m.181 # 1.406247

# next we calculate the pooled standard error
pooled_se_f.m.181 <- sqrt((sd.f.181^2 / total_F.181) + (sd.m.181^2 / total_M.181))
pooled_se_f.m.181 # 0.1383791

# Calculate the z-statistic
z_stat_f.m.181 <- (sample.mean.f.181 - sample.mean.m.181) / pooled_se_f.m.181
z_stat_f.m.181 # 0.8937955
# Calculating the p-value (for a two-tailed test)
p_value_f.m.181 <- 2 * (1 - pnorm(abs(z_stat_f.m.181)))
p_value_f.m.181 # 0.3714313


########################## AD vs NAD f 181
# TEST 4 AD vs NAD f
# H0: sample.mean.AD.f = sample.mean.NAD.f     H1: sample.mean.AD.f > sample.mean.NAD.f
sd.NAD.f.181 = sd(NAD.F.data.pTau181.sel)
sd.NAD.f.181 # 1.595751
sd.NAD.m.181 = sd(NAD.M.data.pTau181.sel)
sd.NAD.m.181 # 1.618231

# next we calculate the pooled standard error
pooled_se_ADf.NADf.181 <- sqrt((sd.AD.f.181^2 / n.AD.F.181) + (sd.NAD.f.181^2 / n.NAD.F.181))
pooled_se_ADf.NADf.181 # 0.2997209
# Calculate the z-statistic
z_stat_ADf.NADf.181 <- (sample.mean.AD.f.181 - sample.mean.NAD.f.181) / pooled_se_ADf.NADf.181
z_stat_ADf.NADf.181 # 1.224973
# Calculating the p-value (for a two-tailed test)
p_value_ADf.NADf.181 <- 2 * (1 - pnorm(abs(z_stat_ADf.NADf.181)))
p_value_ADf.NADf # 0.0004733175


#### the same for males
# H0: sample.mean.AD.m = sample.mean.NAD.m     H1: sample.mean.AD.m > sample.mean.NAD.m

# next we calculate the pooled standard error
pooled_se_ADm.NADm.181 <- sqrt((sd.AD.m.181^2 / n.AD.M.181) + (sd.NAD.m.181^2 / n.NAD.M.181))
pooled_se_ADm.NADm.181 # 0.280072
# Calculate the z-statistic
z_stat_ADm.NADm.181 <- (sample.mean.AD.m.181 - sample.mean.NAD.m.181) / pooled_se_ADm.NADm.181
z_stat_ADm.NADm.181 # 3.157669
# Calculating the p-value (for a two-tailed test)
p_value_ADm.NADm.181 <- 2 * (1 - pnorm(abs(z_stat_ADm.NADm.181)))
p_value_ADm.NADm.181 # 0.001590359


# NAD vs HC f 181
sd.NAD.f.181 = sd(NAD.F.data.pTau181.sel)
sd.NAD.f.181 # 1.595751
sd.HC.f.181 = sd(HC.F.data.pTau181.sel)
sd.HC.f.181 # 0.5170938

# next we calculate the pooled standard error
pooled_se_NADf.HCf.181 <- sqrt((sd.NAD.f.181^2 / n.NAD.F.181) + (sd.HC.f.181^2 / n.HC.F.181))
pooled_se_NADf.HCf.181 # 0.2789858
# Calculate the z-statistic
z_stat_NADf.HCf.181 <- (sample.mean.NAD.f.181 - sample.mean.HC.f.181) / pooled_se_NADf.HCf.181
z_stat_NADf.HCf.181 # 4.765935
# Calculating the p-value (for a two-tailed test)
p_value_NADf.HCf.181 <- 2 * (1 - pnorm(abs(z_stat_NADf.HCf.181)))
p_value_NADf.HCf.181 # 1.879803e-06


# NAD vs HC m 181
sd.NAD.m.181 = sd(NAD.M.data.pTau181.sel)
sd.NAD.m.181 # 1.618231
sd.HC.m.181 = sd(HC.M.data.pTau181.sel)
sd.HC.m.181 # 0.8074036

# next we calculate the pooled standard error
pooled_se_NADm.HCm.181 <- sqrt((sd.NAD.m.181^2 / n.NAD.M.181) + (sd.HC.m.181^2 / n.HC.M.181))
pooled_se_NADm.HCm.181 # 0.2436369
# Calculate the z-statistic
z_stat_NADm.HCm.181 <- (sample.mean.NAD.m.181 - sample.mean.HC.m.181) / pooled_se_NADm.HCm.181
z_stat_NADm.HCm.181 # 1.808493
# Calculating the p-value (for a two-tailed test)
p_value_NADm.HCm.181 <- 2 * (1 - pnorm(abs(z_stat_NADm.HCm.181)))
p_value_NADm.HCm.181 # 0.07052983


# AD vs HC f 181
pooled_se_ADf.HCf.181 <- sqrt((sd.AD.f.181^2 / n.AD.F.181) + (sd.HC.f.181^2 / n.HC.F.181))
pooled_se_ADf.HCf.181 # 0.1337018

z_stat_ADf.HCf.181 <- (sample.mean.AD.f.181 - sample.mean.HC.f.181) / pooled_se_ADf.HCf.181
z_stat_ADf.HCf.181 # 12.69076
# Calculating the p-value (for a two-tailed test)
p_value_ADf.HCf.181 <- 2* (1 - pnorm(abs(z_stat_ADf.HCf.181)))
p_value_ADf.HCf # 0

# AD m vs HC m 181
# next we calculate the pooled standard error
pooled_se_ADm.HCm.181 <- sqrt((sd.AD.m.181^2 / n.AD.M.181) + (sd.HC.m.181^2 / n.HC.M.181))
pooled_se_ADm.HCm.181 # 0.2020184
# Calculate the z-statistic
z_stat_ADm.HCm.181 <- (sample.mean.AD.m.181 - sample.mean.HC.m.181) / pooled_se_ADm.HCm.181
z_stat_ADm.HCm.181 # 6.558762
# Calculating the p-value (for a two-tailed test)
p_value_ADm.HCm.181 <- 2 * (1 - pnorm(abs(z_stat_ADm.HCm.181)))
p_value_ADm.HCm.181 # 5.425638e-11
