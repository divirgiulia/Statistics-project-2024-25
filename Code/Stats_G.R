
print(mydata)
print(pTau217_clean2)
print(pTau181_clean)

# all AD 217
AD.data.pTau217
# all NAD 217
NAD.data.pTau217
# all HC 217
HC.data.pTau217
# pTau217 df
pTau217_clean2

# all AD 181
AD.data.pTau181
# all NAD 181
NAD.data.pTau181
# all HC 181
HC.data.pTau181
# pTau181 df
pTau181_clean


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


############## pTau217
# TEST 1 AD f vs Ad m
# H0: sample.mean.AD.f = sample.mean.AD.m     H1: sample.mean.AD.f > sample.mean.AD.m

# TEST 2 NAD f vs NAD m !!!! possibility of a higher chance of a false pos
# H0: sample.mean.NAD.f = sample.mean.NAD.m     H1: sample.mean.NAD.f > sample.mean.NAD.m

# TEST 3 HC f vs HC m
# H0: sample.mean.HC.f = sample.mean.HC.m      H1: sample.mean.HC.f > sample.mean.HC.m

# TEST 4 AD vs NAD f
# H0: sample.mean.AD.f = sample.mean.NAD.f     H1: sample.mean.AD.f > sample.mean.AD.f

# TEST 5 AD vs NAD m could pTau 217 be more specific for men to detect AD?
# H0: sample.mean.AD.m = sample.mean.NAD.m     H1: sample.mean.AD.m > sample.mean.NAD.m

######### pTau181 #############
# TEST 1 AD f vs Ad m 181
# H0: sample.mean.AD.f.181 = sample.mean.AD.m.181     H1: sample.mean.AD.f.181 > sample.mean.AD.m.181

# TEST 2 NAD f vs NAD m !!!! possibility of a higher chance of a false pos
# H0: sample.mean.NAD.f.181 = sample.mean.NAD.m.181     H1: sample.mean.NAD.f.181 > sample.mean.NAD.m.181

# TEST 3 HC f vs HC m
# H0: sample.mean.HC.f.181 = sample.mean.HC.m.181      H1: sample.mean.HC.f.181 > sample.mean.HC.m.181

# TEST 4 AD vs NAD f
# H0: sample.mean.AD.f.181 = sample.mean.NAD.f.181     H1: sample.mean.AD.f.181 > sample.mean.AD.f.181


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

# sample sizes 181
n.AD.F.181 = length(AD.F.data.pTau181.sel) # 99
n.AD.M.181 = length(AD.M.data.pTau181.sel) # 62
n.NAD.F.181 = length(NAD.F.data.pTau181.sel) # 34
n.NAD.M.181 = length(NAD.M.data.pTau181.sel) # 54
n.HC.F.181 = length(HC.F.data.pTau181.sel)  # 91
n.HC.M.181 = length(HC.M.data.pTau181.sel) # 60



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

################# NADf vvs. NADm #################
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
p_value_ADm.NADm <- (1 - pnorm(abs(z_stat_ADm.NADm)))
p_value_ADm.NADm # 0
# TEST 5 AD vs NAD m could pTau 217 be more specific for men to detect AD?
# H0: sample.mean.AD.m = sample.mean.NAD.m     H1: sample.mean.AD.m > sample.mean.NAD.m




# ?
