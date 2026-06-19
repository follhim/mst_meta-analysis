# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# LIFE SATISFACTION AND DOMAIN SATISFACTION: A SYSTEMATIC REVIEW AND META-ANALYSIS 
# (6) MODERATOR ANALYSES 

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------  
# RANK-ORDER STABILITY (TABLE S6)
# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# PREPARATION

data.stab <- read_excel("Data - Life Satisfaction and Domain Satisfaction - STAB.xlsx", na = "NA")

# Preparation 
data.stab$r_stability_SM1 <- as.numeric(data.stab$`r_stability_SM1`) 
data.stab$r_stability_SM2 <- as.numeric(data.stab$`r_stability_SM2`) 
data.stab$r_stability_SM3 <- as.numeric(data.stab$`r_stability_SM3`) 
data.stab$r_stability_SM4 <- as.numeric(data.stab$`r_stability_SM4`) 
data.stab$r_stability_SM5 <- as.numeric(data.stab$`r_stability_SM5`) 
data.stab$r_stability_SM6 <- as.numeric(data.stab$`r_stability_SM6`) 
data.stab$r_stability_SM7 <- as.numeric(data.stab$`r_stability_SM7`) 
data.stab$r_stability_SM8 <- as.numeric(data.stab$`r_stability_SM8`) 

data.stab$ni <- data.stab$N
data.stab$ri_SM1 <- data.stab$r_stability_SM1
data.stab$ri_SM2 <- data.stab$r_stability_SM2
data.stab$ri_SM3 <- data.stab$r_stability_SM3
data.stab$ri_SM4 <- data.stab$r_stability_SM4
data.stab$ri_SM5 <- data.stab$r_stability_SM5
data.stab$ri_SM6 <- data.stab$r_stability_SM6
data.stab$ri_SM7 <- data.stab$r_stability_SM7
data.stab$ri_SM8 <- data.stab$r_stability_SM8

data.stab$Article_ID <- as.numeric(data.stab$ArticleID)
data.stab$Sample_ID <- data.stab$SampleorsubsampleID
data.stab$caseid <- 1:nrow(data.stab)

data.stab$YearOfTime1Assessment <- as.numeric(data.stab$`YearofTime1assessment`)
data.stab$Age <- as.numeric(data.stab$`Age`)
data.stab$YearofBirth <- as.numeric(data.stab$YearOfTime1Assessment - data.stab$Age)

# Grand-mean centering 
data.stab$lag_centered <- scale(data.stab$timelag, scale = FALSE)
describe(data.stab$timelag)  

# Continuous variables 
data.stab$female2 <- data.stab$Female/100
data.stab$age2 <- data.stab$Age
data.stab$birth_cohort2 <- data.stab$YearofBirth
data.stab$time_lag2 <- data.stab$timelag

# Recode Sample type into "0" = Community or student sample" and "1" = nationally representative sample
data.stab$sample_type2 <- data.stab$Sampletype
data.stab$sample_type2 <- ifelse(data.stab$Sampletype == "1", 1, data.stab$Sampletype)
data.stab$sample_type2 <- ifelse(data.stab$Sampletype != "1", 0, data.stab$sample_type2)

# Recode Country into "1" = USA and "0" = Other
table(data.stab$Country)
data.stab$country2 <- data.stab$Country
data.stab$country2 <- ifelse(data.stab$Country == "USA", 1, data.stab$Country)
data.stab$country2 <- ifelse(data.stab$Country != "USA", 0, data.stab$country2)
table(data.stab$country2)

# Recode Ethnicity into "1" = White and "0" = Other
data.stab$ethnicity2 <- data.stab$Ethnicity
data.stab$ethnicity2 <- ifelse(data.stab$Ethnicity == "1", 1, data.stab$Ethnicity)
data.stab$ethnicity2 <- ifelse(data.stab$Ethnicity != "1", 0, data.stab$ethnicity2)

# Recode Type of Measure into "1" = Multi and "0" = Single
data.stab$measure2_SM1 <- data.stab$Multiitemmeasure_SM1
data.stab$measure2_SM2 <- data.stab$Multiitemmeasure_SM2
data.stab$measure2_SM3 <- data.stab$Multiitemmeasure_SM3
data.stab$measure2_SM4 <- data.stab$Multiitemmeasure_SM4
data.stab$measure2_SM5 <- data.stab$Multiitemmeasure_SM5
data.stab$measure2_SM6 <- data.stab$Multiitemmeasure_SM6
data.stab$measure2_SM7 <- data.stab$Multiitemmeasure_SM7
data.stab$measure2_SM8 <- data.stab$Multiitemmeasure_SM8

# LIFE SATISFACTION 

data.stab_LS1 <- data.stab %>%
  drop_na(ri_SM1)

data.stab_LS <- escalc(measure = "ZCOR", ri = ri_SM1, ni = ni, data = data.stab_LS1)  
describe(data.stab_LS1$Multiitemmeasure_SM1)

res.mod.1.age <- rma.mv(yi, vi, data = data.stab_LS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + age2, method = "REML", digits = 3)
res.mod.1.age

res.mod.1.birth <- rma.mv(yi, vi, data = data.stab_LS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + birth_cohort2, method = "REML", digits = 3)
res.mod.1.birth

res.mod.1.female <- rma.mv(yi, vi, data = data.stab_LS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + female2, method = "REML", digits = 3)
res.mod.1.female

res.mod.1.sample <- rma.mv(yi, vi, data = data.stab_LS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + sample_type2, method = "REML", digits = 3)
res.mod.1.sample

res.mod.1.country <- rma.mv(yi, vi, data = data.stab_LS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + country2, method = "REML", digits = 3)
res.mod.1.country

res.mod.1.ethnicity <- rma.mv(yi, vi, data = data.stab_LS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + ethnicity2, method = "REML", digits = 3)
res.mod.1.ethnicity

res.mod.1.measure <- rma.mv(yi, vi, data = data.stab_LS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + measure2_SM1, method = "REML", digits = 3)
res.mod.1.measure

# RELATIONSHIP SATISFACTION 

data.stab_RS1 <- data.stab %>%
  drop_na(ri_SM2)

data.stab_RS <- escalc(measure = "ZCOR", ri = ri_SM2, ni = ni, data = data.stab_RS1)  

res.mod.2.age <- rma.mv(yi, vi, data = data.stab_RS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + age2, method = "REML", digits = 3)
res.mod.2.age

res.mod.2.birth <- rma.mv(yi, vi, data = data.stab_RS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + birth_cohort2, method = "REML", digits = 3)
res.mod.2.birth

res.mod.2.female <- rma.mv(yi, vi, data = data.stab_RS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + female2, method = "REML", digits = 3)
res.mod.2.female

res.mod.2.sample <- rma.mv(yi, vi, data = data.stab_RS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + sample_type2, method = "REML", digits = 3)
res.mod.2.sample

res.mod.2.country <- rma.mv(yi, vi, data = data.stab_RS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + country2, method = "REML", digits = 3)
res.mod.2.country

res.mod.2.ethnicity <- rma.mv(yi, vi, data = data.stab_RS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + ethnicity2, method = "REML", digits = 3)
res.mod.2.ethnicity

res.mod.2.measure <- rma.mv(yi, vi, data = data.stab_RS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + measure2_SM2, method = "REML", digits = 3)
res.mod.2.measure

# HEALTH SATISFACTION 

data.stab_HS1 <- data.stab %>%
  drop_na(ri_SM3)

data.stab_HS <- escalc(measure = "ZCOR", ri = ri_SM3, ni = ni, data = data.stab_HS1)  

res.mod.3.age <- rma.mv(yi, vi, data = data.stab_HS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + age2, method = "REML", digits = 3)
res.mod.3.age

res.mod.3.birth <- rma.mv(yi, vi, data = data.stab_HS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + birth_cohort2, method = "REML", digits = 3)
res.mod.3.birth

res.mod.3.female <- rma.mv(yi, vi, data = data.stab_HS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + female2, method = "REML", digits = 3)
res.mod.3.female

res.mod.3.sample <- rma.mv(yi, vi, data = data.stab_HS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + sample_type2, method = "REML", digits = 3)
res.mod.3.sample

res.mod.3.country <- rma.mv(yi, vi, data = data.stab_HS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + country2, method = "REML", digits = 3)
res.mod.3.country

res.mod.3.ethnicity <- rma.mv(yi, vi, data = data.stab_HS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + ethnicity2, method = "REML", digits = 3)
res.mod.3.ethnicity

res.mod.3.measure <- rma.mv(yi, vi, data = data.stab_HS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + measure2_SM3, method = "REML", digits = 3)
res.mod.3.measure

# JOB SATISFACTION 

data.stab_JS1 <- data.stab %>%
  drop_na(ri_SM4)

data.stab_JS1$ri_SM4 <- ifelse(data.stab_JS1$ri_SM4 >= 1.00, 0.99, data.stab_JS1$ri_SM4) 
data.stab_JS1$ri_SM4 <- ifelse(data.stab_JS1$ri_SM4 <= -1.00, -0.99, data.stab_JS1$ri_SM4) 

data.stab_JS <- escalc(measure = "ZCOR", ri = ri_SM4, ni = ni, data = data.stab_JS1)  

res.mod.4.age <- rma.mv(yi, vi, data = data.stab_JS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + age2, method = "REML", digits = 3)
res.mod.4.age

res.mod.4.birth <- rma.mv(yi, vi, data = data.stab_JS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + birth_cohort2, method = "REML", digits = 3)
res.mod.4.birth

res.mod.4.female <- rma.mv(yi, vi, data = data.stab_JS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + female2, method = "REML", digits = 3)
res.mod.4.female

res.mod.4.sample <- rma.mv(yi, vi, data = data.stab_JS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + sample_type2, method = "REML", digits = 3)
res.mod.4.sample

res.mod.4.country <- rma.mv(yi, vi, data = data.stab_JS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + country2, method = "REML", digits = 3)
res.mod.4.country

res.mod.4.ethnicity <- rma.mv(yi, vi, data = data.stab_JS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + ethnicity2, method = "REML", digits = 3)
res.mod.4.ethnicity

res.mod.4.measure <- rma.mv(yi, vi, data = data.stab_JS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + measure2_SM4, method = "REML", digits = 3)
res.mod.4.measure

# FINANCIAL SATISFACTION 

data.stab_FS1 <- data.stab %>%
  drop_na(ri_SM5)

data.stab_FS <- escalc(measure = "ZCOR", ri = ri_SM5, ni = ni, data = data.stab_FS1)  

res.mod.5.age <- rma.mv(yi, vi, data = data.stab_FS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + age2, method = "REML", digits = 3)
res.mod.5.age

res.mod.5.birth <- rma.mv(yi, vi, data = data.stab_FS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + birth_cohort2, method = "REML", digits = 3)
res.mod.5.birth

res.mod.5.female <- rma.mv(yi, vi, data = data.stab_FS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + female2, method = "REML", digits = 3)
res.mod.5.female

res.mod.5.sample <- rma.mv(yi, vi, data = data.stab_FS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + sample_type2, method = "REML", digits = 3)
res.mod.5.sample

res.mod.5.country <- rma.mv(yi, vi, data = data.stab_FS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + country2, method = "REML", digits = 3)
res.mod.5.country

res.mod.5.ethnicity <- rma.mv(yi, vi, data = data.stab_FS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + ethnicity2, method = "REML", digits = 3)
res.mod.5.ethnicity

res.mod.5.measure <- rma.mv(yi, vi, data = data.stab_FS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + measure2_SM5, method = "REML", digits = 3)
res.mod.5.measure

# SOCIAL SATISFACTION 

data.stab_SS1 <- data.stab %>%
  drop_na(ri_SM6)

data.stab_SS <- escalc(measure = "ZCOR", ri = ri_SM6, ni = ni, data = data.stab_SS1)  

res.mod.6.age <- rma.mv(yi, vi, data = data.stab_SS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + age2, method = "REML", digits = 3)
res.mod.6.age

res.mod.6.birth <- rma.mv(yi, vi, data = data.stab_SS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + birth_cohort2, method = "REML", digits = 3)
res.mod.6.birth

res.mod.6.female <- rma.mv(yi, vi, data = data.stab_SS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + female2, method = "REML", digits = 3)
res.mod.6.female

res.mod.6.sample <- rma.mv(yi, vi, data = data.stab_SS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + sample_type2, method = "REML", digits = 3)
res.mod.6.sample

res.mod.6.country <- rma.mv(yi, vi, data = data.stab_SS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + country2, method = "REML", digits = 3)
res.mod.6.country

res.mod.6.ethnicity <- rma.mv(yi, vi, data = data.stab_SS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + ethnicity2, method = "REML", digits = 3)
res.mod.6.ethnicity

res.mod.6.measure <- rma.mv(yi, vi, data = data.stab_SS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + measure2_SM6, method = "REML", digits = 3)
res.mod.6.measure

# FAMILY SATISFACTION 

data.stab_FaS1 <- data.stab %>%
  drop_na(ri_SM7)

data.stab_FaS <- escalc(measure = "ZCOR", ri = ri_SM7, ni = ni, data = data.stab_FaS1)  

res.mod.7.age <- rma.mv(yi, vi, data = data.stab_FaS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + age2, method = "REML", digits = 3)
res.mod.7.age

res.mod.7.birth <- rma.mv(yi, vi, data = data.stab_FaS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + birth_cohort2, method = "REML", digits = 3)
res.mod.7.birth

res.mod.7.female <- rma.mv(yi, vi, data = data.stab_FaS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + female2, method = "REML", digits = 3)
res.mod.7.female

res.mod.7.sample <- rma.mv(yi, vi, data = data.stab_FaS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + sample_type2, method = "REML", digits = 3)
res.mod.7.sample

res.mod.7.country <- rma.mv(yi, vi, data = data.stab_FaS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + country2, method = "REML", digits = 3)
res.mod.7.country

res.mod.7.ethnicity <- rma.mv(yi, vi, data = data.stab_FaS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + ethnicity2, method = "REML", digits = 3)
res.mod.7.ethnicity

res.mod.7.measure <- rma.mv(yi, vi, data = data.stab_FaS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + measure2_SM7, method = "REML", digits = 3)
res.mod.7.measure

# LEISURE SATISFACTION 

data.stab_LeS1 <- data.stab %>%
  drop_na(ri_SM8)

data.stab_LeS <- escalc(measure = "ZCOR", ri = ri_SM8, ni = ni, data = data.stab_LeS1)  

res.mod.8.age <- rma.mv(yi, vi, data = data.stab_LeS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + age2, method = "REML", digits = 3)
res.mod.8.age

res.mod.8.birth <- rma.mv(yi, vi, data = data.stab_LeS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + birth_cohort2, method = "REML", digits = 3)
res.mod.8.birth

res.mod.8.female <- rma.mv(yi, vi, data = data.stab_LeS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + female2, method = "REML", digits = 3)
res.mod.8.female

res.mod.8.sample <- rma.mv(yi, vi, data = data.stab_LeS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + sample_type2, method = "REML", digits = 3)
res.mod.8.sample

res.mod.8.country <- rma.mv(yi, vi, data = data.stab_LeS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + country2, method = "REML", digits = 3)
res.mod.8.country

res.mod.8.ethnicity <- rma.mv(yi, vi, data = data.stab_LeS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + ethnicity2, method = "REML", digits = 3)
res.mod.8.ethnicity

res.mod.8.measure <- rma.mv(yi, vi, data = data.stab_LeS, random = ~ 1 | Article_ID/Sample_ID, mods =~ lag_centered + measure2_SM8, method = "REML", digits = 3)
res.mod.8.measure

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# CONCURRENT ASSOCIATIONS (TABLE S7)
# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

data.con <- read_excel("Data - Life Satisfaction and Domain Satisfaction - CONC.xlsx", na = "NA")

# Concurrent associations 
data.con$r_concurrent <- as.numeric(data.con$`r_concurrent`) 
data.con$ni <- data.con$N
data.con$ri <- data.con$r_concurrent

data.con$Article_ID <- as.numeric(data.con$ArticleID)
data.con$Sample_ID <- data.con$SampleorsubsampleID
data.con$caseid <- 1:nrow(data.con)

data.con$YearOfTime1Assessment <- as.numeric(data.con$`YearofTime1assessment`)
data.con$Age <- as.numeric(data.con$`Age`)
data.con$YearofBirth <- as.numeric(data.con$YearOfTime1Assessment - data.con$Age)

# Continuous variables 
data.con$female2 <- data.con$Female/100
data.con$age2 <- data.con$Age
data.con$birth_cohort2 <- data.con$YearofBirth
data.con$time_lag2 <- data.con$timelag

# Recode Sample type into "0" = Community or student sample" and "1" = nationally representative sample
data.con$sample_type2 <- data.con$Sampletype
data.con$sample_type2 <- ifelse(data.con$Sampletype == "1", 1, data.con$Sampletype)
data.con$sample_type2 <- ifelse(data.con$Sampletype != "1", 0, data.con$sample_type2)

# Recode Country into "1" = Germany and "0" = Other
table(data.con$Country)
data.con$country2 <- data.con$Country
data.con$country2 <- ifelse(data.con$Country == "Germany", 1, data.con$Country)
data.con$country2 <- ifelse(data.con$Country != "Germany", 0, data.con$country2)
table(data.con$country2)

# Recode Ethnicity into "1" = White and "0" = Other
data.con$ethnicity2 <- data.con$Ethnicity
data.con$ethnicity2 <- ifelse(data.con$Ethnicity == "1", 1, data.con$Ethnicity)
data.con$ethnicity2 <- ifelse(data.con$Ethnicity != "1", 0, data.con$ethnicity2)

# Recode Type of Measure into "1" = Multi and "0" = Single
data.con$measure2 <- data.con$Multiitemmeasure

# LIFE SATISFACTION AND OVERALL DOMAIN SATISFACTION

data.con_1 <- subset(data.con, `SatisfactionMeasureSM1` == 1)
data.con_1$ri <- ifelse(data.con_1$ri >= 1.00, 0.99, data.con_1$ri) 
data.con_1 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_1)  

res.mod.0.age <- rma.mv(yi, vi, data = data.con_1, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.0.age

res.mod.0.birth <- rma.mv(yi, vi, data = data.con_1, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.0.birth

res.mod.0.female <- rma.mv(yi, vi, data = data.con_1, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.0.female

res.mod.0.sample <- rma.mv(yi, vi, data = data.con_1, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.0.sample

res.mod.0.country <- rma.mv(yi, vi, data = data.con_1, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.0.country

res.mod.0.ethnicity <- rma.mv(yi, vi, data = data.con_1, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.0.ethnicity

res.mod.0.measure <- rma.mv(yi, vi, data = data.con_1, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.0.measure

# LIFE SATISFACTION AND RELATIONSHIP SATISFACTION

data.con_2 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 2)
data.con_2 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_2)  

res.mod.9.age <- rma.mv(yi, vi, data = data.con_2, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.9.age

res.mod.9.birth <- rma.mv(yi, vi, data = data.con_2, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.9.birth

res.mod.9.female <- rma.mv(yi, vi, data = data.con_2, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.9.female

res.mod.9.sample <- rma.mv(yi, vi, data = data.con_2, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.9.sample

res.mod.9.country <- rma.mv(yi, vi, data = data.con_2, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.9.country

res.mod.9.ethnicity <- rma.mv(yi, vi, data = data.con_2, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.9.ethnicity

res.mod.9.measure <- rma.mv(yi, vi, data = data.con_2, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.9.measure

# LIFE SATISFACTION AND HEALTH SATISFACTION

data.con_3 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 3)
data.con_3 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_3)  

res.mod.10.age <- rma.mv(yi, vi, data = data.con_3, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.10.age

res.mod.10.birth <- rma.mv(yi, vi, data = data.con_3, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.10.birth

res.mod.10.female <- rma.mv(yi, vi, data = data.con_3, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.10.female

res.mod.10.sample <- rma.mv(yi, vi, data = data.con_3, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.10.sample

res.mod.10.country <- rma.mv(yi, vi, data = data.con_3, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.10.country

res.mod.10.ethnicity <- rma.mv(yi, vi, data = data.con_3, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.10.ethnicity

res.mod.10.measure <- rma.mv(yi, vi, data = data.con_3, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.10.measure

# LIFE SATISFACTION AND JOB SATISFACTION

data.con_4 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 4)
data.con_4 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_4)  

res.mod.11.age <- rma.mv(yi, vi, data = data.con_4, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.11.age

res.mod.11.birth <- rma.mv(yi, vi, data = data.con_4, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.11.birth

res.mod.11.female <- rma.mv(yi, vi, data = data.con_4, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.11.female

res.mod.11.sample <- rma.mv(yi, vi, data = data.con_4, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.11.sample

res.mod.11.country <- rma.mv(yi, vi, data = data.con_4, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.11.country

res.mod.11.ethnicity <- rma.mv(yi, vi, data = data.con_4, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.11.ethnicity

res.mod.11.measure <- rma.mv(yi, vi, data = data.con_4, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.11.measure

# LIFE SATISFACTION AND FINANCIAL SATISFACTION

data.con_5 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 5)
data.con_5 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_5)  

res.mod.12.age <- rma.mv(yi, vi, data = data.con_5, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.12.age

res.mod.12.birth <- rma.mv(yi, vi, data = data.con_5, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.12.birth

res.mod.12.female <- rma.mv(yi, vi, data = data.con_5, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.12.female

res.mod.12.sample <- rma.mv(yi, vi, data = data.con_5, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.12.sample

res.mod.12.country <- rma.mv(yi, vi, data = data.con_5, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.12.country

res.mod.12.ethnicity <- rma.mv(yi, vi, data = data.con_5, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.12.ethnicity

res.mod.12.measure <- rma.mv(yi, vi, data = data.con_5, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.12.measure

# LIFE SATISFACTION AND SOCIAL SATISFACTION

data.con_6 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 6)
data.con_6 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_6)  

res.mod.13.age <- rma.mv(yi, vi, data = data.con_6, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.13.age

res.mod.13.birth <- rma.mv(yi, vi, data = data.con_6, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.13.birth

res.mod.13.female <- rma.mv(yi, vi, data = data.con_6, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.13.female

res.mod.13.sample <- rma.mv(yi, vi, data = data.con_6, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.13.sample

res.mod.13.country <- rma.mv(yi, vi, data = data.con_6, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.13.country

res.mod.13.ethnicity <- rma.mv(yi, vi, data = data.con_6, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.13.ethnicity

res.mod.13.measure <- rma.mv(yi, vi, data = data.con_6, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.13.measure

# LIFE SATISFACTION AND FAMILY SATISFACTION

data.con_7 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 7)
data.con_7 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_7)  

res.mod.14.age <- rma.mv(yi, vi, data = data.con_7, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.14.age

res.mod.14.birth <- rma.mv(yi, vi, data = data.con_7, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.14.birth

res.mod.14.female <- rma.mv(yi, vi, data = data.con_7, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.14.female

res.mod.14.sample <- rma.mv(yi, vi, data = data.con_7, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.14.sample

res.mod.14.country <- rma.mv(yi, vi, data = data.con_7, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.14.country

res.mod.14.ethnicity <- rma.mv(yi, vi, data = data.con_7, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.14.ethnicity

res.mod.14.measure <- rma.mv(yi, vi, data = data.con_7, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.14.measure

# LIFE SATISFACTION AND LEISURE SATISFACTION

data.con_8 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 8)
data.con_8 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_8)  

res.mod.15.age <- rma.mv(yi, vi, data = data.con_8, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.15.age

res.mod.15.birth <- rma.mv(yi, vi, data = data.con_8, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.15.birth

res.mod.15.female <- rma.mv(yi, vi, data = data.con_8, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.15.female

res.mod.15.sample <- rma.mv(yi, vi, data = data.con_8, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.15.sample

res.mod.15.country <- rma.mv(yi, vi, data = data.con_8, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.15.country

res.mod.15.ethnicity <- rma.mv(yi, vi, data = data.con_8, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.15.ethnicity

res.mod.15.measure <- rma.mv(yi, vi, data = data.con_8, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.15.measure

# -----------------------------------------------------------------------
# ----------------------------------------------------------------------- 
# CROSS-LAGGED PANEL MODELS (TABLE S8)
# ----------------------------------------------------------------------- 
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# PREPARATION 
# -----------------------------------------------------------------------

# Read in data 
dat <- read_excel("Data - Life Satisfaction and Domain Satisfaction - CLPM.xlsx", na = "NA")

# Study Characteristics
dat$Article_ID <- as.numeric(dat$`Article ID`)
dat$Sample_ID <- as.numeric(dat$`Sample or subsample ID`)
dat$UniqueArticle <- as.numeric(dat$`Unique article`)
dat$UniqueSample<- as.numeric(dat$`Unique sample`)
dat$PublicationType <-  as.factor(dat$`Publication type`)
dat$ES_obtained <-  as.factor(dat$`ES obtained`)
dat$SampleType <-  as.factor(dat$`Sample type`)
dat$Intervention <-  as.factor(dat$`Intervention`)
dat$Age <- as.numeric(dat$`Age`)
dat$Female <- as.numeric(dat$Female)
dat$Country <- as.character(dat$Country)
dat$Ethnicity <- as.factor(dat$Ethnicity)
dat$YearOfTime1Assessment <- as.numeric(dat$`Year of Time 1 assessment`)
dat$SM1 <- as.factor(dat$`Satisfaction Measure (SM) 1` )
dat$SM2 <- as.factor(dat$`Satisfaction Measure (SM) 2` )
dat$caseid <- 1:nrow(dat)
dat$YearofBirth <- as.numeric(dat$YearOfTime1Assessment - dat$Age)
dat$Authors <- as.factor(dat$Authors)
dat$Subsample <- as.factor(dat$Subsample)
dat$Year <- as.numeric(dat$`Publication year`)
dat$N <- as.numeric(dat$`N`)
dat$measure <- as.factor(dat$`Multi-item measure`)

# Lag
dat$lag <- as.numeric(dat$`Time lag`)

# PREPARATION FOR MODERATOR ANALYSES

# Continuous variables 
dat$female2 <- dat$Female/100
dat$age2 <- dat$Age
dat$birth_cohort2 <- dat$YearofBirth
dat$time_lag2 <- dat$lag

# Recode Sample type into "0" = Community or student sample" and "1" = nationally representative sample
dat$sample_type2 <- dat$SampleType
dat$sample_type2 <- ifelse(dat$SampleType == "1", 1, dat$SampleType)
dat$sample_type2 <- ifelse(dat$SampleType != "1", 0, dat$sample_type2)

# Recode Country into "1" = USA and "0" = Other
dat$country2 <- dat$Country
dat$country2 <- ifelse(dat$Country == "USA", 1, dat$Country)
dat$country2 <- ifelse(dat$Country != "USA", 0, dat$country2)

# Recode Ethnicity into "1" = White and "0" = Other
dat$ethnicity2 <- dat$Ethnicity
dat$ethnicity2 <- ifelse(dat$Ethnicity == "1", 1, dat$Ethnicity)
dat$ethnicity2 <- ifelse(dat$Ethnicity != "1", 0, dat$ethnicity2)

# Recode Type of Measure into "1" = Multi and "0" = Single
dat$measure2 <- dat$measure

# Cross-lagged
dat$rx1y2 <- as.numeric(dat$`rx1y2`) 
dat$rx2y1 <- as.numeric(dat$`rx2y1`) 

# PREPARATION FOR EFFECT SIZE ANALYSES

# Effect size: x1 predicting y2, controlling for y1
dat$es.x1_y2.y1 <- (dat$rx1y2 - dat$ry1y2*dat$rx1y1)/(1-(dat$rx1y1)^2)

# Effect size: y1 predicting x2, controlling for x1
dat$es.y1_x2.x1 <- (dat$rx2y1 - dat$rx1x2*dat$rx1y1)/(1-(dat$rx1y1)^2)

# CREATE DATA SETS

# Life satisfaction and relationship satisfaction

dat_2 <- subset(dat, SM1 == 1 & SM2 == 2)
dat1R <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_2)
dat2R <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_2)

# Life satisfaction and health satisfaction

dat_3 <- subset(dat, SM1 == 1 & SM2 == 3)
dat1H <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_3)
dat2H <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_3)

# Life satisfaction and job satisfaction

dat_4 <- subset(dat, SM1 == 1 & SM2 == 4)
dat_4$es.x1_y2.y1_A <- ifelse(dat_4$es.x1_y2.y1 > 1, 0.99999, dat_4$es.x1_y2.y1) 
dat1J <- escalc(measure = "ZCOR", ri = es.x1_y2.y1_A, ni = N, data = dat_4)
dat_4$es.y1_x2.x1_A <- ifelse(dat_4$es.y1_x2.x1 > 1, 0.99999, dat_4$es.y1_x2.x1) 
dat2J <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_4)

# Life satisfaction and financial satisfaction

dat_5 <- subset(dat, SM1 == 1 & SM2 == 5)
dat1F <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_5)
dat2F <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_5)

# Life satisfaction and social satisfaction

dat_6 <- subset(dat, SM1 == 1 & SM2 == 6)
dat1S <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_6)
dat2S <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_6)

# Life satisfaction and family satisfaction

dat_7 <- subset(dat, SM1 == 1 & SM2 == 7)
dat1FA <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_7)
dat2FA <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_7)

# Life satisfaction and leisure satisfaction

dat_8 <- subset(dat, SM1 == 1 & SM2 == 8)
dat1LE <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_8)
dat2LE <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_8)

# ----------------------------------------------------------------------- 
# LIFE SATISFACTION AND RELATIONSHIP SATISFACTION
# ----------------------------------------------------------------------- 

# LS ON DS
res.mod.1.age.R <- rma.mv(yi, vi, data = dat1R, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.1.age.R

res.mod.1.birth.R <- rma.mv(yi, vi, data = dat1R, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.1.birth.R

res.mod.1.female.R<- rma.mv(yi, vi, data = dat1R, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.1.female.R

res.mod.1.sample.R <- rma.mv(yi, vi, data = dat1R, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.1.sample.R

res.mod.1.country.R <- rma.mv(yi, vi, data = dat1R, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.1.country.R

res.mod.1.ethnicity.R <- rma.mv(yi, vi, data = dat1R, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.1.ethnicity.R

res.mod.1.measure.R <- rma.mv(yi, vi, data = dat1R, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.1.measure.R

res.mod.1.lag.R <- rma.mv(yi, vi, data = dat1R, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.1.lag.R

# DS ON LS
res.mod.2.age.R <- rma.mv(yi, vi, data = dat2R, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.2.age.R

res.mod.2.birth.R <- rma.mv(yi, vi, data = dat2R, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.2.birth.R

res.mod.2.female.R <- rma.mv(yi, vi, data = dat2R, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.2.female.R

res.mod.2.sample.R <- rma.mv(yi, vi, data = dat2R, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.2.sample.R

res.mod.2.country.R <- rma.mv(yi, vi, data = dat2R, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.2.country.R

res.mod.2.ethnicity.R <- rma.mv(yi, vi, data = dat2R, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.2.ethnicity.R

res.mod.2.measure.R <- rma.mv(yi, vi, data = dat2R, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.2.measure.R

res.mod.2.lag.R <- rma.mv(yi, vi, data = dat2R, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.2.lag.R

# ----------------------------------------------------------------------- 
# LIFE SATISFACTION AND HEALTH SATISFACTION
# ----------------------------------------------------------------------- 

# LS ON DS
res.mod.1.age.H <- rma.mv(yi, vi, data = dat1H, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.1.age.H

res.mod.1.birth.H <- rma.mv(yi, vi, data = dat1H, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.1.birth.H

res.mod.1.female.H <- rma.mv(yi, vi, data = dat1H, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.1.female.H

res.mod.1.sample.H <- rma.mv(yi, vi, data = dat1H, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.1.sample.H

res.mod.1.country.H <- rma.mv(yi, vi, data = dat1H, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.1.country.H

res.mod.1.ethnicity.H <- rma.mv(yi, vi, data = dat1H, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.1.ethnicity.H

res.mod.1.measure.H <- rma.mv(yi, vi, data = dat1H, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.1.measure.H

res.mod.1.lag.H <- rma.mv(yi, vi, data = dat1H, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.1.lag.H

# DS ON LS
res.mod.2.age.H <- rma.mv(yi, vi, data = dat2H, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.2.age.H

res.mod.2.birth.H <- rma.mv(yi, vi, data = dat2H, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.2.birth.H

res.mod.2.female.H <- rma.mv(yi, vi, data = dat2H, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.2.female.H

res.mod.2.sample.H <- rma.mv(yi, vi, data = dat2H, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.2.sample.H

res.mod.2.country.H <- rma.mv(yi, vi, data = dat2H, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.2.country.H

res.mod.2.ethnicity.H <- rma.mv(yi, vi, data = dat2H, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.2.ethnicity.H

res.mod.2.measure.H <- rma.mv(yi, vi, data = dat2H, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.2.measure.H

res.mod.2.lag.H <- rma.mv(yi, vi, data = dat2H, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.2.lag.H

# ----------------------------------------------------------------------- 
# LIFE SATISFACTION AND JOB SATISFACTION
# ----------------------------------------------------------------------- 

# LS ON DS
res.mod.1.age.J <- rma.mv(yi, vi, data = dat1J, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.1.age.J

res.mod.1.birth.J <- rma.mv(yi, vi, data = dat1J, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.1.birth.J

res.mod.1.female.J <- rma.mv(yi, vi, data = dat1J, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.1.female.J

res.mod.1.sample.J <- rma.mv(yi, vi, data = dat1J, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.1.sample.J

res.mod.1.country.J <- rma.mv(yi, vi, data = dat1J, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.1.country.J

res.mod.1.ethnicity.J <- rma.mv(yi, vi, data = dat1J, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.1.ethnicity.J

res.mod.1.measure.J <- rma.mv(yi, vi, data = dat1J, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.1.measure.J

res.mod.1.lag.J <- rma.mv(yi, vi, data = dat1J, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.1.lag.J

# DS ON LS
res.mod.2.age.J <- rma.mv(yi, vi, data = dat2J, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.2.age.J

res.mod.2.birth.J <- rma.mv(yi, vi, data = dat2J, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.2.birth.J

res.mod.2.female.J <- rma.mv(yi, vi, data = dat2J, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.2.female.J

res.mod.2.sample.J <- rma.mv(yi, vi, data = dat2J, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.2.sample.J

res.mod.2.country.J <- rma.mv(yi, vi, data = dat2J, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.2.country.J

res.mod.2.ethnicity.J <- rma.mv(yi, vi, data = dat2J, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.2.ethnicity.J

res.mod.2.measure.J <- rma.mv(yi, vi, data = dat2J, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.2.measure.J

res.mod.2.lag.J <- rma.mv(yi, vi, data = dat2J, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.2.lag.J

# ----------------------------------------------------------------------- 
# LIFE SATISFACTION AND FINANCIAL SATISFACTION
# ----------------------------------------------------------------------- 

# LS ON DS
res.mod.1.age.F <- rma.mv(yi, vi, data = dat1F, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.1.age.F

res.mod.1.birth.F <- rma.mv(yi, vi, data = dat1F, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.1.birth.F

res.mod.1.female.F <- rma.mv(yi, vi, data = dat1F, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.1.female.F

res.mod.1.sample.F <- rma.mv(yi, vi, data = dat1F, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.1.sample.F

res.mod.1.country.F <- rma.mv(yi, vi, data = dat1F, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.1.country.F

res.mod.1.ethnicity.F <- rma.mv(yi, vi, data = dat1F, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.1.ethnicity.F

res.mod.1.measure.F <- rma.mv(yi, vi, data = dat1F, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.1.measure.F

res.mod.1.lag.F <- rma.mv(yi, vi, data = dat1F, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.1.lag.F

# DS ON LS
res.mod.2.age.F <- rma.mv(yi, vi, data = dat2F, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.2.age.F

res.mod.2.birth.F <- rma.mv(yi, vi, data = dat2F, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.2.birth.F

res.mod.2.female.F <- rma.mv(yi, vi, data = dat2F, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.2.female.F

res.mod.2.sample.F <- rma.mv(yi, vi, data = dat2F, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.2.sample.F

res.mod.2.country.F <- rma.mv(yi, vi, data = dat2F, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.2.country.F

res.mod.2.ethnicity.F <- rma.mv(yi, vi, data = dat2F, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.2.ethnicity.F

res.mod.2.measure.F <- rma.mv(yi, vi, data = dat2F, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.2.measure.F

res.mod.2.lag.F <- rma.mv(yi, vi, data = dat2F, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.2.lag.F

# ----------------------------------------------------------------------- 
# LIFE SATISFACTION AND SOCIAL SATISFACTION
# ----------------------------------------------------------------------- 

# LS ON DS
res.mod.1.age.S <- rma.mv(yi, vi, data = dat1S, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.1.age.S

res.mod.1.birth.S <- rma.mv(yi, vi, data = dat1S, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.1.birth.S

res.mod.1.female.S <- rma.mv(yi, vi, data = dat1S, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.1.female.S

res.mod.1.sample.S <- rma.mv(yi, vi, data = dat1S, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.1.sample.S

res.mod.1.country.S <- rma.mv(yi, vi, data = dat1S, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.1.country.S

res.mod.1.ethnicity.S <- rma.mv(yi, vi, data = dat1S, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.1.ethnicity.S

res.mod.1.measure.S <- rma.mv(yi, vi, data = dat1S, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.1.measure.S

res.mod.1.lag.S <- rma.mv(yi, vi, data = dat1S, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.1.lag.S

# DS ON LS
res.mod.2.age.S <- rma.mv(yi, vi, data = dat2S, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.2.age.S

res.mod.2.birth.S <- rma.mv(yi, vi, data = dat2S, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.2.birth.S

res.mod.2.female.S <- rma.mv(yi, vi, data = dat2S, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.2.female.S

res.mod.2.sample.S <- rma.mv(yi, vi, data = dat2S, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.2.sample.S

res.mod.2.country.S <- rma.mv(yi, vi, data = dat2S, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.2.country.S

res.mod.2.ethnicity.S <- rma.mv(yi, vi, data = dat2S, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.2.ethnicity.S

res.mod.2.measure.S <- rma.mv(yi, vi, data = dat2S, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.2.measure.S

res.mod.2.lag.S <- rma.mv(yi, vi, data = dat2S, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.2.lag.S

# ----------------------------------------------------------------------- 
# LIFE SATISFACTION AND FAMILY SATISFACTION
# ----------------------------------------------------------------------- 

# LS ON DS
res.mod.1.age.FA <- rma.mv(yi, vi, data = dat1FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.1.age.FA

res.mod.1.birth.FA <- rma.mv(yi, vi, data = dat1FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.1.birth.FA

res.mod.1.female.FA <- rma.mv(yi, vi, data = dat1FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.1.female.FA

res.mod.1.sample.FA <- rma.mv(yi, vi, data = dat1FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.1.sample.FA

res.mod.1.country.FA <- rma.mv(yi, vi, data = dat1FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.1.country.FA

res.mod.1.ethnicity.FA <- rma.mv(yi, vi, data = dat1FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.1.ethnicity.FA

res.mod.1.measure.FA <- rma.mv(yi, vi, data = dat1FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.1.measure.FA

res.mod.1.lag.FA <- rma.mv(yi, vi, data = dat1FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.1.lag.FA

# DS ON LS
res.mod.2.age.FA <- rma.mv(yi, vi, data = dat2FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.2.age.FA

res.mod.2.birth.FA <- rma.mv(yi, vi, data = dat2FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.2.birth.FA

res.mod.2.female.FA <- rma.mv(yi, vi, data = dat2FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.2.female.FA

res.mod.2.sample.FA <- rma.mv(yi, vi, data = dat2FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.2.sample.FA

res.mod.2.country.FA <- rma.mv(yi, vi, data = dat2FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.2.country.FA

res.mod.2.ethnicity.FA <- rma.mv(yi, vi, data = dat2FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.2.ethnicity.FA

res.mod.2.measure.FA <- rma.mv(yi, vi, data = dat2FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.2.measure.FA

res.mod.2.lag.FA <- rma.mv(yi, vi, data = dat2FA, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.2.lag.FA

# ----------------------------------------------------------------------- 
# LIFE SATISFACTION AND LEISURE SATISFACTION
# ----------------------------------------------------------------------- 

# LS ON DS
res.mod.1.age.LE <- rma.mv(yi, vi, data = dat1LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.1.age.LE

res.mod.1.birth.LE <- rma.mv(yi, vi, data = dat1LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.1.birth.LE

res.mod.1.female.LE <- rma.mv(yi, vi, data = dat1LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.1.female.LE

res.mod.1.sample.LE <- rma.mv(yi, vi, data = dat1LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.1.sample.LE

res.mod.1.country.LE <- rma.mv(yi, vi, data = dat1LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.1.country.LE

res.mod.1.ethnicity.LE <- rma.mv(yi, vi, data = dat1LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.1.ethnicity.LE

res.mod.1.measure.LE <- rma.mv(yi, vi, data = dat1LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.1.measure.LE

res.mod.1.lag.LE <- rma.mv(yi, vi, data = dat1LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.1.lag.LE

# DS ON LS
res.mod.2.age.LE <- rma.mv(yi, vi, data = dat2LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ age2, method = "REML", digits = 3)
res.mod.2.age.LE

res.mod.2.birth.LE <- rma.mv(yi, vi, data = dat2LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ birth_cohort2, method = "REML", digits = 3)
res.mod.2.birth.LE

res.mod.2.female.LE <- rma.mv(yi, vi, data = dat2LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ female2, method = "REML", digits = 3)
res.mod.2.female.LE

res.mod.2.sample.LE <- rma.mv(yi, vi, data = dat2LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ sample_type2, method = "REML", digits = 3)
res.mod.2.sample.LE

res.mod.2.country.LE <- rma.mv(yi, vi, data = dat2LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ country2, method = "REML", digits = 3)
res.mod.2.country.LE

res.mod.2.ethnicity.LE <- rma.mv(yi, vi, data = dat2LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ ethnicity2, method = "REML", digits = 3)
res.mod.2.ethnicity.LE

res.mod.2.measure.LE <- rma.mv(yi, vi, data = dat2LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ measure2, method = "REML", digits = 3)
res.mod.2.measure.LE

res.mod.2.lag.LE <- rma.mv(yi, vi, data = dat2LE, random = ~ 1 | Article_ID/Sample_ID, mods =~ time_lag2, method = "REML", digits = 3)
res.mod.2.lag.LE

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# DYNAMIC PANEL MODELS (TABLE S9)
# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

### LOAD REQUIRED PACKAGES ####################################################

## load metaSEM
if(!require(metaSEM)){install.packages('metaSEM')}
library(metaSEM)
library(readxl)
library(dplyr)
library(tidyr)

## load extra functions to read in data
source("http://www.suzannejak.nl/MASEM_functions.R")

### PREPARE DATA ###############################################################

## Read in data 
data_all_2 <- read_excel("Data - Life Satisfaction and Domain Satisfaction.xlsx", na = "NA")
data_all <- data_all_2[which(data_all_2$`Exclusion criteria` == 0), ]
head(data_all)

# PREPARATION FOR MODERATOR ANALYSES 

# Continuous variables 
data_all$Age <- as.numeric(data_all$`Age`)
data_all$YearOfTime1Assessment <- as.numeric(data_all$`Year of Time 1 assessment`)
data_all$YearofBirth <- as.numeric(data_all$YearOfTime1Assessment - data_all$Age)
data_all$birth_cohort2 <- data_all$YearofBirth
data_all$female2 <- data_all$Female/100
data_all$age2 <- data_all$Age
data_all$time_lag2 <- data_all$`Time lag`

# Recode Sample type into "0" = Community or student sample" and "1" = nationally representative sample
data_all$sample_type2 <- data_all$`Sample type`
data_all$sample_type2 <- ifelse(data_all$`Sample type` == "1", 1, data_all$`Sample type`)
data_all$sample_type2 <- ifelse(data_all$`Sample type` != "1", 0, data_all$sample_type2)
data_all$sample_type2 <- as.numeric(data_all$sample_type2)

# Recode Country into "1" = USA and "0" = Other
table(data_all$Country)
data_all$country2 <- data_all$Country
data_all$country2 <- ifelse(data_all$Country == "USA", 1, data_all$Country)
data_all$country2 <- ifelse(data_all$Country != "USA", 0, data_all$country2)
data_all$country2 <- as.numeric(data_all$country2)
table(data_all$country2)

# Recode Ethnicity into "1" = White and "0" = Other
data_all$ethnicity2 <- data_all$Ethnicity
data_all$ethnicity2 <- ifelse(data_all$Ethnicity == "1", 1, data_all$Ethnicity)
data_all$ethnicity2 <- ifelse(data_all$Ethnicity != "1", 0, data_all$ethnicity2)
data_all$ethnicity2 <- as.numeric(data_all$ethnicity2)

# For analyses with ethnicity, select this term (otherwise not)
data_all <- data_all %>%
  drop_na(ethnicity2)
data_all$ethnicity2

# Recode Type of Measure into "1" = Multi and "0" = Single
data_all$measure2 <- data_all$`Multi-item measure`

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND RELATIONSHIP SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

data <- subset(data_all, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 2)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(data[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <- data$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

## Dynamic panel model with equality constraints
DPM <- ' 

  #create latent variable for unit effect
  x =~ unx*x2 + unx*x3
  y =~ uny*y2 + uny*y3

  #autoregressive and cross-lagged effects
  x2 ~ cxy*y1 + ax*x1
  x3 ~ cxy*y2 + ax*x2
  y2 ~ cyx*x1 + ay*y1
  y3 ~ cyx*x2 + ay*y2
  
  #wave specific correlations
  x1 ~~ y1
  x2 ~~ y2
  x3 ~~ y3
  
  #initial correlations
  x ~~ y
  x ~~ x1 + y1
  y ~~ x1 + y1
  
  #variances and residualvariances
  x1 ~~ 1*x1
  y1 ~~ 1*y1
   
  x2 ~~ x2
  x3 ~~ x3
  y2 ~~ y2 
  y3 ~~ y3 
  
'
###CONVERT LAVAAN MODEL IN MATRICES FOR METASEM#################################

RAM1 <- lavaan2RAM(DPM, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM, fitIndices = TRUE)

## residual variances
Sres <- mx.fitDPM$mx.fit$Smatrix$result
Sres <- as.matrix(diag(Sres))
dimnames(Sres) <- list(colnames(mx.fitDPM$mx.model$S0$labels),'(residual) variance')
round(Sres,4)

###############################################################################

## CATERGORIAL 

###############################################################################

# SAMPLE TYPE

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, sample_type2=data$sample_type2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$sample_type2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.sample_type2",0,0,0,0,
                  0,0,0,0,"0*data.sample_type2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.sample_type2",0,0,0,0,0,0,0, 
                  0,"0*data.sample_type2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_sample_type2_cr <- osmasem(model.name="DPM_sample_type2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_sample_type2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_sample_type2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_sample_type2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_sample_type2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$sample_type2))

###############################################################################

# COUNTRY

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, country2=data$country2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$country2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.country2",0,0,0,0,
                  0,0,0,0,"0*data.country2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.country2",0,0,0,0,0,0,0, 
                  0,"0*data.country2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)


## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_country_cr <- osmasem(model.name="DPM_country_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_country_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_country_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_country_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_country_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$country2))

###############################################################################

# ETHNICITY

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, ethnicity2=data$ethnicity2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$ethnicity2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.ethnicity2",0,0,0,0,
                  0,0,0,0,"0*data.ethnicity2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.ethnicity2",0,0,0,0,0,0,0, 
                  0,"0*data.ethnicity2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_ethnicity2_cr <- osmasem(model.name="DPM_ethnicity2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_ethnicity2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_ethnicity2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_ethnicity2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_ethnicity2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$ethnicity2))

###############################################################################

# TYPE OF MEASURE

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, measure2=data$measure2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$measure2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.measure2",0,0,0,0,
                  0,0,0,0,"0*data.measure2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.measure2",0,0,0,0,0,0,0, 
                  0,"0*data.measure2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_measure2_cr <- osmasem(model.name="DPM_measure2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_measure2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_measure2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_measure2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_measure2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$measure2))

###############################################################################

###MODERATOR ANALYSIS: CONTINUOUS

###############################################################################

# FEMALE

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, female2=(data$female2),
                         check.names=FALSE)

# Create a new data frame that includes only non-NA rows for 'female2'
my.df.female <- list(
  data = my.df$data[!is.na(my.df$data$female2), ],
  n = my.df$n,
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.female$data$female2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.female2",0,0,0,0,
                  0,0,0,0,"0*data.female2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.female2",0,0,0,0,0,0,0, 
                  0,"0*data.female2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_female2_cr <- osmasem(model.name="DPM_female2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.female)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_female2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_female2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_female2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_female2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$female2))

###############################################################################

# AGE

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, Age=scale(data$Age),
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'Age'
my.df.age <- list(
  data = my.df$data[!is.na(my.df$data$Age), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.age$data$Age

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.Age",0,0,0,0,
                  0,0,0,0,"0*data.Age",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.Age",0,0,0,0,0,0,0, 
                  0,"0*data.Age",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_age_cr <- osmasem(model.name="DPM_age_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.age)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_age_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_age_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_age_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_age_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$Age))

###############################################################################

# MEAN YEAR OF BIRTH

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, birth_cohort2=data$birth_cohort2,
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'birth_cohort2'
my.df.birth <- list(
  data = my.df$data[!is.na(my.df$data$birth_cohort2), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.birth$data$birth_cohort2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.birth_cohort2",0,0,0,0,
                  0,0,0,0,"0*data.birth_cohort2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.birth_cohort2",0,0,0,0,0,0,0, 
                  0,"0*data.birth_cohort2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_birth_cohort2_cr <- osmasem(model.name="DPM_birth_cohort2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.birth)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_birth_cohort2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$birth_cohort2))

###############################################################################

# TIME LAG

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, time_lag2=data$time_lag2,
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'time_lag2'
my.df.lag <- list(
  data = my.df$data[!is.na(my.df$data$time_lag2), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.lag$data$time_lag2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.time_lag2",0,0,0,0,
                  0,0,0,0,"0*data.time_lag2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.time_lag2",0,0,0,0,0,0,0, 
                  0,"0*data.time_lag2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_time_lag2_cr <- osmasem(model.name="DPM_time_lag2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.lag)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_time_lag2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_time_lag2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_time_lag2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_time_lag2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$time_lag2))

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND JOB SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

data <- subset(data_all, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 4)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(data[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <- data$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

## Dynamic panel model with equality constraints
DPM <- ' 

  #create latent variable for unit effect
  x =~ unx*x2 + unx*x3
  y =~ uny*y2 + uny*y3

  #autoregressive and cross-lagged effects
  x2 ~ cxy*y1 + ax*x1
  x3 ~ cxy*y2 + ax*x2
  y2 ~ cyx*x1 + ay*y1
  y3 ~ cyx*x2 + ay*y2
  
  #wave specific correlations
  x1 ~~ y1
  x2 ~~ y2
  x3 ~~ y3
  
  #initial correlations
  x ~~ y
  x ~~ x1 + y1
  y ~~ x1 + y1
  
  #variances and residualvariances
  x1 ~~ 1*x1
  y1 ~~ 1*y1
   
  x2 ~~ x2
  x3 ~~ x3
  y2 ~~ y2 
  y3 ~~ y3 
  
'
###CONVERT LAVAAN MODEL IN MATRICES FOR METASEM#################################

RAM1 <- lavaan2RAM(DPM, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM, fitIndices = TRUE)

## residual variances
Sres <- mx.fitDPM$mx.fit$Smatrix$result
Sres <- as.matrix(diag(Sres))
dimnames(Sres) <- list(colnames(mx.fitDPM$mx.model$S0$labels),'(residual) variance')
round(Sres,4)

###############################################################################

## CATERGORIAL 

###############################################################################

# SAMPLE TYPE

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, sample_type2=data$sample_type2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$sample_type2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.sample_type2",0,0,0,0,
                  0,0,0,0,"0*data.sample_type2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.sample_type2",0,0,0,0,0,0,0, 
                  0,"0*data.sample_type2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_sample_type2_cr <- osmasem(model.name="DPM_sample_type2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_sample_type2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_sample_type2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_sample_type2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_sample_type2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$sample_type2))

###############################################################################

# COUNTRY

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, country2=data$country2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$country2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.country2",0,0,0,0,
                  0,0,0,0,"0*data.country2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.country2",0,0,0,0,0,0,0, 
                  0,"0*data.country2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)


## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_country_cr <- osmasem(model.name="DPM_country_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_country_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_country_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_country_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_country_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$country2))

###############################################################################

# ETHNICITY

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, ethnicity2=data$ethnicity2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$ethnicity2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.ethnicity2",0,0,0,0,
                  0,0,0,0,"0*data.ethnicity2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.ethnicity2",0,0,0,0,0,0,0, 
                  0,"0*data.ethnicity2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_ethnicity2_cr <- osmasem(model.name="DPM_ethnicity2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_ethnicity2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_ethnicity2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_ethnicity2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_ethnicity2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$ethnicity2))

###############################################################################

# TYPE OF MEASURE

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, measure2=data$measure2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$measure2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.measure2",0,0,0,0,
                  0,0,0,0,"0*data.measure2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.measure2",0,0,0,0,0,0,0, 
                  0,"0*data.measure2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_measure2_cr <- osmasem(model.name="DPM_measure2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_measure2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_measure2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_measure2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_measure2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$measure2))

###############################################################################

###MODERATOR ANALYSIS: CONTINUOUS

###############################################################################

# FEMALE

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, female2=(data$female2),
                         check.names=FALSE)

# Create a new data frame that includes only non-NA rows for 'female2'
my.df.female <- list(
  data = my.df$data[!is.na(my.df$data$female2), ],
  n = my.df$n,
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.female$data$female2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.female2",0,0,0,0,
                  0,0,0,0,"0*data.female2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.female2",0,0,0,0,0,0,0, 
                  0,"0*data.female2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_female2_cr <- osmasem(model.name="DPM_female2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.female)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_female2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_female2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_female2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_female2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$female2))

###############################################################################

# AGE

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, Age=scale(data$Age),
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'Age'
my.df.age <- list(
  data = my.df$data[!is.na(my.df$data$Age), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.age$data$Age

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.Age",0,0,0,0,
                  0,0,0,0,"0*data.Age",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.Age",0,0,0,0,0,0,0, 
                  0,"0*data.Age",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_age_cr <- osmasem(model.name="DPM_age_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.age)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_age_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_age_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_age_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_age_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$Age))

###############################################################################

# MEAN YEAR OF BIRTH

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, birth_cohort2=data$birth_cohort2,
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'birth_cohort2'
my.df.birth <- list(
  data = my.df$data[!is.na(my.df$data$birth_cohort2), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.birth$data$birth_cohort2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.birth_cohort2",0,0,0,0,
                  0,0,0,0,"0*data.birth_cohort2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.birth_cohort2",0,0,0,0,0,0,0, 
                  0,"0*data.birth_cohort2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_birth_cohort2_cr <- osmasem(model.name="DPM_birth_cohort2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.birth)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_birth_cohort2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$birth_cohort2))

###############################################################################

# TIME LAG

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, time_lag2=data$time_lag2,
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'time_lag2'
my.df.lag <- list(
  data = my.df$data[!is.na(my.df$data$time_lag2), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.lag$data$time_lag2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.time_lag2",0,0,0,0,
                  0,0,0,0,"0*data.time_lag2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.time_lag2",0,0,0,0,0,0,0, 
                  0,"0*data.time_lag2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_time_lag2_cr <- osmasem(model.name="DPM_time_lag2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.lag)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_time_lag2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_time_lag2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_time_lag2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_time_lag2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$time_lag2))

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND SOCIAL SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

data <- subset(data_all, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 6)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(data[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <- data$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

##Dynamic panel model with equality constraints
DPM <- ' 

  #create latent variable for unit effect
  x =~ unx*x2 + unx*x3
  y =~ uny*y2 + uny*y3

  #autoregressive and cross-lagged effects
  x2 ~ cxy*y1 + ax*x1
  x3 ~ cxy*y2 + ax*x2
  y2 ~ cyx*x1 + ay*y1
  y3 ~ cyx*x2 + ay*y2
  
  #wave specific correlations
  x1 ~~ y1
  x2 ~~ y2
  x3 ~~ y3
  
  #initial correlations
  x ~~ y
  x ~~ x1 + y1
  y ~~ x1 + y1
  
  #variances and residualvariances
  x1 ~~ 1*x1
  y1 ~~ 1*y1
   
  x2 ~~ x2
  x3 ~~ x3
  y2 ~~ y2 
  y3 ~~ y3 
  
'
###CONVERT LAVAAN MODEL IN MATRICES FOR METASEM#################################

RAM1 <- lavaan2RAM(DPM, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM, fitIndices = TRUE)

## residual variances
Sres <- mx.fitDPM$mx.fit$Smatrix$result
Sres <- as.matrix(diag(Sres))
dimnames(Sres) <- list(colnames(mx.fitDPM$mx.model$S0$labels),'(residual) variance')
round(Sres,4)

###############################################################################

## CATERGORIAL 

###############################################################################

# SAMPLE TYPE

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, sample_type2=data$sample_type2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$sample_type2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.sample_type2",0,0,0,0,
                  0,0,0,0,"0*data.sample_type2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.sample_type2",0,0,0,0,0,0,0, 
                  0,"0*data.sample_type2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_sample_type2_cr <- osmasem(model.name="DPM_sample_type2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_sample_type2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_sample_type2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_sample_type2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_sample_type2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$sample_type2))

###############################################################################

# COUNTRY

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, country2=data$country2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$country2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.country2",0,0,0,0,
                  0,0,0,0,"0*data.country2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.country2",0,0,0,0,0,0,0, 
                  0,"0*data.country2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)


## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_country_cr <- osmasem(model.name="DPM_country_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_country_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_country_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_country_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_country_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$country2))

###############################################################################

# ETHNICITY

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, ethnicity2=data$ethnicity2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$ethnicity2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.ethnicity2",0,0,0,0,
                  0,0,0,0,"0*data.ethnicity2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.ethnicity2",0,0,0,0,0,0,0, 
                  0,"0*data.ethnicity2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_ethnicity2_cr <- osmasem(model.name="DPM_ethnicity2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_ethnicity2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_ethnicity2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_ethnicity2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_ethnicity2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$ethnicity2))

###############################################################################

# TYPE OF MEASURE

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, measure2=data$measure2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$measure2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.measure2",0,0,0,0,
                  0,0,0,0,"0*data.measure2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.measure2",0,0,0,0,0,0,0, 
                  0,"0*data.measure2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_measure2_cr <- osmasem(model.name="DPM_measure2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_measure2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_measure2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_measure2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_measure2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$measure2))

###############################################################################

###MODERATOR ANALYSIS: CONTINUOUS

###############################################################################

# FEMALE

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, female2=(data$female2),
                         check.names=FALSE)

# Create a new data frame that includes only non-NA rows for 'female2'
my.df.female <- list(
  data = my.df$data[!is.na(my.df$data$female2), ],
  n = my.df$n,
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.female$data$female2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.female2",0,0,0,0,
                  0,0,0,0,"0*data.female2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.female2",0,0,0,0,0,0,0, 
                  0,"0*data.female2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_female2_cr <- osmasem(model.name="DPM_female2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.female)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_female2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_female2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_female2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_female2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$female2))

###############################################################################

# AGE

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, Age=scale(data$Age),
                         check.names=FALSE)
# Create a new list (or data frame) that includes only non-NA rows for 'Age'
my.df.age <- list(
  data = my.df$data[!is.na(my.df$data$Age), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

#check, if moderator variable was added to the data frame
my.df.age$data$Age

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

#define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

#matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.Age",0,0,0,0,
                  0,0,0,0,"0*data.Age",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.Age",0,0,0,0,0,0,0, 
                  0,"0*data.Age",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_age_cr <- osmasem(model.name="DPM_age_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.age)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_age_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_age_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_age_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_age_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$Age))

###############################################################################

# MEAN YEAR OF BIRTH

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, birth_cohort2=data$birth_cohort2,
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'birth_cohort2'
my.df.birth <- list(
  data = my.df$data[!is.na(my.df$data$birth_cohort2), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.birth$data$birth_cohort2
###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.birth_cohort2",0,0,0,0,
                  0,0,0,0,"0*data.birth_cohort2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.birth_cohort2",0,0,0,0,0,0,0, 
                  0,"0*data.birth_cohort2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_birth_cohort2_cr <- osmasem(model.name="DPM_birth_cohort2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.birth)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_birth_cohort2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$birth_cohort2))

###############################################################################

# TIME LAG

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, time_lag2=data$time_lag2,
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'time_lag2'
my.df.lag <- list(
  data = my.df$data[!is.na(my.df$data$time_lag2), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.lag$data$time_lag2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.time_lag2",0,0,0,0,
                  0,0,0,0,"0*data.time_lag2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.time_lag2",0,0,0,0,0,0,0, 
                  0,"0*data.time_lag2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_time_lag2_cr <- osmasem(model.name="DPM_time_lag2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.lag)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_time_lag2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_time_lag2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_time_lag2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_time_lag2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$time_lag2))

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND FAMILY SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

data <- subset(data_all, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 7)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(data[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <- data$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

## Dynamic panel model with equality constraints
DPM <- ' 

  #create latent variable for unit effect
  x =~ unx*x2 + unx*x3
  y =~ uny*y2 + uny*y3

  #autoregressive and cross-lagged effects
  x2 ~ cxy*y1 + ax*x1
  x3 ~ cxy*y2 + ax*x2
  y2 ~ cyx*x1 + ay*y1
  y3 ~ cyx*x2 + ay*y2
  
  #wave specific correlations
  x1 ~~ y1
  x2 ~~ y2
  x3 ~~ y3
  
  #initial correlations
  x ~~ y
  x ~~ x1 + y1
  y ~~ x1 + y1
  
  #variances and residualvariances
  x1 ~~ 1*x1
  y1 ~~ 1*y1
   
  x2 ~~ x2
  x3 ~~ x3
  y2 ~~ y2 
  y3 ~~ y3 
  
'
###CONVERT LAVAAN MODEL IN MATRICES FOR METASEM#################################

RAM1 <- lavaan2RAM(DPM, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM, fitIndices = TRUE)

## residual variances
Sres <- mx.fitDPM$mx.fit$Smatrix$result
Sres <- as.matrix(diag(Sres))
dimnames(Sres) <- list(colnames(mx.fitDPM$mx.model$S0$labels),'(residual) variance')
round(Sres,4)

###############################################################################

## CATERGORIAL 

###############################################################################

# SAMPLE TYPE

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, sample_type2=data$sample_type2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$sample_type2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.sample_type2",0,0,0,0,
                  0,0,0,0,"0*data.sample_type2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.sample_type2",0,0,0,0,0,0,0, 
                  0,"0*data.sample_type2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_sample_type2_cr <- osmasem(model.name="DPM_sample_type2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_sample_type2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_sample_type2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_sample_type2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_sample_type2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$sample_type2))

###############################################################################

# COUNTRY

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, country2=data$country2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$country2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.country2",0,0,0,0,
                  0,0,0,0,"0*data.country2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.country2",0,0,0,0,0,0,0, 
                  0,"0*data.country2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)


## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_country_cr <- osmasem(model.name="DPM_country_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_country_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_country_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_country_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_country_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$country2))

###############################################################################

# ETHNICITY

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, ethnicity2=data$ethnicity2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$ethnicity2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.ethnicity2",0,0,0,0,
                  0,0,0,0,"0*data.ethnicity2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.ethnicity2",0,0,0,0,0,0,0, 
                  0,"0*data.ethnicity2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_ethnicity2_cr <- osmasem(model.name="DPM_ethnicity2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_ethnicity2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_ethnicity2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_ethnicity2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_ethnicity2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$ethnicity2))

###############################################################################

# TYPE OF MEASURE

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, measure2=data$measure2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$measure2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.measure2",0,0,0,0,
                  0,0,0,0,"0*data.measure2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.measure2",0,0,0,0,0,0,0, 
                  0,"0*data.measure2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_measure2_cr <- osmasem(model.name="DPM_measure2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_measure2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_measure2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_measure2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_measure2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$measure2))

###############################################################################

###MODERATOR ANALYSIS: CONTINUOUS

###############################################################################

# FEMALE

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, female2=(data$female2),
                         check.names=FALSE)

# Create a new data frame that includes only non-NA rows for 'female2'
my.df.female <- list(
  data = my.df$data[!is.na(my.df$data$female2), ],
  n = my.df$n,
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.female$data$female2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.female2",0,0,0,0,
                  0,0,0,0,"0*data.female2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.female2",0,0,0,0,0,0,0, 
                  0,"0*data.female2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_female2_cr <- osmasem(model.name="DPM_female2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.female)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_female2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_female2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_female2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_female2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$female2))

###############################################################################

# AGE

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, Age=scale(data$Age),
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'Age'
my.df.age <- list(
  data = my.df$data[!is.na(my.df$data$Age), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.age$data$Age

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.Age",0,0,0,0,
                  0,0,0,0,"0*data.Age",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.Age",0,0,0,0,0,0,0, 
                  0,"0*data.Age",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_age_cr <- osmasem(model.name="DPM_age_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.age)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_age_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_age_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_age_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_age_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$Age))

###############################################################################

# MEAN YEAR OF BIRTH

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, birth_cohort2=data$birth_cohort2,
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'birth_cohort2'
my.df.birth <- list(
  data = my.df$data[!is.na(my.df$data$birth_cohort2), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.birth$data$birth_cohort2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.birth_cohort2",0,0,0,0,
                  0,0,0,0,"0*data.birth_cohort2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.birth_cohort2",0,0,0,0,0,0,0, 
                  0,"0*data.birth_cohort2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_birth_cohort2_cr <- osmasem(model.name="DPM_birth_cohort2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.birth)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_birth_cohort2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$birth_cohort2))

###############################################################################

# TIME LAG

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, time_lag2=data$time_lag2,
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'time_lag2'
my.df.lag <- list(
  data = my.df$data[!is.na(my.df$data$time_lag2), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.lag$data$time_lag2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.time_lag2",0,0,0,0,
                  0,0,0,0,"0*data.time_lag2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.time_lag2",0,0,0,0,0,0,0, 
                  0,"0*data.time_lag2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_time_lag2_cr <- osmasem(model.name="DPM_time_lag2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.lag)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_time_lag2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_time_lag2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_time_lag2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_time_lag2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$time_lag2))

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND LEISURE SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

data <- subset(data_all, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 8)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(data[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <- data$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

## Dynamic panel model with equality constraints
DPM <- ' 

  #create latent variable for unit effect
  x =~ unx*x2 + unx*x3
  y =~ uny*y2 + uny*y3

  #autoregressive and cross-lagged effects
  x2 ~ cxy*y1 + ax*x1
  x3 ~ cxy*y2 + ax*x2
  y2 ~ cyx*x1 + ay*y1
  y3 ~ cyx*x2 + ay*y2
  
  #wave specific correlations
  x1 ~~ y1
  x2 ~~ y2
  x3 ~~ y3
  
  #initial correlations
  x ~~ y
  x ~~ x1 + y1
  y ~~ x1 + y1
  
  #variances and residualvariances
  x1 ~~ 1*x1
  y1 ~~ 1*y1
   
  x2 ~~ x2
  x3 ~~ x3
  y2 ~~ y2 
  y3 ~~ y3 
  
'
###CONVERT LAVAAN MODEL IN MATRICES FOR METASEM#################################

RAM1 <- lavaan2RAM(DPM, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM, fitIndices = TRUE)

## residual variances
Sres <- mx.fitDPM$mx.fit$Smatrix$result
Sres <- as.matrix(diag(Sres))
dimnames(Sres) <- list(colnames(mx.fitDPM$mx.model$S0$labels),'(residual) variance')
round(Sres,4)

###############################################################################

## CATERGORIAL 

###############################################################################

# SAMPLE TYPE

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, sample_type2=data$sample_type2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$sample_type2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.sample_type2",0,0,0,0,
                  0,0,0,0,"0*data.sample_type2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.sample_type2",0,0,0,0,0,0,0, 
                  0,"0*data.sample_type2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_sample_type2_cr <- osmasem(model.name="DPM_sample_type2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_sample_type2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_sample_type2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_sample_type2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_sample_type2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$sample_type2))

###############################################################################

# COUNTRY

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, country2=data$country2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$country2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.country2",0,0,0,0,
                  0,0,0,0,"0*data.country2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.country2",0,0,0,0,0,0,0, 
                  0,"0*data.country2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)


## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_country_cr <- osmasem(model.name="DPM_country_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_country_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_country_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_country_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_country_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$country2))

###############################################################################

# ETHNICITY

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, ethnicity2=data$ethnicity2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$ethnicity2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.ethnicity2",0,0,0,0,
                  0,0,0,0,"0*data.ethnicity2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.ethnicity2",0,0,0,0,0,0,0, 
                  0,"0*data.ethnicity2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_ethnicity2_cr <- osmasem(model.name="DPM_ethnicity2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_ethnicity2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_ethnicity2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_ethnicity2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_ethnicity2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$ethnicity2))

###############################################################################

# TYPE OF MEASURE

##PREPARE DATA#################################################################

# add the variable to the data frame
my.df$data <- data.frame(my.df$data, measure2=data$measure2,
                         check.names=FALSE)
# check, if moderator variable was added to the data frame
head(my.df$data)
data$measure2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects
A1_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.measure2",0,0,0,0,
                  0,0,0,0,"0*data.measure2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.measure2",0,0,0,0,0,0,0, 
                  0,"0*data.measure2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M1_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A1_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_measure2_cr <- osmasem(model.name="DPM_measure2_cr", Mmatrix=M1_cr, Tmatrix=T1, data=my.df)

## Overall moderator test (anova) where p > .05 indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_measure2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_measure2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_measure2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_measure2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$measure2))

###############################################################################

###MODERATOR ANALYSIS: CONTINUOUS

###############################################################################

# FEMALE

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, female2=(data$female2),
                         check.names=FALSE)

# Create a new data frame that includes only non-NA rows for 'female2'
my.df.female <- list(
  data = my.df$data[!is.na(my.df$data$female2), ],
  n = my.df$n,
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.female$data$female2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.female2",0,0,0,0,
                  0,0,0,0,"0*data.female2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.female2",0,0,0,0,0,0,0, 
                  0,"0*data.female2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_female2_cr <- osmasem(model.name="DPM_female2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.female)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_female2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_female2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_female2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_female2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$female2))

###############################################################################

# AGE

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, Age=scale(data$Age),
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'Age'
my.df.age <- list(
  data = my.df$data[!is.na(my.df$data$Age), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.age$data$Age

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.Age",0,0,0,0,
                  0,0,0,0,"0*data.Age",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.Age",0,0,0,0,0,0,0, 
                  0,"0*data.Age",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_age_cr <- osmasem(model.name="DPM_age_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.age)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_age_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_age_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_age_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_age_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$Age))

###############################################################################

# MEAN YEAR OF BIRTH

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, birth_cohort2=data$birth_cohort2,
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'birth_cohort2'
my.df.birth <- list(
  data = my.df$data[!is.na(my.df$data$birth_cohort2), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.birth$data$birth_cohort2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.birth_cohort2",0,0,0,0,
                  0,0,0,0,"0*data.birth_cohort2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.birth_cohort2",0,0,0,0,0,0,0, 
                  0,"0*data.birth_cohort2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_birth_cohort2_cr <- osmasem(model.name="DPM_birth_cohort2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.birth)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_birth_cohort2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_birth_cohort2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$birth_cohort2))

###############################################################################

# TIME LAG

##PREPARE DATA#################################################################

## standardize and add the variable to the data frame (here mean age as an example)
my.df$data <- data.frame(my.df$data, time_lag2=data$time_lag2,
                         check.names=FALSE)

# Create a new list (or data frame) that includes only non-NA rows for 'time_lag2'
my.df.lag <- list(
  data = my.df$data[!is.na(my.df$data$time_lag2), ],
  n = my.df$n,  # Preserving other components if needed
  obslabels = my.df$obslabels,
  ylabels = my.df$ylabels,
  vlabels = my.df$vlabels
)

# check, if moderator variable was added to the data frame
my.df.lag$data$time_lag2

###CREATE DATA MATRIX FOR MODERATING EFFECTS###################################

# define row and column names
rows <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
columns <- c("x1", "x2", "x3", "y1", "y2", "y3", "x", "y")
names <- list(rows, columns)

# matrix, with moderating effects only on cross-lagged effects 
A2_cr <- matrix(c(0,0,0,0,0,0,0,0,
                  0,0,0,"0*data.time_lag2",0,0,0,0,
                  0,0,0,0,"0*data.time_lag2",0,0,0,
                  0,0,0,0,0,0,0,0,
                  "0*data.time_lag2",0,0,0,0,0,0,0, 
                  0,"0*data.time_lag2",0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0,
                  0,0,0,0,0,0,0,0),
                nrow=8, ncol=8, byrow=TRUE, dimnames = names)

## Create the model implied correlation structure with moderator
M2_cr <- create.vechsR(A0=RAM1$A, S0=RAM1$S, Ax=A2_cr, F=RAM1$F)

###FIT MODEL###################################################################

## Fit model with moderator
mx.fitDPM_time_lag2_cr <- osmasem(model.name="DPM_time_lag2_cr", Mmatrix=M2_cr, Tmatrix=T1, data=my.df.lag)

## Overall moderator test (anova) where significance indicates at least one path (auto-regressive and/or cross-lagged) is significantly influenced by moderator variable
anova(mx.fitDPM_time_lag2_cr,mx.fitDPM)

## Examine model output to identify paths that are significantly influenced by moderator variable  (effects with suffix _1 are relevant)
summary(mx.fitDPM_time_lag2_cr)

## Examine residual heterogeneity
osmasemR2(mx.fitDPM_time_lag2_cr,mx.fitDPM)$Tau2.1

## R2 indicates how much heterogeneity is explained by moderator variable (for each correlation coefficient in the matrix (1-15))
osmasemR2(mx.fitDPM_time_lag2_cr,mx.fitDPM)$R2

## Number of samples (k)
sum(!is.na(data$time_lag2))
