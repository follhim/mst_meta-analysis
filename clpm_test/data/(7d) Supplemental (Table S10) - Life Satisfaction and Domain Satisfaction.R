# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# LIFE SATISFACTION AND DOMAIN SATISFACTION: A SYSTEMATIC REVIEW AND META-ANALYSIS 
# (7) SUPPLEMENTAL ANALYSES 

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# SENSITIVITY ANALYSES: RANK-ORDER STABILITY (TABLE S10)
# ----------------------------------------------------------------------- 
# -----------------------------------------------------------------------


data.stab.full <- read_excel("Data - Life Satisfaction and Domain Satisfaction - STAB.xlsx", na = "NA")


# Remove outliers
data.stab <- data.stab.full[-c(790, 1024, 1038),]

# Rank-order stability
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

data.stab$Sample_ID <- data.stab$SampleorsubsampleID
data.stab$caseid <- 1:nrow(data.stab)

# GRAND-MEAN CENTERING 
data.stab$lag_centered <- scale(data.stab$timelag, scale = FALSE)
describe(data.stab$timelag)

# -----------------------------------------------------------------------
# LIFE SATISFACTION 
# -----------------------------------------------------------------------

data.stab_LS1 <- data.stab %>%
  drop_na(ri_SM1)

# WITHOUT CONTROL FOR TIME LAG
data.stab_LS <- escalc(measure = "ZCOR", ri = ri_SM1, ni = ni, data = data.stab_LS1)  
res_LS <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.stab_LS, method = "REML")
print(res_LS)

# Average correlation with 95% CI
predict(res_LS, transf=transf.ztor)

describe(data.stab_LS$ri_SM1)

# WITH CONTROL FOR TIME LAG
res_LSc <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ lag_centered, data = data.stab_LS, method = "REML")
print(res_LSc)

# Intercept 
round(FisherZInv(0.6079), 3)
# Lower bound 95% CI
round(FisherZInv(0.5655), 3)
# Upper bound 95% CI
round(FisherZInv(0.6470), 3)

# -----------------------------------------------------------------------
# LIFE SATISFACTION 
# -----------------------------------------------------------------------

data.stab_LS1 <- data.stab %>%
  drop_na(ri_SM1)

# WITHOUT CONTROL FOR TIME LAG
data.stab_LS <- escalc(measure = "ZCOR", ri = ri_SM1, ni = ni, data = data.stab_LS1)  
res_LS <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.stab_LS, method = "REML")
print(res_LS)

# Average correlation with 95% CI
# make list 'predict_DOMAIN' 
predict_LS <-  predict(res_LS, transf=transf.ztor)
predict_LS

describe(data.stab_LS$ri_SM1)

# WITH CONTROL FOR TIME LAG
res_LSc <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ lag_centered, data = data.stab_LS, method = "REML")
print(res_LSc)

# take values from the list 'predict_DOMAIN'
# Intercept 
round(FisherZInv(predict_LS$pred), 3)
# Lower bound 95% CI
round(FisherZInv(predict_LS$ci.lb), 3)
# Upper bound 95% CI
round(FisherZInv(predict_LS$ci.ub), 3)

# Obtain k and n
length(unique(data.stab_LS$Sample_ID))
data.stab_LS.sample <- subset(data.stab_LS, AuxVar == 1)
sum(data.stab_LS.sample$N)

# -----------------------------------------------------------------------
# RELATIONSHIP SATISFACTION
# -----------------------------------------------------------------------

data.stab_RS1 <- data.stab %>%
  drop_na(ri_SM2)

# WITHOUT CONTROL FOR TIME LAG
data.stab_RS <- escalc(measure = "ZCOR", ri = ri_SM2, ni = ni, data = data.stab_RS1)  
res_RS <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.stab_RS, method = "REML")
print(res_RS)

# Average correlation with 95% CI
# make list 'predict_DOMAIN' 
predict_RS <- predict(res_RS, transf=transf.ztor)
predict_RS
describe(data.stab_RS$ri_SM2)

# WITH CONTROL FOR TIME LAG
res_RSc <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ lag_centered, data = data.stab_RS, method = "REML")
print(res_RSc)

# take values from the list 'predict_DOMAIN'
# Intercept 
round(FisherZInv(predict_RS$pred), 3)
# Lower bound 95% CI
round(FisherZInv(predict_RS$ci.lb), 3)
# Upper bound 95% CI
round(FisherZInv(predict_RS$ci.ub), 3)

# Obtain k and n
length(unique(data.stab_RS$Sample_ID))
data.stab_RS.sample <- subset(data.stab_RS, AuxVar == 1)
sum(data.stab_RS.sample$N)

# -----------------------------------------------------------------------
# HEALTH SATISFACTION
# -----------------------------------------------------------------------

data.stab_HS1 <- data.stab %>%
  drop_na(ri_SM3)

# WITHOUT CONTROL FOR TIME LAG
data.stab_HS <- escalc(measure = "ZCOR", ri = ri_SM3, ni = ni, data = data.stab_HS1)  
res_HS <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.stab_HS, method = "REML")
print(res_HS)

# Average correlation with 95% CI
# make list 'predict_DOMAIN' 
predict_HS <- predict(res_HS, transf=transf.ztor)
predict_HS
describe(data.stab_HS$ri_SM3)

# WITH CONTROL FOR TIME LAG
res_3c <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ lag_centered, data = data.stab_HS, method = "REML")
print(res_3c)

# take values from the list 'predict_DOMAIN'
# Intercept 
round(FisherZInv(predict_HS$pred), 3)
# Lower bound 95% CI
round(FisherZInv(predict_HS$ci.lb), 3)
# Upper bound 95% CI
round(FisherZInv(predict_HS$ci.ub), 3)

# Obtain k and n
length(unique(data.stab_HS$Sample_ID))
data.stab_HS.sample <- subset(data.stab_HS, AuxVar == 1)
sum(data.stab_HS.sample$N)

# -----------------------------------------------------------------------
# JOB SATISFACTION
# -----------------------------------------------------------------------

data.stab_JS1 <- data.stab %>%
  drop_na(ri_SM4)

describe(data.stab_JS1$ri_SM4)
data.stab_JS1$ri_SM4
data.stab_JS1$ri_SM4 <- ifelse(data.stab_JS1$ri_SM4 >= 1.00, 0.99, data.stab_JS1$ri_SM4) 
data.stab_JS1$ri_SM4 <- ifelse(data.stab_JS1$ri_SM4 <= -1.00, -0.99, data.stab_JS1$ri_SM4) 
data.stab_JS1$ri_SM4
describe(data.stab_JS1$ri_SM4)

# WITHOUT CONTROL FOR TIME LAG
data.stab_JS <- escalc(measure = "ZCOR", ri = ri_SM4, ni = ni, data = data.stab_JS1)  
res_JS <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.stab_JS, method = "REML")
print(res_JS)

# Average correlation with 95% CI
# make list 'predict_DOMAIN' 
predict_JS <- predict(res_JS, transf=transf.ztor)
describe(data.stab_JS$ri_SM4)

# WITH CONTROL FOR TIME LAG
res_JSc <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ lag_centered, data = data.stab_JS, method = "REML")
print(res_JSc)

# take values from the list 'predict_DOMAIN'
# Intercept 
round(FisherZInv(predict_JS$pred), 3)
# Lower bound 95% CI
round(FisherZInv(predict_JS$ci.lb), 3)
# Upper bound 95% CI
round(FisherZInv(predict_JS$ci.ub), 3)

# Obtain k and n
length(unique(data.stab_JS$Sample_ID))
data.stab_JS.sample <- subset(data.stab_JS, AuxVar == 1)
sum(data.stab_JS.sample$N)

# -----------------------------------------------------------------------
# FINANCIAL SATISFACTION
# -----------------------------------------------------------------------

data.stab_FS1 <- data.stab %>%
  drop_na(ri_SM5)

# WITHOUT CONTROL FOR TIME LAG
data.stab_FS <- escalc(measure = "ZCOR", ri = ri_SM5, ni = ni, data = data.stab_FS1)  
res_FS <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.stab_FS, method = "REML")
print(res_FS)

# Average correlation with 95% CI
# make list 'predict_DOMAIN' 
predict_FS <-predict(res_FS, transf=transf.ztor)
predict_FS
describe(data.stab_FS$ri_SM5)

# WITH CONTROL FOR TIME LAG
res_FSc <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ lag_centered, data = data.stab_FS, method = "REML")
print(res_FSc)

# take values from the list 'predict_DOMAIN'
# Intercept 
round(FisherZInv(predict_FS$pred), 3)
# Lower bound 95% CI
round(FisherZInv(predict_FS$ci.lb), 3)
# Upper bound 95% CI
round(FisherZInv(predict_FS$ci.ub), 3)

# Obtain k and n
length(unique(data.stab_FS$Sample_ID))
data.stab_FS.sample <- subset(data.stab_FS, AuxVar == 1)
sum(data.stab_FS.sample$N)

# -----------------------------------------------------------------------
# SOCIAL SATISFACTION
# -----------------------------------------------------------------------

data.stab_SS1 <- data.stab %>%
  drop_na(ri_SM6)

# WITHOUT CONTROL FOR TIME LAG
data.stab_SS <- escalc(measure = "ZCOR", ri = ri_SM6, ni = ni, data = data.stab_SS1)  
res_SS <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.stab_SS, method = "REML")
print(res_SS)

# Average correlation with 95% CI
# make list 'predict_DOMAIN' 
predict_SS <- predict(res_SS, transf=transf.ztor)
predict_SS
describe(data.stab_SS$ri_SM6)

# WITH CONTROL FOR TIME LAG
res_SSc <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ lag_centered, data = data.stab_SS, method = "REML")
print(res_SSc)

# take values from the list 'predict_DOMAIN'
# Intercept 
round(FisherZInv(predict_SS$pred), 3)
# Lower bound 95% CI
round(FisherZInv(predict_SS$ci.lb), 3)
# Upper bound 95% CI
round(FisherZInv(predict_SS$ci.ub), 3)

# Obtain k and n
length(unique(data.stab_SS$Sample_ID))
data.stab_SS.sample <- subset(data.stab_SS, AuxVar == 1)
sum(data.stab_SS.sample$N)

# -----------------------------------------------------------------------
# FAMILY SATISFACTION
# -----------------------------------------------------------------------

data.stab_FaS1 <- data.stab %>%
  drop_na(ri_SM7)

# WITHOUT CONTROL FOR TIME LAG
data.stab_FaS <- escalc(measure = "ZCOR", ri = ri_SM7, ni = ni, data = data.stab_FaS1)  
res_FaS <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.stab_FaS, method = "REML")
print(res_FaS)

# Average correlation with 95% CI
# make list 'predict_DOMAIN' 
predict_FaS <- predict(res_FaS, transf=transf.ztor)
predict_FaS
describe(data.stab_FaS$ri_SM7)

# WITH CONTROL FOR TIME LAG
res_FaSc <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ lag_centered, data = data.stab_FaS, method = "REML")
print(res_FaSc)

# take values from the list 'predict_DOMAIN'
# Intercept 
round(FisherZInv(predict_FaS$pred), 3)
# Lower bound 95% CI
round(FisherZInv(predict_FaS$ci.lb), 3)
# Upper bound 95% CI
round(FisherZInv(predict_FaS$ci.ub), 3)

# Obtain k and n
length(unique(data.stab_FaS$Sample_ID))
data.stab_FaS.sample <- subset(data.stab_FaS, AuxVar == 1)
sum(data.stab_FaS.sample$N)

# -----------------------------------------------------------------------
# LEISURE SATISFACTION
# -----------------------------------------------------------------------

data.stab_LeS1 <- data.stab %>%
  drop_na(ri_SM8)

# WITHOUT CONTROL FOR TIME LAG
data.stab_LeS <- escalc(measure = "ZCOR", ri = ri_SM8, ni = ni, data = data.stab_LeS1)  
res_LeS <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.stab_LeS, method = "REML")
print(res_LeS)

# Average correlation with 95% CI
# make list 'predict_DOMAIN' 
predict_LeS <- predict(res_LeS, transf=transf.ztor)
predict_LeS
describe(data.stab_LeS$ri_SM8)

# WITH CONTROL FOR TIME LAG
res_LeSc <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ lag_centered, data = data.stab_LeS, method = "REML")
print(res_LeSc)

# take values from the list 'predict_DOMAIN'
# Intercept 
round(FisherZInv(predict_LeS$pred), 3)
# Lower bound 95% CI
round(FisherZInv(predict_LeS$ci.lb), 3)
# Upper bound 95% CI
round(FisherZInv(predict_LeS$ci.ub), 3)

# Obtain k and n
length(unique(data.stab_LeS$Sample_ID))
data.stab_LeS.sample <- subset(data.stab_LeS, AuxVar == 1)
sum(data.stab_LeS.sample$N)
