# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# LIFE SATISFACTION AND DOMAIN SATISFACTION: A SYSTEMATIC REVIEW AND META-ANALYSIS 
# (4) CONCURRENT ASSOCIATIONS

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# CONCURRENT ASSOCIATIONS (TABLE 3)
# -----------------------------------------------------------------------

data.con <- read_excel("Data - Life Satisfaction and Domain Satisfaction - CONC.xlsx", na = "NA")

# Concurrent associations 
data.con$r_concurrent <- as.numeric(data.con$`r_concurrent`) 
data.con$ni <- data.con$N
data.con$ri <- data.con$r_concurrent

data.con$Sample_ID <- data.con$SampleorsubsampleID
data.con$caseid <- 1:nrow(data.con)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND RELATIONSHIP SATISFACTION
# -----------------------------------------------------------------------

data.con_2 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 2)
data.con_2 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_2)  
res.con_2 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.con_2, method = "REML")
print(res.con_2)

# Average correlation with 95% CI
predict(res.con_2, transf=transf.ztor)
describe(data.con_2$ri)

# Obtain k and N
length(unique(data.con_2$Sample_ID))
data.con_2.sample <- subset(data.con_2, AuxVar == 1)
sum(data.con_2.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND HEALTH SATISFACTION
# -----------------------------------------------------------------------

data.con_3 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 3)
data.con_3 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_3)  
res.con_3 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.con_3, method = "REML")
print(res.con_3)

# Average correlation with 95% CI
predict(res.con_3, transf=transf.ztor)
describe(data.con_3$ri)

# Obtain k and N
length(unique(data.con_3$Sample_ID))
data.con_3.sample <- subset(data.con_3, AuxVar == 1)
sum(data.con_3.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND JOB SATISFACTION
# -----------------------------------------------------------------------

data.con_4 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 4)
data.con_4$ri <- ifelse(data.con_4$ri >= 1.00, 0.99, data.con_4$ri) 
data.con_4 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_4)  
res.con_4 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.con_4, method = "REML")
print(res.con_4)

# Average correlation with 95% CI
predict(res.con_4, transf=transf.ztor)
describe(data.con_4$ri)

# Obtain k and N
length(unique(data.con_4$Sample_ID))
data.con_4.sample <- subset(data.con_4, AuxVar == 1)
sum(data.con_4.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND FINANCIAL SATISFACTION
# -----------------------------------------------------------------------

data.con_5 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 5)
data.con_5 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_5)  
res.con_5 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.con_5, method = "REML")
print(res.con_5)

# Average correlation with 95% CI
predict(res.con_5, transf=transf.ztor)
describe(data.con_5$ri)

# Obtain k and N
length(unique(data.con_5$Sample_ID))
data.con_5.sample <- subset(data.con_5, AuxVar == 1)
sum(data.con_5.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND SOCIAL SATISFACTION
# -----------------------------------------------------------------------

data.con_6 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 6)
data.con_6 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_6)  
res.con_6 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.con_6, method = "REML")
print(res.con_6)

# Average correlation with 95% CI
predict(res.con_6, transf=transf.ztor)
describe(data.con_6$ri)

# Obtain k and N
length(unique(data.con_6$Sample_ID))
data.con_6.sample <- subset(data.con_6, AuxVar == 1)
sum(data.con_6.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND FAMILY SATISFACTION
# -----------------------------------------------------------------------

data.con_7 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 7)
data.con_7 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_7)  
res.con_7 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.con_7, method = "REML")
print(res.con_7)

# Average correlation with 95% CI
predict(res.con_7, transf=transf.ztor)
describe(data.con_7$ri)

# Obtain k and N
length(unique(data.con_7$Sample_ID))
data.con_7.sample <- subset(data.con_7, AuxVar == 1)
sum(data.con_7.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND LEISURE SATISFACTION
# -----------------------------------------------------------------------

data.con_8 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 8)
data.con_8 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_8)  
res.con_8 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, data = data.con_8, method = "REML")
print(res.con_8)

# Average correlation with 95% CI
predict(res.con_8, transf=transf.ztor)
describe(data.con_8$ri)

# Obtain k and N
length(unique(data.con_8$Sample_ID))
data.con_8.sample <- subset(data.con_8, AuxVar == 1)
sum(data.con_8.sample$N)
