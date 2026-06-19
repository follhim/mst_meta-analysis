# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# LIFE SATISFACTION AND DOMAIN SATISFACTION: A SYSTEMATIC REVIEW AND META-ANALYSIS 
# (2) OUTLIER ANALYSES AND PUBLICATION BIAS

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

options(max.print = 10000)

# ----------------------------------------------------------------------- 
# -----------------------------------------------------------------------  
# OUTLIER ANALYSES AND PUBLICATION BIAS (FIGURES S1/S2, TABLE 6)
# ----------------------------------------------------------------------- 
# ----------------------------------------------------------------------- 

# ----------------------------------------------------------------------- 
# -----------------------------------------------------------------------  
# RANK-ORDER STABILITY 
# ----------------------------------------------------------------------- 
# ----------------------------------------------------------------------- 

data.stab <- read_excel("Data - Life Satisfaction and Domain Satisfaction - STAB.xlsx", na = "NA")

# Rank-Order Stabilities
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

# INFLUENTIAL OUTLIERS

data.stab_1 <- data.stab %>%
  drop_na(ri_SM1)

data.stab_1 <- escalc(measure = "ZCOR", ri = ri_SM1, ni = ni, data = data.stab_1)  
res.inf_1 <- rma(yi, vi, data = data.stab_1, method = "REML")
print(res.inf_1)
inf_res_inf_1 <- influence(res.inf_1)
inf_res_inf_1

# No potential outliers

# PUBLICATION BIAS

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_1 <- rma(yi, vi, data = data.stab_1, method = "REML")
funnel(res.funnel_1, steps = 4)
regtest(res.funnel_1)

# Obtain k and n
length(unique(data.stab_1$Sample_ID))

# Effect size data published versus not published 
res.pub_1 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.stab_1, method = "REML")
print(res.pub_1)
data.stab_1.sample <- subset(data.stab_1, Uniquesample == 1)
table(data.stab_1.sample$ESobtained)

# -----------------------------------------------------------------------
# RELATIONSHIP SATISFACTION 
# -----------------------------------------------------------------------

# INFLUENTIAL OUTLIERS

data.stab_2 <- data.stab %>%
  drop_na(ri_SM2)

data.stab_2 <- escalc(measure = "ZCOR", ri = ri_SM2, ni = ni, data = data.stab_2)  
res.inf_2 <- rma(yi, vi, data = data.stab_2, method = "REML")
print(res.inf_2)
inf_res_inf_2 <- influence(res.inf_2)
inf_res_inf_2

# No potential outliers

# PUBLICATION BIAS

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_2 <- rma(yi, vi, data = data.stab_2, method = "REML")
funnel(res.funnel_2, steps = 4)
regtest(res.funnel_2)

# Obtain k
length(unique(data.stab_2$Sample_ID))

# Effect size data published versus not published 
res.pub_2 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.stab_2, method = "REML")
print(res.pub_2)
data.stab_2.sample <- subset(data.stab_2, Uniquesample == 1)
table(data.stab_2.sample$ESobtained)

# -----------------------------------------------------------------------
# HEALTH SATISFACTION 
# -----------------------------------------------------------------------

# INFLUENTIAL OUTLIERS

data.stab_3 <- data.stab %>%
  drop_na(ri_SM3)

data.stab_3 <- escalc(measure = "ZCOR", ri = ri_SM3, ni = ni, data = data.stab_3)  
res.inf_3 <- rma(yi, vi, data = data.stab_3, method = "REML")
print(res.inf_3)
inf_res_inf_3 <- influence(res.inf_3)
inf_res_inf_3

# No potential outliers

# PUBLICATION BIAS

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_3 <- rma(yi, vi, data = data.stab_3, method = "REML")
funnel(res.funnel_3, steps = 4)
regtest(res.funnel_3)

# Obtain k
length(unique(data.stab_3$Sample_ID))

# Effect size data published versus not published 
res.pub_3 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.stab_3, method = "REML")
print(res.pub_3)
data.stab_3.sample <- subset(data.stab_3, Uniquesample == 1)
table(data.stab_3.sample$ESobtained)

# -----------------------------------------------------------------------
# JOB SATISFACTION 
# -----------------------------------------------------------------------

# INFLUENTIAL OUTLIERS

data.stab_4 <- data.stab %>%
  drop_na(ri_SM4)

data.stab_4$ri_SM4 <- ifelse(data.stab_4$ri_SM4 >= 1.00, 0.99, data.stab_4$ri_SM4) 
data.stab_4$ri_SM4 <- ifelse(data.stab_4$ri_SM4 <= -1.00, -0.99, data.stab_4$ri_SM4) 

data.stab_4 <- escalc(measure = "ZCOR", ri = ri_SM4, ni = ni, data = data.stab_4)  
res.inf_4 <- rma(yi, vi, data = data.stab_4, method = "REML")
print(res.inf_4)
inf_res_inf_4 <- influence(res.inf_4)
inf_res_inf_4

# Potential outliers 
# row 112 (Article ID 1000000010, Subsample ID 100000001016) in data.stab_4
# corresponding to row 790 in data.stab

# PUBLICATION BIAS 

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_4 <- rma(yi, vi, data = data.stab_4, method = "REML")
funnel(res.funnel_4, steps = 4)
regtest(res.funnel_4)

# Obtain k 
length(unique(data.stab_4$Sample_ID)) #one article 

# Effect size data published versus not published 
res.pub_4 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.stab_4, method = "REML")
print(res.pub_4)
data.stab_4.sample <- subset(data.stab_4, Uniquesample == 1)
table(data.stab_4.sample$ESobtained)

# -----------------------------------------------------------------------
# FINANCIAL SATISFACTION 
# -----------------------------------------------------------------------

# INFLUENTIAL OUTLIERS

data.stab_5 <- data.stab %>%
  drop_na(ri_SM5)

data.stab_5 <- escalc(measure = "ZCOR", ri = ri_SM5, ni = ni, data = data.stab_5)  
res.inf_5 <- rma(yi, vi, data = data.stab_5, method = "REML")
print(res.inf_5)
inf_res_inf_5 <- influence(res.inf_5)
inf_res_inf_5

# No potential outliers

# PUBLICATION BIAS

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_5 <- rma(yi, vi, data = data.stab_5, method = "REML")
funnel(res.funnel_5, steps = 4)
regtest(res.funnel_5)

# Obtain k
length(unique(data.stab_5$Sample_ID))

# Effect size data published versus not published 
res.pub_5 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.stab_5, method = "REML")
print(res.pub_5)
data.stab_5.sample <- subset(data.stab_5, Uniquesample == 1)
table(data.stab_5.sample$ESobtained)

# -----------------------------------------------------------------------
# SOCIAL SATISFACTION 
# -----------------------------------------------------------------------

# INFLUENTIAL OUTLIERS

data.stab_6 <- data.stab %>%
  drop_na(ri_SM6)

data.stab_6 <- escalc(measure = "ZCOR", ri = ri_SM6, ni = ni, data = data.stab_6)  
res.inf_6 <- rma(yi, vi, data = data.stab_6, method = "REML")
print(res.inf_6)
inf_res_inf_6 <- influence(res.inf_6)
inf_res_inf_6

# No potential outliers

# PUBLICATION BIAS 

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_6 <- rma(yi, vi, data = data.stab_6, method = "REML")
funnel(res.funnel_6, steps = 4)
regtest(res.funnel_6)

# Obtain k
length(unique(data.stab_6$Sample_ID))

# Effect size data published versus not published 
res.pub_6 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.stab_6, method = "REML")
print(res.pub_6)
data.stab_6.sample <- subset(data.stab_6, Uniquesample == 1)
table(data.stab_6.sample$ESobtained)

# -----------------------------------------------------------------------
# FAMILY SATISFACTION 
# -----------------------------------------------------------------------

# INFLUENTIAL OUTLIERS

data.stab_7 <- data.stab %>%
  drop_na(ri_SM7)

data.stab_7 <- escalc(measure = "ZCOR", ri = ri_SM7, ni = ni, data = data.stab_7)  
res.inf_7 <- rma(yi, vi, data = data.stab_7, method = "REML")
print(res.inf_7)
inf_res_inf_7 <- influence(res.inf_7)
inf_res_inf_7

# Potential outliers
# row 25 (Article ID 1000000019, Subsample ID 10000000191) in data.stab_7
# corresponding to row 1024 in data.stab

# PUBLICATION BIAS

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_7 <- rma(yi, vi, data = data.stab_7, method = "REML")
funnel(res.funnel_7, steps = 4)
regtest(res.funnel_7)

# Obtain k 
length(unique(data.stab_7$Sample_ID))

# Effect size data published versus not published 
res.pub_7 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.stab_7, method = "REML")
print(res.pub_7)
data.stab_7.sample <- subset(data.stab_7, Uniquesample == 1)
table(data.stab_7.sample$ESobtained)

# -----------------------------------------------------------------------
# LEISURE SATISFACTION 
# -----------------------------------------------------------------------

# INFLUENTIAL OUTLIERS

data.stab_8 <- data.stab %>%
  drop_na(ri_SM8)

data.stab_8 <- escalc(measure = "ZCOR", ri = ri_SM8, ni = ni, data = data.stab_8)  
res.inf_8 <- rma(yi, vi, data = data.stab_8, method = "REML")
print(res.inf_8)
inf_res_inf_8 <- influence(res.inf_8)
inf_res_inf_8

# Potential outliers
# row 28 (Article ID 1000000022, Subsample ID 10000000221) in data.stab_8
# corresponding to row 1038 in data.stab

# PUBLICATION BIAS

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_8 <- rma(yi, vi, data = data.stab_8, method = "REML")
funnel(res.funnel_8, steps = 4)
regtest(res.funnel_8)

# Obtain k 
length(unique(data.stab_8$Sample_ID))

# Effect size data published versus not published 
res.pub_8 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.stab_8, method = "REML")
print(res.pub_8)
data.stab_8.sample <- subset(data.stab_8, Uniquesample == 1)
table(data.stab_8.sample$ESobtained)

# ----------------------------------------------------------------------- 
# -----------------------------------------------------------------------  
# CONCURRENT ASSOCIATIONS 
# ----------------------------------------------------------------------- 
# ----------------------------------------------------------------------- 

data.con <- read_excel("Data - Life Satisfaction and Domain Satisfaction - CONC.xlsx", na = "NA")

# Concurrent associations 
data.con$r_concurrent <- as.numeric(data.con$`r_concurrent`) 
data.con$ni <- data.con$N
data.con$ri <- data.con$r_concurrent

data.con$Sample_ID <- data.con$SampleorsubsampleID
data.con$caseid <- 1:nrow(data.con)

# ----------------------------------------------------------------------- 
# RELATIONSHIP SATISFACTION
# ----------------------------------------------------------------------- 

# INFLUENTIAL OUTLIERS

data.con_2 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 2)
data.con_2 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_2)  
res.inf_2 <- rma(yi, vi, data = data.con_2, method = "REML")
print(res.inf_2)
inf_res_inf_2 <- influence(res.inf_2)
inf_res_inf_2

# Potential outliers
# row 1 (Article ID 3219, Subsample ID 32191) in data.con_2
# corresponding to row 31 in data.con

# PUBLICATION BIAS 

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_2 <- rma(yi, vi, data = data.con_2, method = "REML")
funnel(res.funnel_2, steps = 4)
regtest(res.funnel_2)

# Obtain k 
length(unique(data.con_2$Sample_ID))

# Effect size data published versus not published 
res.pub_2 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.con_2, method = "REML")
print(res.pub_2)
data.con_2.sample <- subset(data.con_2, AuxVar == 1)
table(data.con_2.sample$ESobtained)

# ----------------------------------------------------------------------- 
# HEALTH SATISFACTION
# ----------------------------------------------------------------------- 

# INFLUENTIAL OUTLIERS

data.con_3 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 3)
data.con_3 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_3)  
res.inf_3 <- rma(yi, vi, data = data.con_3, method = "REML")
print(res.inf_3)
inf_res_inf_3 <- influence(res.inf_3)
inf_res_inf_3

# No potential outliers

# PUBLICATION BIAS 

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_3 <- rma(yi, vi, data = data.con_3, method = "REML")
funnel(res.funnel_3, steps = 4)
regtest(res.funnel_3)

# Obtain k 
length(unique(data.con_3$Sample_ID))

# Effect size data published versus not published 
res.pub_3 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.con_3, method = "REML")
print(res.pub_3)
data.con_3.sample <- subset(data.con_3, AuxVar == 1)
table(data.con_3.sample$ESobtained)

# ----------------------------------------------------------------------- 
# JOB SATISFACTION
# ----------------------------------------------------------------------- 

# INFLUENTIAL OUTLIERS

data.con_4 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 4)
data.con_4$ri <- ifelse(data.con_4$ri >= 1.00, 0.99, data.con_4$ri) 
data.con_4 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_4)  
res.inf_4 <- rma(yi, vi, data = data.con_4, method = "REML")
print(res.inf_4)
inf_res_inf_4 <- influence(res.inf_4)
inf_res_inf_4

# No potential outliers

# PUBLICATION BIAS 

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_4 <- rma(yi, vi, data = data.con_4, method = "REML")
funnel(res.funnel_4, steps = 4)
regtest(res.funnel_4)

# Obtain k 
length(unique(data.con_4$Sample_ID))

# Effect size data published versus not published 
res.pub_4 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.con_4, method = "REML")
print(res.pub_4)
data.con_4.sample <- subset(data.con_4, AuxVar == 1)
table(data.con_4.sample$ESobtained)

# ----------------------------------------------------------------------- 
# FINANCIAL SATISFACTION
# ----------------------------------------------------------------------- 

# INFLUENTIAL OUTLIERS

data.con_5 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 5)
data.con_5 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_5)  
res.inf_5 <- rma(yi, vi, data = data.con_5, method = "REML")
print(res.inf_5)
inf_res_inf_5 <- influence(res.inf_5)
inf_res_inf_5

# Potential outliers
# row 13 (Article ID 400005, Subsample ID 4000051) in data.con_5
# corresponding to row 436 in data.con

# PUBLICATION BIAS 

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_5 <- rma(yi, vi, data = data.con_5, method = "REML")
funnel(res.funnel_5, steps = 4)
regtest(res.funnel_5)

# Obtain k 
length(unique(data.con_5$Sample_ID))

# Effect size data published versus not published 
res.pub_5 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.con_5, method = "REML")
print(res.pub_5)
data.con_5.sample <- subset(data.con_5, AuxVar == 1)
table(data.con_5.sample$ESobtained)

# ----------------------------------------------------------------------- 
# SOCIAL SATISFACTION
# ----------------------------------------------------------------------- 

# INFLUENTIAL OUTLIERS

data.con_6 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 6)
data.con_6 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_6)  
res.inf_6 <- rma(yi, vi, data = data.con_6, method = "REML")
print(res.inf_6)
inf_res_inf_6 <- influence(res.inf_6)
inf_res_inf_6

# No potential outliers

# PUBLICATION BIAS 

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_6 <- rma(yi, vi, data = data.con_6, method = "REML")
funnel(res.funnel_6, steps = 4)
regtest(res.funnel_6)

# Obtain k 
length(unique(data.con_6$Sample_ID))

# Effect size data published versus not published 
res.pub_6 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.con_6, method = "REML")
print(res.pub_6)
data.con_6.sample <- subset(data.con_6, AuxVar == 1)
table(data.con_6.sample$ESobtained)

# ----------------------------------------------------------------------- 
# FAMILY SATISFACTION
# ----------------------------------------------------------------------- 

# INFLUENTIAL OUTLIERS

data.con_7 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 7)
data.con_7 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_7)  
res.inf_7 <- rma(yi, vi, data = data.con_7, method = "REML")
print(res.inf_7)
inf_res_inf_7 <- influence(res.inf_7)
inf_res_inf_7

# No potential outliers

# PUBLICATION BIAS 

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_7 <- rma(yi, vi, data = data.con_7, method = "REML")
funnel(res.funnel_7, steps = 4)
regtest(res.funnel_7)

# Obtain k 
length(unique(data.con_7$Sample_ID))

# Effect size data published versus not published 
res.pub_7 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.con_7, method = "REML")
print(res.pub_7)
data.con_7.sample <- subset(data.con_7, AuxVar == 1)
table(data.con_7.sample$ESobtained)

# ----------------------------------------------------------------------- 
# LEISURE SATISFACTION
# ----------------------------------------------------------------------- 

# INFLUENTIAL OUTLIERS

data.con_8 <- subset(data.con, `SatisfactionMeasureSM1` == 1 & `SatisfactionMeasureSM2` == 8)
data.con_8 <- escalc(measure = "ZCOR", ri = ri, ni = ni, data = data.con_8)  
res.inf_8 <- rma(yi, vi, data = data.con_8, method = "REML")
print(res.inf_8)
inf_res_inf_8 <- influence(res.inf_8)
inf_res_inf_8

# No potential outliers

# PUBLICATION BIAS 

# Funnel plot and Egger's regression test (8 X 8)
res.funnel_8 <- rma(yi, vi, data = data.con_8, method = "REML")
funnel(res.funnel_8, steps = 4)
regtest(res.funnel_8)

# Obtain k 
length(unique(data.con_8$Sample_ID))

# Effect size data published versus not published 
res.pub_8 <- rma.mv(yi, vi, random = ~ 1 | Sample_ID/caseid, mods =~ ESobtained, data = data.con_8, method = "REML")
print(res.pub_8)
data.con_8.sample <- subset(data.con_8, AuxVar == 1)
table(data.con_8.sample$ESobtained)
