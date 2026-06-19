# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# LIFE SATISFACTION AND DOMAIN SATISFACTION: A SYSTEMATIC REVIEW AND META-ANALYSIS 
# (7) SUPPLEMENTAL ANALYSES 

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# ----------------------------------------------------------------------- 
# CROSS-LAGGED PANEL MODELS DOMAIN SATISFACTIONS (TABLE S3)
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

# Lag
dat$lag <- as.numeric(dat$`Time lag`)

# Concurrent associations
dat$rx1y1 <- as.numeric(dat$`rx1y1`) 
dat$rx2y2 <- as.numeric(dat$`rx2y2`) 

# Stabilities
dat$rx1x2 <- as.numeric(dat$`rx1x2`) 
dat$ry1y2 <- as.numeric(dat$`ry1y2`) 

# Cross-lagged
dat$rx1y2 <- as.numeric(dat$`rx1y2`) 
dat$rx2y1 <- as.numeric(dat$`rx2y1`) 

# PREPARATION FOR EFFECT SIZE ANALYSES

# Effect size: x1 predicting y2, controlling for y1
dat$es.x1_y2.y1 <- (dat$rx1y2 - dat$ry1y2*dat$rx1y1)/(1-(dat$rx1y1)^2)

# Effect size: y1 predicting x2, controlling for x1
dat$es.y1_x2.x1 <- (dat$rx2y1 - dat$rx1x2*dat$rx1y1)/(1-(dat$rx1y1)^2)

# Effect size: x1 predicting x2, controlling for y1
dat$es.x1_x2.y1 <- (dat$rx1x2 - dat$rx2y1*dat$rx1y1)/(1-(dat$rx1y1)^2)

# Effect size: y1 predicting y2, controlling for x1
dat$es.y1_y2.x1 <- (dat$ry1y2 - dat$rx1y2*dat$rx1y1)/(1-(dat$rx1y1)^2)

# -----------------------------------------------------------------------
# ASSOCIATIONS WITH RELATIONSHIP SATISFACTION 
# -----------------------------------------------------------------------

# HEALTH SATISFACTION

dat_1_DS_RS1 <- subset(dat, SM1 == 2 & SM2 == 3)

# EFFECT OF DS1 ON DS2 
dat1_DS_RS1 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_RS1)
res1a_DS_RS1 <- rma.mv(yi, vi, data = dat1_DS_RS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_RS1
predict(res1a_DS_RS1, digits=3, transf=transf.ztor)
confint(res1a_DS_RS1)

# EFFECT OF DS2 ON DS1 
dat2_DS_RS1 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_RS1)
res2a_DS_RS1 <- rma.mv(yi, vi, data = dat2_DS_RS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_RS1
predict(res2a_DS_RS1, digits=3, transf=transf.ztor)
confint(res2a_DS_RS1)

# STABILITY EFFECTS OF DS1
dat_1_DS_RS1$es.x1_x2.y1_A <- ifelse(dat_1_DS_RS1$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_RS1$es.x1_x2.y1) 
dat3_DS_RS1 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_RS1)
res3a_DS_RS1 <- rma.mv(yi, vi, data = dat3_DS_RS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_RS1
predict(res3a_DS_RS1, digits=3, transf=transf.ztor)
confint(res3a_DS_RS1)

# STABILITY EFFECTS OF DS2
dat4_DS_RS1 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_RS1)
res4a_DS_RS1 <- rma.mv(yi, vi, data = dat4_DS_RS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_RS1
predict(res4a_DS_RS1, digits=3, transf=transf.ztor)
confint(res4a_DS_RS1)

# TIME ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_RS1 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_RS1)
res5a_DS_RS1 <- rma.mv(yi, vi, data = dat5_DS_RS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_RS1
predict(res5a_DS_RS1, digits=3, transf=transf.ztor)
confint(res5a_DS_RS1)

# SUMMARY
predict(res1a_DS_RS1, digits=3, transf=transf.ztor)
predict(res2a_DS_RS1, digits=3, transf=transf.ztor)
predict(res3a_DS_RS1, digits=3, transf=transf.ztor)
predict(res4a_DS_RS1, digits=3, transf=transf.ztor)
predict(res5a_DS_RS1, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_RS1$Sample_ID))
dat_1_DS_RS1.sample <- subset(dat_1_DS_RS1, AuxVar == 1)
sum(dat_1_DS_RS1.sample$N)

# JOB SATISFACTION

dat_1_DS_RS2 <- subset(dat, SM1 == 2 & SM2 == 4)

# EFFECT OF DS1 ON DS2 
dat1_DS_RS2 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_RS2)
res1a_DS_RS2 <- rma.mv(yi, vi, data = dat1_DS_RS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_RS2
predict(res1a_DS_RS2, digits=3, transf=transf.ztor)
confint(res1a_DS_RS2)

# EFFECT OF DS2 ON DS1 
dat2_DS_RS2 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_RS2)
res2a_DS_RS2 <- rma.mv(yi, vi, data = dat2_DS_RS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_RS2
predict(res2a_DS_RS2, digits=3, transf=transf.ztor)
confint(res2a_DS_RS2)

# STABILITY EFFECTS OF DS1
dat_1_DS_RS2$es.x1_x2.y1_A <- ifelse(dat_1_DS_RS2$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_RS2$es.x1_x2.y1) 
dat3_DS_RS2 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_RS2)
res3a_DS_RS2 <- rma.mv(yi, vi, data = dat3_DS_RS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_RS2
predict(res3a_DS_RS2, digits=3, transf=transf.ztor)
confint(res3a_DS_RS2)

# STABILITY EFFECTS OF DS2
dat4_DS_RS2 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_RS2)
res4a_DS_RS2 <- rma.mv(yi, vi, data = dat4_DS_RS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_RS2
predict(res4a_DS_RS2, digits=3, transf=transf.ztor)
confint(res4a_DS_RS2)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_RS2 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_RS2)
res5a_DS_RS2 <- rma.mv(yi, vi, data = dat5_DS_RS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_RS2
predict(res5a_DS_RS2, digits=3, transf=transf.ztor)
confint(res5a_DS_RS2)

# SUMMARY
predict(res1a_DS_RS2, digits=3, transf=transf.ztor)
predict(res2a_DS_RS2, digits=3, transf=transf.ztor)
predict(res3a_DS_RS2, digits=3, transf=transf.ztor)
predict(res4a_DS_RS2, digits=3, transf=transf.ztor)
predict(res5a_DS_RS2, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_RS2$Sample_ID))
dat_1_DS_RS2.sample <- subset(dat_1_DS_RS2, AuxVar == 1)
sum(dat_1_DS_RS2.sample$N)

# FINANCIAL SATISFACTION

dat_1_DS_RS3 <- subset(dat, SM1 == 2 & SM2 == 5)

# EFFECT OF DS1 ON DS2 
dat1_DS_RS3 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_RS3)
res1a_DS_RS3 <- rma.mv(yi, vi, data = dat1_DS_RS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_RS3
predict(res1a_DS_RS3, digits=3, transf=transf.ztor)
confint(res1a_DS_RS3)

# EFFECT OF DS2 ON DS1 
dat2_DS_RS3 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_RS3)
res2a_DS_RS3 <- rma.mv(yi, vi, data = dat2_DS_RS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_RS3
predict(res2a_DS_RS3, digits=3, transf=transf.ztor)
confint(res2a_DS_RS3)

# STABILITY EFFECTS OF DS1
dat_1_DS_RS3$es.x1_x2.y1_A <- ifelse(dat_1_DS_RS3$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_RS3$es.x1_x2.y1) 
dat3_DS_RS3 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_RS3)
res3a_DS_RS3 <- rma.mv(yi, vi, data = dat3_DS_RS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_RS3
predict(res3a_DS_RS3, digits=3, transf=transf.ztor)
confint(res3a_DS_RS3)

# STABILITY EFFECTS OF DS2
dat4_DS_RS3 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_RS3)
res4a_DS_RS3 <- rma.mv(yi, vi, data = dat4_DS_RS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_RS3
predict(res4a_DS_RS3, digits=3, transf=transf.ztor)
confint(res4a_DS_RS3)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_RS3 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_RS3)
res5a_DS_RS3 <- rma.mv(yi, vi, data = dat5_DS_RS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_RS3
predict(res5a_DS_RS3, digits=3, transf=transf.ztor)
confint(res5a_DS_RS3)

# SUMMARY
predict(res1a_DS_RS3, digits=3, transf=transf.ztor)
predict(res2a_DS_RS3, digits=3, transf=transf.ztor)
predict(res3a_DS_RS3, digits=3, transf=transf.ztor)
predict(res4a_DS_RS3, digits=3, transf=transf.ztor)
predict(res5a_DS_RS3, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_RS3$Sample_ID))
dat_1_DS_RS3.sample <- subset(dat_1_DS_RS3, AuxVar == 1)
sum(dat_1_DS_RS3.sample$N)

# SOCIAL SATISFACTION

dat_1_DS_RS4 <- subset(dat, SM1 == 2 & SM2 == 6)

# EFFECT OF DS1 ON DS2 
dat1_DS_RS4 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_RS4)
res1a_DS_RS4 <- rma.mv(yi, vi, data = dat1_DS_RS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_RS4
predict(res1a_DS_RS4, digits=3, transf=transf.ztor)
confint(res1a_DS_RS4)

# EFFECT OF DS2 ON DS1 
dat2_DS_RS4 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_RS4)
res2a_DS_RS4 <- rma.mv(yi, vi, data = dat2_DS_RS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_RS4
predict(res2a_DS_RS4, digits=3, transf=transf.ztor)
confint(res2a_DS_RS4)

# STABILITY EFFECTS OF DS1
dat_1_DS_RS4$es.x1_x2.y1_A <- ifelse(dat_1_DS_RS4$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_RS4$es.x1_x2.y1) 
dat3_DS_RS4 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_RS4)
res3a_DS_RS4 <- rma.mv(yi, vi, data = dat3_DS_RS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_RS4
predict(res3a_DS_RS4, digits=3, transf=transf.ztor)
confint(res3a_DS_RS4)

# STABILITY EFFECTS OF DS2
dat4_DS_RS4 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_RS4)
res4a_DS_RS4 <- rma.mv(yi, vi, data = dat4_DS_RS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_RS4
predict(res4a_DS_RS4, digits=3, transf=transf.ztor)
confint(res4a_DS_RS4)

# TIME ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_RS4 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_RS4)
res5a_DS_RS4 <- rma.mv(yi, vi, data = dat5_DS_RS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_RS4
predict(res5a_DS_RS4, digits=3, transf=transf.ztor)
confint(res5a_DS_RS4)

# SUMMARY
predict(res1a_DS_RS4, digits=3, transf=transf.ztor)
predict(res2a_DS_RS4, digits=3, transf=transf.ztor)
predict(res3a_DS_RS4, digits=3, transf=transf.ztor)
predict(res4a_DS_RS4, digits=3, transf=transf.ztor)
predict(res5a_DS_RS4, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_RS4$Sample_ID))
dat_1_DS_RS4.sample <- subset(dat_1_DS_RS4, AuxVar == 1)
sum(dat_1_DS_RS4.sample$N)

# FAMILY SATISFACTION

dat_1_DS_RS5 <- subset(dat, SM1 == 2 & SM2 == 7)

# EFFECT OF DS1 ON DS2 
dat1_DS_RS5 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_RS5)
res1a_DS_RS5 <- rma.mv(yi, vi, data = dat1_DS_RS5, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_RS5
predict(res1a_DS_RS5, digits=3, transf=transf.ztor)
confint(res1a_DS_RS5)

# EFFECT OF DS2 ON DS1 
dat2_DS_RS5 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_RS5)
res2a_DS_RS5 <- rma.mv(yi, vi, data = dat2_DS_RS5, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_RS5
predict(res2a_DS_RS5, digits=3, transf=transf.ztor)
confint(res2a_DS_RS5)

# STABILITY EFFECTS OF DS1
dat_1_DS_RS5$es.x1_x2.y1_A <- ifelse(dat_1_DS_RS5$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_RS5$es.x1_x2.y1) 
dat3_DS_RS5 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_RS5)
res3a_DS_RS5 <- rma.mv(yi, vi, data = dat3_DS_RS5, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_RS5
predict(res3a_DS_RS5, digits=3, transf=transf.ztor)
confint(res3a_DS_RS5)

# STABILITY EFFECTS OF DS2
dat4_DS_RS5 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_RS5)
res4a_DS_RS5 <- rma.mv(yi, vi, data = dat4_DS_RS5, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_RS5
predict(res4a_DS_RS5, digits=3, transf=transf.ztor)
confint(res4a_DS_RS5)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_RS5 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_RS5)
res5a_DS_RS5 <- rma.mv(yi, vi, data = dat5_DS_RS5, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_RS5
predict(res5a_DS_RS5, digits=3, transf=transf.ztor)
confint(res5a_DS_RS5)

# SUMMARY
predict(res1a_DS_RS5, digits=3, transf=transf.ztor)
predict(res2a_DS_RS5, digits=3, transf=transf.ztor)
predict(res3a_DS_RS5, digits=3, transf=transf.ztor)
predict(res4a_DS_RS5, digits=3, transf=transf.ztor)
predict(res5a_DS_RS5, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_RS5$Sample_ID))
dat_1_DS_RS5.sample <- subset(dat_1_DS_RS5, AuxVar == 1)
sum(dat_1_DS_RS5.sample$N)

# LEISURE SATISFACTION

dat_1_DS_RS6 <- subset(dat, SM1 == 2 & SM2 == 8)

# EFFECT OF DS1 ON DS2 
dat1_DS_RS6 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_RS6)
res1a_DS_RS6 <- rma.mv(yi, vi, data = dat1_DS_RS6, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_RS6
predict(res1a_DS_RS6, digits=3, transf=transf.ztor)
confint(res1a_DS_RS6)

# EFFECT OF DS2 ON DS1 
dat2_DS_RS6 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_RS6)
res2a_DS_RS6 <- rma.mv(yi, vi, data = dat2_DS_RS6, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_RS6
predict(res2a_DS_RS6, digits=3, transf=transf.ztor)
confint(res2a_DS_RS6)

# STABILITY EFFECTS OF DS1
dat_1_DS_RS6$es.x1_x2.y1_A <- ifelse(dat_1_DS_RS6$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_RS6$es.x1_x2.y1) 
dat3_DS_RS6 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_RS6)
res3a_DS_RS6 <- rma.mv(yi, vi, data = dat3_DS_RS6, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_RS6
predict(res3a_DS_RS6, digits=3, transf=transf.ztor)
confint(res3a_DS_RS6)

# STABILITY EFFECTS OF DS2
dat4_DS_RS6 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_RS6)
res4a_DS_RS6 <- rma.mv(yi, vi, data = dat4_DS_RS6, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_RS6
predict(res4a_DS_RS6, digits=3, transf=transf.ztor)
confint(res4a_DS_RS6)

# TIME ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_RS6 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_RS6)
res5a_DS_RS6 <- rma.mv(yi, vi, data = dat5_DS_RS6, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_RS6
predict(res5a_DS_RS6, digits=3, transf=transf.ztor)
confint(res5a_DS_RS6)

# SUMMARY
predict(res1a_DS_RS6, digits=3, transf=transf.ztor)
predict(res2a_DS_RS6, digits=3, transf=transf.ztor)
predict(res3a_DS_RS6, digits=3, transf=transf.ztor)
predict(res4a_DS_RS6, digits=3, transf=transf.ztor)
predict(res5a_DS_RS6, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_RS6$Sample_ID))
dat_1_DS_RS6.sample <- subset(dat_1_DS_RS6, AuxVar == 1)
sum(dat_1_DS_RS6.sample$N)

# -----------------------------------------------------------------------
# ASSOCIATIONS WITH HEALTH SATISFACTION 
# -----------------------------------------------------------------------

# JOB SATISFACTION

dat_1_DS_HS1 <- subset(dat, SM1 == 3 & SM2 == 4)

# EFFECT OF DS1 ON DS2 
dat1_DS_HS1 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_HS1)
res1a_DS_HS1 <- rma.mv(yi, vi, data = dat1_DS_HS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_HS1
predict(res1a_DS_HS1, digits=3, transf=transf.ztor)
confint(res1a_DS_HS1)

# EFFECT OF DS2 ON DS1 
dat2_DS_HS1 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_HS1)
res2a_DS_HS1 <- rma.mv(yi, vi, data = dat2_DS_HS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_HS1
predict(res2a_DS_HS1, digits=3, transf=transf.ztor)
confint(res2a_DS_HS1)

# STABILITY EFFECTS OF DS1
dat_1_DS_HS1$es.x1_x2.y1_A <- ifelse(dat_1_DS_HS1$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_HS1$es.x1_x2.y1) 
dat3_DS_HS1 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_HS1)
res3a_DS_HS1 <- rma.mv(yi, vi, data = dat3_DS_HS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_HS1
predict(res3a_DS_HS1, digits=3, transf=transf.ztor)
confint(res3a_DS_HS1)

# STABILITY EFFECTS OF DS2
dat4_DS_HS1 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_HS1)
res4a_DS_HS1 <- rma.mv(yi, vi, data = dat4_DS_HS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_HS1
predict(res4a_DS_HS1, digits=3, transf=transf.ztor)
confint(res4a_DS_HS1)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_HS1 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_HS1)
res5a_DS_HS1 <- rma.mv(yi, vi, data = dat5_DS_HS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_HS1
predict(res5a_DS_HS1, digits=3, transf=transf.ztor)
confint(res5a_DS_HS1)

# SUMMARY
predict(res1a_DS_HS1, digits=3, transf=transf.ztor)
predict(res2a_DS_HS1, digits=3, transf=transf.ztor)
predict(res3a_DS_HS1, digits=3, transf=transf.ztor)
predict(res4a_DS_HS1, digits=3, transf=transf.ztor)
predict(res5a_DS_HS1, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_HS1$Sample_ID))
dat_1_DS_HS1.sample <- subset(dat_1_DS_HS1, AuxVar == 1)
sum(dat_1_DS_HS1.sample$N)

# FINANCIAL SATISFACTION

dat_1_DS_HS2 <- subset(dat, SM1 == 3 & SM2 == 5)

# EFFECT OF DS1 ON DS2 
dat1_DS_HS2 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_HS2)
res1a_DS_HS2 <- rma.mv(yi, vi, data = dat1_DS_HS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_HS2
predict(res1a_DS_HS2, digits=3, transf=transf.ztor)
confint(res1a_DS_HS2)

# EFFECT OF DS2 ON DS1 
dat2_DS_HS2 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_HS2)
res2a_DS_HS2 <- rma.mv(yi, vi, data = dat2_DS_HS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_HS2
predict(res2a_DS_HS2, digits=3, transf=transf.ztor)
confint(res2a_DS_HS2)

# STABILITY EFFECTS OF DS1
dat_1_DS_HS2$es.x1_x2.y1_A <- ifelse(dat_1_DS_HS2$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_HS2$es.x1_x2.y1) 
dat3_DS_HS2 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_HS2)
res3a_DS_HS2 <- rma.mv(yi, vi, data = dat3_DS_HS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_HS2
predict(res3a_DS_HS2, digits=3, transf=transf.ztor)
confint(res3a_DS_HS2)

# STABILITY EFFECTS OF DS2
dat4_DS_HS2 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_HS2)
res4a_DS_HS2 <- rma.mv(yi, vi, data = dat4_DS_HS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_HS2
predict(res4a_DS_HS2, digits=3, transf=transf.ztor)
confint(res4a_DS_HS2)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_HS2 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_HS2)
res5a_DS_HS2 <- rma.mv(yi, vi, data = dat5_DS_HS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_HS2
predict(res5a_DS_HS2, digits=3, transf=transf.ztor)
confint(res5a_DS_HS2)

# SUMMARY
predict(res1a_DS_HS2, digits=3, transf=transf.ztor)
predict(res2a_DS_HS2, digits=3, transf=transf.ztor)
predict(res3a_DS_HS2, digits=3, transf=transf.ztor)
predict(res4a_DS_HS2, digits=3, transf=transf.ztor)
predict(res5a_DS_HS2, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_HS2$Sample_ID))
dat_1_DS_HS2.sample <- subset(dat_1_DS_HS2, AuxVar == 1)
sum(dat_1_DS_HS2.sample$N)

# SOCIAL SATISFACTION

dat_1_DS_HS3 <- subset(dat, SM1 == 3 & SM2 == 6)

# EFFECT OF DS1 ON DS2 
dat1_DS_HS3 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_HS3)
res1a_DS_HS3 <- rma.mv(yi, vi, data = dat1_DS_HS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_HS3
predict(res1a_DS_HS3, digits=3, transf=transf.ztor)
confint(res1a_DS_HS3)

# EFFECT OF DS2 ON DS1 
dat2_DS_HS3 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_HS3)
res2a_DS_HS3 <- rma.mv(yi, vi, data = dat2_DS_HS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_HS3
predict(res2a_DS_HS3, digits=3, transf=transf.ztor)
confint(res2a_DS_HS3)

# STABILITY EFFECTS OF DS1
dat_1_DS_HS3$es.x1_x2.y1_A <- ifelse(dat_1_DS_HS3$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_HS3$es.x1_x2.y1) 
dat3_DS_HS3 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_HS3)
res3a_DS_HS3 <- rma.mv(yi, vi, data = dat3_DS_HS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_HS3
predict(res3a_DS_HS3, digits=3, transf=transf.ztor)
confint(res3a_DS_HS3)

# STABILITY EFFECTS OF DS2
dat4_DS_HS3 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_HS3)
res4a_DS_HS3 <- rma.mv(yi, vi, data = dat4_DS_HS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_HS3
predict(res4a_DS_HS3, digits=3, transf=transf.ztor)
confint(res4a_DS_HS3)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_HS3 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_HS3)
res5a_DS_HS3 <- rma.mv(yi, vi, data = dat5_DS_HS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_HS3
predict(res5a_DS_HS3, digits=3, transf=transf.ztor)
confint(res5a_DS_HS3)

# SUMMARY
predict(res1a_DS_HS3, digits=3, transf=transf.ztor)
predict(res2a_DS_HS3, digits=3, transf=transf.ztor)
predict(res3a_DS_HS3, digits=3, transf=transf.ztor)
predict(res4a_DS_HS3, digits=3, transf=transf.ztor)
predict(res5a_DS_HS3, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_HS3$Sample_ID))
dat_1_DS_HS3.sample <- subset(dat_1_DS_HS3, AuxVar == 1)
sum(dat_1_DS_HS3.sample$N)

# FAMILY SATISFACTION

dat_1_DS_HS4 <- subset(dat, SM1 == 3 & SM2 == 7)

# EFFECT OF DS1 ON DS2 
dat1_DS_HS4 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_HS4)
res1a_DS_HS4 <- rma.mv(yi, vi, data = dat1_DS_HS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_HS4
predict(res1a_DS_HS4, digits=3, transf=transf.ztor)
confint(res1a_DS_HS4)

# EFFECT OF DS2 ON DS1 
dat2_DS_HS4 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_HS4)
res2a_DS_HS4 <- rma.mv(yi, vi, data = dat2_DS_HS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_HS4
predict(res2a_DS_HS4, digits=3, transf=transf.ztor)
confint(res2a_DS_HS4)

# STABILITY EFFECTS OF DS1
dat_1_DS_HS4$es.x1_x2.y1_A <- ifelse(dat_1_DS_HS4$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_HS4$es.x1_x2.y1) 
dat3_DS_HS4 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_HS4)
res3a_DS_HS4 <- rma.mv(yi, vi, data = dat3_DS_HS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_HS4
predict(res3a_DS_HS4, digits=3, transf=transf.ztor)
confint(res3a_DS_HS4)

# STABILITY EFFECTS OF DS2
dat4_DS_HS4 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_HS4)
res4a_DS_HS4 <- rma.mv(yi, vi, data = dat4_DS_HS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_HS4
predict(res4a_DS_HS4, digits=3, transf=transf.ztor)
confint(res4a_DS_HS4)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_HS4 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_HS4)
res5a_DS_HS4 <- rma.mv(yi, vi, data = dat5_DS_HS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_HS4
predict(res5a_DS_HS4, digits=3, transf=transf.ztor)
confint(res5a_DS_HS4)

# SUMMARY
predict(res1a_DS_HS4, digits=3, transf=transf.ztor)
predict(res2a_DS_HS4, digits=3, transf=transf.ztor)
predict(res3a_DS_HS4, digits=3, transf=transf.ztor)
predict(res4a_DS_HS4, digits=3, transf=transf.ztor)
predict(res5a_DS_HS4, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_HS4$Sample_ID))
dat_1_DS_HS4.sample <- subset(dat_1_DS_HS4, AuxVar == 1)
sum(dat_1_DS_HS4.sample$N)

# LEISURE SATISFACTION

dat_1_DS_HS5 <- subset(dat, SM1 == 3 & SM2 == 8)

# EFFECT OF DS1 ON DS2 
dat1_DS_HS5 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_HS5)
res1a_DS_HS5 <- rma.mv(yi, vi, data = dat1_DS_HS5, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_HS5
predict(res1a_DS_HS5, digits=3, transf=transf.ztor)
confint(res1a_DS_HS5)

# EFFECT OF DS2 ON DS1 
dat2_DS_HS5 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_HS5)
res2a_DS_HS5 <- rma.mv(yi, vi, data = dat2_DS_HS5, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_HS5
predict(res2a_DS_HS5, digits=3, transf=transf.ztor)
confint(res2a_DS_HS5)

# STABILITY EFFECTS OF DS1
dat_1_DS_HS5$es.x1_x2.y1_A <- ifelse(dat_1_DS_HS5$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_HS5$es.x1_x2.y1) 
dat3_DS_HS5 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_HS5)
res3a_DS_HS5 <- rma.mv(yi, vi, data = dat3_DS_HS5, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_HS5
predict(res3a_DS_HS5, digits=3, transf=transf.ztor)
confint(res3a_DS_HS5)

# STABILITY EFFECTS OF DS2
dat4_DS_HS5 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_HS5)
res4a_DS_HS5 <- rma.mv(yi, vi, data = dat4_DS_HS5, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_HS5
predict(res4a_DS_HS5, digits=3, transf=transf.ztor)
confint(res4a_DS_HS5)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_HS5 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_HS5)
res5a_DS_HS5 <- rma.mv(yi, vi, data = dat5_DS_HS5, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_HS5
predict(res5a_DS_HS5, digits=3, transf=transf.ztor)
confint(res5a_DS_HS5)

# SUMMARY
predict(res1a_DS_HS5, digits=3, transf=transf.ztor)
predict(res2a_DS_HS5, digits=3, transf=transf.ztor)
predict(res3a_DS_HS5, digits=3, transf=transf.ztor)
predict(res4a_DS_HS5, digits=3, transf=transf.ztor)
predict(res5a_DS_HS5, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_HS5$Sample_ID))
dat_1_DS_HS5.sample <- subset(dat_1_DS_HS5, AuxVar == 1)
sum(dat_1_DS_HS5.sample$N)

# -----------------------------------------------------------------------
# ASSOCIATIONS WITH JOB SATISFACTION 
# -----------------------------------------------------------------------

# FINANCIAL SATISFACTION

dat_1_DS_JS1 <- subset(dat, SM1 == 4 & SM2 == 5)

# EFFECT OF DS1 ON DS2 
dat1_DS_JS1 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_JS1)
res1a_DS_JS1 <- rma.mv(yi, vi, data = dat1_DS_JS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_JS1
predict(res1a_DS_JS1, digits=3, transf=transf.ztor)
confint(res1a_DS_JS1)

# EFFECT OF DS2 ON DS1 
dat2_DS_JS1 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_JS1)
res2a_DS_JS1 <- rma.mv(yi, vi, data = dat2_DS_JS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_JS1
predict(res2a_DS_JS1, digits=3, transf=transf.ztor)
confint(res2a_DS_JS1)

# STABILITY EFFECTS OF DS1
dat_1_DS_JS1$es.x1_x2.y1_A <- ifelse(dat_1_DS_JS1$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_JS1$es.x1_x2.y1) 
dat3_DS_JS1 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_JS1)
res3a_DS_JS1 <- rma.mv(yi, vi, data = dat3_DS_JS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_JS1
predict(res3a_DS_JS1, digits=3, transf=transf.ztor)
confint(res3a_DS_JS1)

# STABILITY EFFECTS OF DS2
dat4_DS_JS1 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_JS1)
res4a_DS_JS1 <- rma.mv(yi, vi, data = dat4_DS_JS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_JS1
predict(res4a_DS_JS1, digits=3, transf=transf.ztor)
confint(res4a_DS_JS1)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_JS1 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_JS1)
res5a_DS_JS1 <- rma.mv(yi, vi, data = dat5_DS_JS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_JS1
predict(res5a_DS_JS1, digits=3, transf=transf.ztor)
confint(res5a_DS_JS1)

# SUMMARY
predict(res1a_DS_JS1, digits=3, transf=transf.ztor)
predict(res2a_DS_JS1, digits=3, transf=transf.ztor)
predict(res3a_DS_JS1, digits=3, transf=transf.ztor)
predict(res4a_DS_JS1, digits=3, transf=transf.ztor)
predict(res5a_DS_JS1, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_JS1$Sample_ID))
dat_1_DS_JS1.sample <- subset(dat_1_DS_JS1, AuxVar == 1)
sum(dat_1_DS_JS1.sample$N)

# SOCIAL SATISFACTION

dat_1_DS_JS2 <- subset(dat, SM1 == 4 & SM2 == 6)

# EFFECT OF DS1 ON DS2 
dat1_DS_JS2 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_JS2)
res1a_DS_JS2 <- rma.mv(yi, vi, data = dat1_DS_JS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_JS2
predict(res1a_DS_JS2, digits=3, transf=transf.ztor)
confint(res1a_DS_JS2)

# EFFECT OF DS2 ON DS1 
dat2_DS_JS2 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_JS2)
res2a_DS_JS2 <- rma.mv(yi, vi, data = dat2_DS_JS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_JS2
predict(res2a_DS_JS2, digits=3, transf=transf.ztor)
confint(res2a_DS_JS2)

# STABILITY EFFECTS OF DS1
dat_1_DS_JS2$es.x1_x2.y1_A <- ifelse(dat_1_DS_JS2$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_JS2$es.x1_x2.y1) 
dat3_DS_JS2 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_JS2)
res3a_DS_JS2 <- rma.mv(yi, vi, data = dat3_DS_JS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_JS2
predict(res3a_DS_JS2, digits=3, transf=transf.ztor)
confint(res3a_DS_JS2)

# STABILITY EFFECTS OF DS2
dat4_DS_JS2 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_JS2)
res4a_DS_JS2 <- rma.mv(yi, vi, data = dat4_DS_JS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_JS2
predict(res4a_DS_JS2, digits=3, transf=transf.ztor)
confint(res4a_DS_JS2)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_JS2 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_JS2)
res5a_DS_JS2 <- rma.mv(yi, vi, data = dat5_DS_JS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_JS2
predict(res5a_DS_JS2, digits=3, transf=transf.ztor)
confint(res5a_DS_JS2)

# SUMMARY
predict(res1a_DS_JS2, digits=3, transf=transf.ztor)
predict(res2a_DS_JS2, digits=3, transf=transf.ztor)
predict(res3a_DS_JS2, digits=3, transf=transf.ztor)
predict(res4a_DS_JS2, digits=3, transf=transf.ztor)
predict(res5a_DS_JS2, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_JS2$Sample_ID))
dat_1_DS_JS2.sample <- subset(dat_1_DS_JS2, AuxVar == 1)
sum(dat_1_DS_JS2.sample$N)

# FAMILY SATISFACTION

dat_1_DS_JS3 <- subset(dat, SM1 == 4 & SM2 == 7)

# EFFECT OF DS1 ON DS2 
dat1_DS_JS3 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_JS3)
res1a_DS_JS3 <- rma.mv(yi, vi, data = dat1_DS_JS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_JS3
predict(res1a_DS_JS3, digits=3, transf=transf.ztor)
confint(res1a_DS_JS3)

# EFFECT OF DS2 ON DS1 
dat2_DS_JS3 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_JS3)
res2a_DS_JS3 <- rma.mv(yi, vi, data = dat2_DS_JS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_JS3
predict(res2a_DS_JS3, digits=3, transf=transf.ztor)
confint(res2a_DS_JS3)

# STABILITY EFFECTS OF DS1
dat_1_DS_JS3$es.x1_x2.y1_A <- ifelse(dat_1_DS_JS3$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_JS3$es.x1_x2.y1) 
dat3_DS_JS3 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_JS3)
res3a_DS_JS3 <- rma.mv(yi, vi, data = dat3_DS_JS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_JS3
predict(res3a_DS_JS3, digits=3, transf=transf.ztor)
confint(res3a_DS_JS3)

# STABILITY EFFECTS OF DS2
dat4_DS_JS3 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_JS3)
res4a_DS_JS3 <- rma.mv(yi, vi, data = dat4_DS_JS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_JS3
predict(res4a_DS_JS3, digits=3, transf=transf.ztor)
confint(res4a_DS_JS3)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_JS3 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_JS3)
res5a_DS_JS3 <- rma.mv(yi, vi, data = dat5_DS_JS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_JS3
predict(res5a_DS_JS3, digits=3, transf=transf.ztor)
confint(res5a_DS_JS3)

# SUMMARY
predict(res1a_DS_JS3, digits=3, transf=transf.ztor)
predict(res2a_DS_JS3, digits=3, transf=transf.ztor)
predict(res3a_DS_JS3, digits=3, transf=transf.ztor)
predict(res4a_DS_JS3, digits=3, transf=transf.ztor)
predict(res5a_DS_JS3, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_JS3$Sample_ID))
dat_1_DS_JS3.sample <- subset(dat_1_DS_JS3, AuxVar == 1)
sum(dat_1_DS_JS3.sample$N)

# LEISURE SATISFACTION

dat_1_DS_JS4 <- subset(dat, SM1 == 4 & SM2 == 8)

# EFFECT OF DS1 ON DS2 
dat1_DS_JS4 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_JS4)
res1a_DS_JS4 <- rma.mv(yi, vi, data = dat1_DS_JS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_JS4
predict(res1a_DS_JS4, digits=3, transf=transf.ztor)
confint(res1a_DS_JS4)

# EFFECT OF DS2 ON DS1 
dat2_DS_JS4 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_JS4)
res2a_DS_JS4 <- rma.mv(yi, vi, data = dat2_DS_JS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_JS4
predict(res2a_DS_JS4, digits=3, transf=transf.ztor)
confint(res2a_DS_JS4)

# STABILITY EFFECTS OF DS1
dat_1_DS_JS4$es.x1_x2.y1_A <- ifelse(dat_1_DS_JS4$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_JS4$es.x1_x2.y1) 
dat3_DS_JS4 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_JS4)
res3a_DS_JS4 <- rma.mv(yi, vi, data = dat3_DS_JS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_JS4
predict(res3a_DS_JS4, digits=3, transf=transf.ztor)
confint(res3a_DS_JS4)

# STABILITY EFFECTS OF DS2
dat4_DS_JS4 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_JS4)
res4a_DS_JS4 <- rma.mv(yi, vi, data = dat4_DS_JS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_JS4
predict(res4a_DS_JS4, digits=3, transf=transf.ztor)
confint(res4a_DS_JS4)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_JS4 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_JS4)
res5a_DS_JS4 <- rma.mv(yi, vi, data = dat5_DS_JS4, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_JS4
predict(res5a_DS_JS4, digits=3, transf=transf.ztor)
confint(res5a_DS_JS4)

# SUMMARY
predict(res1a_DS_JS4, digits=3, transf=transf.ztor)
predict(res2a_DS_JS4, digits=3, transf=transf.ztor)
predict(res3a_DS_JS4, digits=3, transf=transf.ztor)
predict(res4a_DS_JS4, digits=3, transf=transf.ztor)
predict(res5a_DS_JS4, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_JS4$Sample_ID))
dat_1_DS_JS4.sample <- subset(dat_1_DS_JS4, AuxVar == 1)
sum(dat_1_DS_JS4.sample$N)

# -----------------------------------------------------------------------
# ASSOCIATIONS WITH FINANCIAL SATISFACTION 
# -----------------------------------------------------------------------

# SOCIAL SATISFACTION

dat_1_DS_FS1 <- subset(dat, SM1 == 5 & SM2 == 6)

# EFFECT OF DS1 ON DS2 
dat1_DS_FS1 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_FS1)
res1a_DS_FS1 <- rma.mv(yi, vi, data = dat1_DS_FS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_FS1
predict(res1a_DS_FS1, digits=3, transf=transf.ztor)
confint(res1a_DS_FS1)

# EFFECT OF DS2 ON DS1 
dat2_DS_FS1 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_FS1)
res2a_DS_FS1 <- rma.mv(yi, vi, data = dat2_DS_FS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_FS1
predict(res2a_DS_FS1, digits=3, transf=transf.ztor)
confint(res2a_DS_FS1)

# STABILITY EFFECTS OF DS1
dat_1_DS_FS1$es.x1_x2.y1_A <- ifelse(dat_1_DS_FS1$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_FS1$es.x1_x2.y1) 
dat3_DS_FS1 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_FS1)
res3a_DS_FS1 <- rma.mv(yi, vi, data = dat3_DS_FS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_FS1
predict(res3a_DS_FS1, digits=3, transf=transf.ztor)
confint(res3a_DS_FS1)

# STABILITY EFFECTS OF DS2
dat4_DS_FS1 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_FS1)
res4a_DS_FS1 <- rma.mv(yi, vi, data = dat4_DS_FS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_FS1
predict(res4a_DS_FS1, digits=3, transf=transf.ztor)
confint(res4a_DS_FS1)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_FS1 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_FS1)
res5a_DS_FS1 <- rma.mv(yi, vi, data = dat5_DS_FS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_FS1
predict(res5a_DS_FS1, digits=3, transf=transf.ztor)
confint(res5a_DS_FS1)

# SUMMARY
predict(res1a_DS_FS1, digits=3, transf=transf.ztor)
predict(res2a_DS_FS1, digits=3, transf=transf.ztor)
predict(res3a_DS_FS1, digits=3, transf=transf.ztor)
predict(res4a_DS_FS1, digits=3, transf=transf.ztor)
predict(res5a_DS_FS1, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_FS1$Sample_ID))
dat_1_DS_FS1.sample <- subset(dat_1_DS_FS1, AuxVar == 1)
sum(dat_1_DS_FS1.sample$N)

# FAMILY SATISFACTION

dat_1_DS_FS2 <- subset(dat, SM1 == 5 & SM2 == 7)

# EFFECT OF DS1 ON DS2 
dat1_DS_FS2 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_FS2)
res1a_DS_FS2 <- rma.mv(yi, vi, data = dat1_DS_FS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_FS2
predict(res1a_DS_FS2, digits=3, transf=transf.ztor)
confint(res1a_DS_FS2)

# EFFECT OF DS2 ON DS1 
dat2_DS_FS2 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_FS2)
res2a_DS_FS2 <- rma.mv(yi, vi, data = dat2_DS_FS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_FS2
predict(res2a_DS_FS2, digits=3, transf=transf.ztor)
confint(res2a_DS_FS2)

# STABILITY EFFECTS OF DS1
dat_1_DS_FS2$es.x1_x2.y1_A <- ifelse(dat_1_DS_FS2$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_FS2$es.x1_x2.y1) 
dat3_DS_FS2 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_FS2)
res3a_DS_FS2 <- rma.mv(yi, vi, data = dat3_DS_FS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_FS2
predict(res3a_DS_FS2, digits=3, transf=transf.ztor)
confint(res3a_DS_FS2)

# STABILITY EFFECTS OF DS2
dat4_DS_FS2 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_FS2)
res4a_DS_FS2 <- rma.mv(yi, vi, data = dat4_DS_FS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_FS2
predict(res4a_DS_FS2, digits=3, transf=transf.ztor)
confint(res4a_DS_FS2)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_FS2 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_FS2)
res5a_DS_FS2 <- rma.mv(yi, vi, data = dat5_DS_FS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_FS2
predict(res5a_DS_FS2, digits=3, transf=transf.ztor)
confint(res5a_DS_FS2)
forest(res5a_DS_FS2, transf=transf.ztor, slab=dat5_DS_FS2$Authors, xlab="Standardized regression coefficient", xlim=c(-1, 1), cex=.80)

# SUMMARY
predict(res1a_DS_FS2, digits=3, transf=transf.ztor)
predict(res2a_DS_FS2, digits=3, transf=transf.ztor)
predict(res3a_DS_FS2, digits=3, transf=transf.ztor)
predict(res4a_DS_FS2, digits=3, transf=transf.ztor)
predict(res5a_DS_FS2, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_FS2$Sample_ID))
dat_1_DS_FS2.sample <- subset(dat_1_DS_FS2, AuxVar == 1)
sum(dat_1_DS_FS2.sample$N)

# LEISURE SATISFACTION

dat_1_DS_FS3 <- subset(dat, SM1 == 5 & SM2 == 8)

# EFFECT OF DS1 ON DS2 
dat1_DS_FS3 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_FS3)
res1a_DS_FS3 <- rma.mv(yi, vi, data = dat1_DS_FS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_FS3
predict(res1a_DS_FS3, digits=3, transf=transf.ztor)
confint(res1a_DS_FS3)

# EFFECT OF DS2 ON DS1 
dat2_DS_FS3 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_FS3)
res2a_DS_FS3 <- rma.mv(yi, vi, data = dat2_DS_FS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_FS3
predict(res2a_DS_FS3, digits=3, transf=transf.ztor)
confint(res2a_DS_FS3)

# STABILITY EFFECTS OF DS1
dat_1_DS_FS3$es.x1_x2.y1_A <- ifelse(dat_1_DS_FS3$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_FS3$es.x1_x2.y1) 
dat3_DS_FS3 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_FS3)
res3a_DS_FS3 <- rma.mv(yi, vi, data = dat3_DS_FS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_FS3
predict(res3a_DS_FS3, digits=3, transf=transf.ztor)
confint(res3a_DS_FS3)

# STABILITY EFFECTS OF DS2
dat4_DS_FS3 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_FS3)
res4a_DS_FS3 <- rma.mv(yi, vi, data = dat4_DS_FS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_FS3
predict(res4a_DS_FS3, digits=3, transf=transf.ztor)
confint(res4a_DS_FS3)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_FS3 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_FS3)
res5a_DS_FS3 <- rma.mv(yi, vi, data = dat5_DS_FS3, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_FS3
predict(res5a_DS_FS3, digits=3, transf=transf.ztor)
confint(res5a_DS_FS3)

# SUMMARY
predict(res1a_DS_FS3, digits=3, transf=transf.ztor)
predict(res2a_DS_FS3, digits=3, transf=transf.ztor)
predict(res3a_DS_FS3, digits=3, transf=transf.ztor)
predict(res4a_DS_FS3, digits=3, transf=transf.ztor)
predict(res5a_DS_FS3, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_FS3$Sample_ID))
dat_1_DS_FS3.sample <- subset(dat_1_DS_FS3, AuxVar == 1)
sum(dat_1_DS_FS3.sample$N)

# -----------------------------------------------------------------------
# ASSOCIATIONS WITH SOCIAL SATISFACTION 
# -----------------------------------------------------------------------

# SOCIAL SATISFACTION

dat_1_DS_SS1 <- subset(dat, SM1 == 6 & SM2 == 7)

# EFFECT OF DS1 ON DS2 
dat1_DS_SS1 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_SS1)
res1a_DS_SS1 <- rma.mv(yi, vi, data = dat1_DS_SS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_SS1
predict(res1a_DS_SS1, digits=3, transf=transf.ztor)
confint(res1a_DS_SS1)

# EFFECT OF DS2 ON DS1 
dat2_DS_SS1 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_SS1)
res2a_DS_SS1 <- rma.mv(yi, vi, data = dat2_DS_SS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_SS1
predict(res2a_DS_SS1, digits=3, transf=transf.ztor)
confint(res2a_DS_SS1)

# STABILITY EFFECTS OF DS1
dat_1_DS_SS1$es.x1_x2.y1_A <- ifelse(dat_1_DS_SS1$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_SS1$es.x1_x2.y1) 
dat3_DS_SS1 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_SS1)
res3a_DS_SS1 <- rma.mv(yi, vi, data = dat3_DS_SS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_SS1
predict(res3a_DS_SS1, digits=3, transf=transf.ztor)
confint(res3a_DS_SS1)

# STABILITY EFFECTS OF DS2
dat4_DS_SS1 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_SS1)
res4a_DS_SS1 <- rma.mv(yi, vi, data = dat4_DS_SS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_SS1
predict(res4a_DS_SS1, digits=3, transf=transf.ztor)
confint(res4a_DS_SS1)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_SS1 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_SS1)
res5a_DS_SS1 <- rma.mv(yi, vi, data = dat5_DS_SS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_SS1
predict(res5a_DS_SS1, digits=3, transf=transf.ztor)
confint(res5a_DS_SS1)

# SUMMARY
predict(res1a_DS_SS1, digits=3, transf=transf.ztor)
predict(res2a_DS_SS1, digits=3, transf=transf.ztor)
predict(res3a_DS_SS1, digits=3, transf=transf.ztor)
predict(res4a_DS_SS1, digits=3, transf=transf.ztor)
predict(res5a_DS_SS1, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_SS1$Sample_ID))
dat_1_DS_SS1.sample <- subset(dat_1_DS_SS1, AuxVar == 1)
sum(dat_1_DS_SS1.sample$N)

# LEISURE SATISFACTION

dat_1_DS_SS2 <- subset(dat, SM1 == 6 & SM2 == 8)

# EFFECT OF DS1 ON DS2 
dat1_DS_SS2 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_SS2)
res1a_DS_SS2 <- rma.mv(yi, vi, data = dat1_DS_SS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_SS2
predict(res1a_DS_SS2, digits=3, transf=transf.ztor)
confint(res1a_DS_SS2)

# EFFECT OF DS2 ON DS1 
dat2_DS_SS2 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_SS2)
res2a_DS_SS2 <- rma.mv(yi, vi, data = dat2_DS_SS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_SS2
predict(res2a_DS_SS2, digits=3, transf=transf.ztor)
confint(res2a_DS_SS2)

# STABILITY EFFECTS OF DS1
dat_1_DS_SS2$es.x1_x2.y1_A <- ifelse(dat_1_DS_SS2$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_SS2$es.x1_x2.y1) 
dat3_DS_SS2 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_SS2)
res3a_DS_SS2 <- rma.mv(yi, vi, data = dat3_DS_SS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_SS2
predict(res3a_DS_SS2, digits=3, transf=transf.ztor)
confint(res3a_DS_SS2)

# STABILITY EFFECTS OF DS2
dat4_DS_SS2 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_SS2)
res4a_DS_SS2 <- rma.mv(yi, vi, data = dat4_DS_SS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_SS2
predict(res4a_DS_SS2, digits=3, transf=transf.ztor)
confint(res4a_DS_SS2)

# TIME 1 ASSOCIATION BETWEEN DS1 AND DS2
dat5_DS_SS2 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_SS2)
res5a_DS_SS2 <- rma.mv(yi, vi, data = dat5_DS_SS2, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_SS2
predict(res5a_DS_SS2, digits=3, transf=transf.ztor)
confint(res5a_DS_SS2)

# SUMMARY
predict(res1a_DS_SS2, digits=3, transf=transf.ztor)
predict(res2a_DS_SS2, digits=3, transf=transf.ztor)
predict(res3a_DS_SS2, digits=3, transf=transf.ztor)
predict(res4a_DS_SS2, digits=3, transf=transf.ztor)
predict(res5a_DS_SS2, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_SS2$Sample_ID))
dat_1_DS_SS2.sample <- subset(dat_1_DS_SS2, AuxVar == 1)
sum(dat_1_DS_SS2.sample$N)

# -----------------------------------------------------------------------
# ASSOCIATIONS WITH FAMILY SATISFACTION 
# -----------------------------------------------------------------------

# LEISURE SATISFACTION

dat_1_DS_FAS1 <- subset(dat, SM1 == 7 & SM2 == 8)

# EFFECT OF DS1 ON DS2 
dat1_DS_FAS1 <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_1_DS_FAS1)
res1a_DS_FAS1 <- rma.mv(yi, vi, data = dat1_DS_FAS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1a_DS_FAS1
predict(res1a_DS_FAS1, digits=3, transf=transf.ztor)
confint(res1a_DS_FAS1)

# EFFECT OF DS2 ON DS1 
dat2_DS_FAS1 <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_1_DS_FAS1)
res2a_DS_FAS1 <- rma.mv(yi, vi, data = dat2_DS_FAS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2a_DS_FAS1
predict(res2a_DS_FAS1, digits=3, transf=transf.ztor)
confint(res2a_DS_FAS1)

# STABILITY EFFECTS OF DS1
dat_1_DS_FAS1$es.x1_x2.y1_A <- ifelse(dat_1_DS_FAS1$es.x1_x2.y1 > 1, 0.99999, dat_1_DS_FAS1$es.x1_x2.y1) 
dat3_DS_FAS1 <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_1_DS_FAS1)
res3a_DS_FAS1 <- rma.mv(yi, vi, data = dat3_DS_FAS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3a_DS_FAS1
predict(res3a_DS_FAS1, digits=3, transf=transf.ztor)
confint(res3a_DS_FAS1)

# STABILITY EFFECTS OF DS2
dat4_DS_FAS1 <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_1_DS_FAS1)
res4a_DS_FAS1 <- rma.mv(yi, vi, data = dat4_DS_FAS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4a_DS_FAS1
predict(res4a_DS_FAS1, digits=3, transf=transf.ztor)
confint(res4a_DS_FAS1)

# TIME 1 AFASOCIATION BETWEEN DS1 AND DS2
dat5_DS_FAS1 <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_1_DS_FAS1)
res5a_DS_FAS1 <- rma.mv(yi, vi, data = dat5_DS_FAS1, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5a_DS_FAS1
predict(res5a_DS_FAS1, digits=3, transf=transf.ztor)
confint(res5a_DS_FAS1)

# SUMMARY
predict(res1a_DS_FAS1, digits=3, transf=transf.ztor)
predict(res2a_DS_FAS1, digits=3, transf=transf.ztor)
predict(res3a_DS_FAS1, digits=3, transf=transf.ztor)
predict(res4a_DS_FAS1, digits=3, transf=transf.ztor)
predict(res5a_DS_FAS1, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_1_DS_FAS1$Sample_ID))
dat_1_DS_FAS1.sample <- subset(dat_1_DS_FAS1, AuxVar == 1)
sum(dat_1_DS_FAS1.sample$N)

# -----------------------------------------------------------------------