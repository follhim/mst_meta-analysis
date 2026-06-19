# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# LIFE SATISFACTION AND DOMAIN SATISFACTION: A SYSTEMATIC REVIEW AND META-ANALYSIS 
# (7) SUPPLEMENTAL ANALYSES 

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# ----------------------------------------------------------------------- 
# SENSITIVITY ANALYSES: CROSS-LAGGED PANEL MODELS (TABLE S12)
# ----------------------------------------------------------------------- 
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# PREPARATION 
# -----------------------------------------------------------------------

# Read in data 
dat <- read_excel("Data - Life Satisfaction and Domain Satisfaction - CLPM.xlsx", na = "NA")

dat <- read_excel("/Users/janinabuhler/Documents/Wissenschaft/Publikationen/Personality/_Current/Meta-Analysis on Satisfaction Domains/_New Submission/Analysen/Data/OSF/Data - Life Satisfaction and Domain Satisfaction - CLPM.xlsx", na = "NA")

# Exclude outliers

dat <- dat[-c(11, 146, 264, 342, 346),]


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
# LIFE SATISFACTION AND RELATIONSHIP SATISFACTION
# -----------------------------------------------------------------------

dat_2 <- subset(dat, SM1 == 1 & SM2 == 2)

# EFFECT OF LS ON DS 
dat1R <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_2)
res1Ra <- rma.mv(yi, vi, data = dat1R, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1Ra
predict(res1Ra, digits=3, transf=transf.ztor)
confint(res1Ra)

# EFFECT OF DS ON LS 
dat2R <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_2)
res2Ra <- rma.mv(yi, vi, data = dat2R, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2Ra
predict(res2Ra, digits=3, transf=transf.ztor)
confint(res2Ra)

# STABILITY EFFECTS OF LS
dat_2$es.x1_x2.y1_A <- ifelse(dat_2$es.x1_x2.y1 > 1, 0.99999, dat_2$es.x1_x2.y1) 
dat3R <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_2)
res3Ra <- rma.mv(yi, vi, data = dat3R, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3Ra
predict(res3Ra, digits=3, transf=transf.ztor)
confint(res3Ra)

# STABILITY EFFECTS OF DS
dat4R <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_2)
res4Ra <- rma.mv(yi, vi, data = dat4R, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4Ra
predict(res4Ra, digits=3, transf=transf.ztor)
confint(res4Ra)

# TIME ASSOCIATION BETWEEN LS AND DS
dat5R <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_2)
res5Ra <- rma.mv(yi, vi, data = dat5R, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5Ra
predict(res5Ra, digits=3, transf=transf.ztor)
confint(res5Ra)

# SUMMARY
predict(res1Ra, digits=3, transf=transf.ztor)
predict(res2Ra, digits=3, transf=transf.ztor)
predict(res3Ra, digits=3, transf=transf.ztor)
predict(res4Ra, digits=3, transf=transf.ztor)
predict(res5Ra, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_2$Sample_ID))
dat_2.sample <- subset(dat_2, AuxVar == 1)
sum(dat_2.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND HEALTH SATISFACTION
# -----------------------------------------------------------------------

dat_3 <- subset(dat, SM1 == 1 & SM2 == 3)

# EFFECT OF LS ON DS 
dat1H <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_3)
res1Ha <- rma.mv(yi, vi, data = dat1H, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1Ha
predict(res1Ha, digits=3, transf=transf.ztor)
confint(res1Ha)

# EFFECT OF DS ON LS 
dat2H <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_3)
res2Ha <- rma.mv(yi, vi, data = dat2H, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2Ha
predict(res2Ha, digits=3, transf=transf.ztor)
confint(res2Ha)

# STABILITY EFFECTS OF LS
dat_3$es.x1_x2.y1_A <- ifelse(dat_3$es.x1_x2.y1 > 1, 0.99999, dat_3$es.x1_x2.y1) 
dat3H <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_3)
res3Ha <- rma.mv(yi, vi, data = dat3H, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3Ha
predict(res3Ha, digits=3, transf=transf.ztor)
confint(res3Ha)

# STABILITY EFFECTS OF DS
dat4H <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_3)
res4Ha <- rma.mv(yi, vi, data = dat4H, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4Ha
predict(res4Ha, digits=3, transf=transf.ztor)
confint(res4Ha)

# TIME ASSOCIATION BETWEEN LS AND DS
dat5H <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_3)
res5Ha <- rma.mv(yi, vi, data = dat5H, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5Ha
predict(res5Ha, digits=3, transf=transf.ztor)
confint(res5Ha)

# SUMMARY
predict(res1Ha, digits=3, transf=transf.ztor)
predict(res2Ha, digits=3, transf=transf.ztor)
predict(res3Ha, digits=3, transf=transf.ztor)
predict(res4Ha, digits=3, transf=transf.ztor)
predict(res5Ha, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_3$Sample_ID))
dat_3.sample <- subset(dat_3, AuxVar == 1)
sum(dat_3.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND JOB SATISFACTION
# -----------------------------------------------------------------------

dat_4 <- subset(dat, SM1 == 1 & SM2 == 4)

# EFFECT OF LS ON DS 
dat_4$es.x1_y2.y1_A <- ifelse(dat_4$es.x1_y2.y1 > 1, 0.99999, dat_4$es.x1_y2.y1) 
dat1J <- escalc(measure = "ZCOR", ri = es.x1_y2.y1_A, ni = N, data = dat_4)
res1Ja <- rma.mv(yi, vi, data = dat1J, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1Ja
predict(res1Ja, digits=3, transf=transf.ztor)
confint(res1Ja)

# EFFECT OF DS ON LS 
dat_4$es.y1_x2.x1_A <- ifelse(dat_4$es.y1_x2.x1 > 1, 0.99999, dat_4$es.y1_x2.x1) 
dat2J <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_4)
res2Ja <- rma.mv(yi, vi, data = dat2J, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2Ja
predict(res2Ja, digits=3, transf=transf.ztor)
confint(res2Ja)

# STABILITY EFFECTS OF LS
dat_4$es.x1_x2.y1_A <- ifelse(dat_4$es.x1_x2.y1 > 1, 0.99999, dat_4$es.x1_x2.y1) 
dat3J <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_4)
res3Ja <- rma.mv(yi, vi, data = dat3J, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3Ja
predict(res3Ja, digits=3, transf=transf.ztor)
confint(res3Ja)

# STABILITY EFFECTS OF DS
dat_4$es.y1_y2.x1_A <- ifelse(dat_4$es.y1_y2.x1 > 1, 0.99999, dat_4$es.y1_y2.x1) 
dat4J <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_4)
res4Ja <- rma.mv(yi, vi, data = dat4J, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4Ja
predict(res4Ja, digits=3, transf=transf.ztor)
confint(res4Ja)

# TIME ASSOCIATION BETWEEN LS AND DS
dat5J <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_4)
res5Ja <- rma.mv(yi, vi, data = dat5J, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5Ja
predict(res5Ja, digits=3, transf=transf.ztor)
confint(res5Ja)

# SUMMARY
predict(res1Ja, digits=3, transf=transf.ztor)
predict(res2Ja, digits=3, transf=transf.ztor)
predict(res3Ja, digits=3, transf=transf.ztor)
predict(res4Ja, digits=3, transf=transf.ztor)
predict(res5Ja, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_4$Sample_ID))
dat_4.sample <- subset(dat_4, AuxVar == 1)
sum(dat_4.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND FINANCIAL SATISFACTION
# -----------------------------------------------------------------------

dat_5 <- subset(dat, SM1 == 1 & SM2 == 5)

# EFFECT OF LS ON DS 
dat1F <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_5)
res1Fa <- rma.mv(yi, vi, data = dat1F, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1Fa
predict(res1Fa, digits=3, transf=transf.ztor)
confint(res1Fa)

# EFFECT OF DS ON LS 
dat2F <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_5)
res2Fa <- rma.mv(yi, vi, data = dat2F, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2Fa
predict(res2Fa, digits=3, transf=transf.ztor)
confint(res2Fa)

# STABILITY EFFECTS OF LS
dat_5$es.x1_x2.y1_A <- ifelse(dat_5$es.x1_x2.y1 > 1, 0.99999, dat_5$es.x1_x2.y1) 
dat3F <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_5)
res3Fa <- rma.mv(yi, vi, data = dat3F, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3Fa
predict(res3Fa, digits=3, transf=transf.ztor)
confint(res3Fa)

# STABILITY EFFECTS OF DS
dat4F <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_5)
res4Fa <- rma.mv(yi, vi, data = dat4F, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4Fa
predict(res4Fa, digits=3, transf=transf.ztor)
confint(res4Fa)

# TIME ASSOCIATION BETWEEN LS AND DS
dat5F <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_5)
res5Fa <- rma.mv(yi, vi, data = dat5F, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5Fa
predict(res5Fa, digits=3, transf=transf.ztor)
confint(res5Fa)

# SUMMARY
predict(res1Fa, digits=3, transf=transf.ztor)
predict(res2Fa, digits=3, transf=transf.ztor)
predict(res3Fa, digits=3, transf=transf.ztor)
predict(res4Fa, digits=3, transf=transf.ztor)
predict(res5Fa, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_5$Sample_ID))
dat_5.sample <- subset(dat_5, AuxVar == 1)
sum(dat_5.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND SOCIAL SATISFACTION
# -----------------------------------------------------------------------

dat_6 <- subset(dat, SM1 == 1 & SM2 == 6)

# EFFECT OF LS ON DS 
dat1S <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_6)
res1Sa <- rma.mv(yi, vi, data = dat1S, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1Sa
predict(res1Sa, digits=3, transf=transf.ztor)
confint(res1Sa)

# EFFECT OF DS ON LS 
dat2S <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_6)
res2Sa <- rma.mv(yi, vi, data = dat2S, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2Sa
predict(res2Sa, digits=3, transf=transf.ztor)
confint(res2Sa)

# STABILITY EFFECTS OF LS
dat_6$es.x1_x2.y1_A <- ifelse(dat_6$es.x1_x2.y1 > 1, 0.99999, dat_6$es.x1_x2.y1) 
dat3S <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_6)
res3Sa <- rma.mv(yi, vi, data = dat3S, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3Sa
predict(res3Sa, digits=3, transf=transf.ztor)
confint(res3Sa)

# STABILITY EFFECTS OF DS
dat4S <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_6)
res4Sa <- rma.mv(yi, vi, data = dat4S, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4Sa
predict(res4Sa, digits=3, transf=transf.ztor)
confint(res4Sa)

# TIME ASSOCIATION BETWEEN LS AND DS
dat5S <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_6)
res5Sa <- rma.mv(yi, vi, data = dat5S, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5Sa
predict(res5Sa, digits=3, transf=transf.ztor)
confint(res5Sa)

# SUMMARY
predict(res1Sa, digits=3, transf=transf.ztor)
predict(res2Sa, digits=3, transf=transf.ztor)
predict(res3Sa, digits=3, transf=transf.ztor)
predict(res4Sa, digits=3, transf=transf.ztor)
predict(res5Sa, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_6$Sample_ID))
dat_6.sample <- subset(dat_6, AuxVar == 1)
sum(dat_6.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND FAMILY SATISFACTION
# -----------------------------------------------------------------------

dat_7 <- subset(dat, SM1 == 1 & SM2 == 7)

# EFFECT OF LS ON DS 
dat1FA <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_7)
res1FAa <- rma.mv(yi, vi, data = dat1FA, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1FAa
predict(res1FAa, digits=3, transf=transf.ztor)
confint(res1FAa)

# EFFECT OF DS ON LS 
dat2FA <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_7)
res2FAa <- rma.mv(yi, vi, data = dat2FA, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2FAa
predict(res2FAa, digits=3, transf=transf.ztor)
confint(res2FAa)

# STABILITY EFFECTS OF LS
dat_7$es.x1_x2.y1_A <- ifelse(dat_7$es.x1_x2.y1 > 1, 0.99999, dat_7$es.x1_x2.y1) 
dat3FA <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_7)
res3FAa <- rma.mv(yi, vi, data = dat3FA, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3FAa
predict(res3FAa, digits=3, transf=transf.ztor)
confint(res3FAa)

# STABILITY EFFECTS OF DS
dat4FA <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_7)
res4FAa <- rma.mv(yi, vi, data = dat4FA, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4FAa
predict(res4FAa, digits=3, transf=transf.ztor)
confint(res4FAa)

# TIME ASSOCIATION BETWEEN LS AND DS
dat5FA <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_7)
res5FA <- rma(yi, vi, data = dat5FA, method = "REML", test="knha")
res5FAa <- rma.mv(yi, vi, data = dat5FA, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5FAa
predict(res5FAa, digits=3, transf=transf.ztor)
confint(res5FAa)

# SUMMARY
predict(res1FAa, digits=3, transf=transf.ztor)
predict(res2FAa, digits=3, transf=transf.ztor)
predict(res3FAa, digits=3, transf=transf.ztor)
predict(res4FAa, digits=3, transf=transf.ztor)
predict(res5FAa, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_7$Sample_ID))
dat_7.sample <- subset(dat_7, AuxVar == 1)
sum(dat_7.sample$N)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND LEISURE SATISFACTION
# -----------------------------------------------------------------------

dat_8 <- subset(dat, SM1 == 1 & SM2 == 8)

# EFFECT OF LS ON DS 
dat1LE <- escalc(measure = "ZCOR", ri = es.x1_y2.y1, ni = N, data = dat_8)
res1LEa <- rma.mv(yi, vi, data = dat1LE, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res1LEa
predict(res1LEa, digits=3, transf=transf.ztor)
confint(res1LEa)

# EFFECT OF DS ON LS 
dat2LE <- escalc(measure = "ZCOR", ri = es.y1_x2.x1, ni = N, data = dat_8)
res2LEa <- rma.mv(yi, vi, data = dat2LE, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res2LEa
predict(res2LEa, digits=3, transf=transf.ztor)
confint(res2LEa)

# STABILITY EFFECTS OF LS
dat_8$es.x1_x2.y1_A <- ifelse(dat_8$es.x1_x2.y1 > 1, 0.99999, dat_8$es.x1_x2.y1) 
dat3LE <- escalc(measure = "ZCOR", ri = es.x1_x2.y1_A, ni = N, data = dat_8)
res3LEa <- rma.mv(yi, vi, data = dat3LE, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res3LEa
predict(res3LEa, digits=3, transf=transf.ztor)
confint(res3LEa)

# STABILITY EFFECTS OF DS
dat4LE <- escalc(measure = "ZCOR", ri = es.y1_y2.x1, ni = N, data = dat_8)
res4LEa <- rma.mv(yi, vi, data = dat4LE, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res4LEa
predict(res4LEa, digits=3, transf=transf.ztor)
confint(res4LEa)

# TIME ASSOCIATION BETWEEN LS AND DS
dat5LE <- escalc(measure = "ZCOR", ri = rx1y1, ni = N, data = dat_8)
res5LEa <- rma.mv(yi, vi, data = dat5LE, random = ~ 1 | Article_ID/Sample_ID, method = "REML", digits = 3)
res5LEa
predict(res5LEa, digits=3, transf=transf.ztor)
confint(res5LEa)

# SUMMARY
predict(res1LEa, digits=3, transf=transf.ztor)
predict(res2LEa, digits=3, transf=transf.ztor)
predict(res3LEa, digits=3, transf=transf.ztor)
predict(res4LEa, digits=3, transf=transf.ztor)
predict(res5LEa, digits=3, transf=transf.ztor)

# Obtain k and n
length(unique(dat_8$Sample_ID))
dat_8.sample <- subset(dat_8, AuxVar == 1)
sum(dat_8.sample$N)
