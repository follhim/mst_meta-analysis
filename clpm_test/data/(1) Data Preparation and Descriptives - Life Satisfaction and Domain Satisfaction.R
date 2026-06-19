# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# LIFE SATISFACTION AND DOMAIN SATISFACTION: A SYSTEMATIC REVIEW AND META-ANALYSIS 
# (1) DATA PREPARTION AND DESCRIPTIVES 

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------        
# PREPARATION
# -----------------------------------------------------------------------

rm(list=ls())
options(max.print = 10000)

library(foreign)
library(metafor)
library(psych)
library(openxlsx)
library(readxl)
library(lavaan)
library(metaSEM)
library(tidyverse)
library(DescTools)

# LS = Life satisfaction
# DS = Domain satisfaction

data.full <- read_excel("Data - Life Satisfaction and Domain Satisfaction.xlsx", na = "NA")
dat <- subset(data.full, `Exclusion criteria` == 0)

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
dat$MultiItem <- dat$`Multi-item measure`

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
table(dat$Country)
dat$country2 <- dat$Country
dat$country2 <- ifelse(dat$Country == "USA", 1, dat$Country)
dat$country2 <- ifelse(dat$Country != "USA", 0, dat$country2)
table(dat$country2)

# Recode Ethnicity into "1" = White and "0" = Other
dat$ethnicity2 <- dat$Ethnicity
dat$ethnicity2 <- ifelse(dat$Ethnicity == "1", 1, dat$Ethnicity)
dat$ethnicity2 <- ifelse(dat$Ethnicity != "1", 0, dat$ethnicity2)

# Recode Type of Measure into "1" = Multi and "0" = Single
dat$measure2 <- dat$MultiItem

# DESCRIPTION OF DATASET (TABLE 1 AND FIGURE 3) 

# Description of sample (based on articles) 
dat.article <- subset(dat, UniqueArticle == 1)
describe(dat.article$Year)
describe(dat.article$N)
sum(dat.article$N)
table(dat.article$ES_obtained)

# Description of sample (based on samples)  
dat.sample <- subset(dat, UniqueSample == 1)
sum(dat.sample$N)
describe(dat.sample$N)
table(dat.sample$ES_obtained)

table(dat.sample$SampleType)
round(100*prop.table(table(dat.sample$SampleType)), digits=2)

table(dat.sample$Country)
round(100*prop.table(table(dat.sample$Country)), digits=2)

table(dat.sample$Ethnicity)
round(100*prop.table(table(dat.sample$Ethnicity)), digits=2)

table(dat.sample$Intervention)
round(100*prop.table(table(dat.sample$Intervention)), digits=2)

describe(data.frame(dat.sample$Female, dat.sample$Age, dat.sample$YearofBirth, dat.sample$YearOfTime1Assessment, dat.sample$lag))

# TABLE 1
table1 <- data.frame(dat$Sample_ID, dat$Authors, dat$Year, dat$Subsample, dat$N, dat$Age, dat$Female, dat$SampleType, dat$Country, dat$Ethnicity, dat$SM1, dat$SM2)
write.csv2(table1, file = "table1.csv", row.names = TRUE)

# TABLE S5
table_correlation <-  data.frame(dat.sample$Article_ID, dat.sample$Female, dat.sample$Age, dat.sample$YearofBirth, dat.sample$lag, dat.sample$sample_type2, dat.sample$country2, dat.sample$ethnicity2, dat.sample$measure2)
write.csv2(table_correlation, file ="table_correlation_1.csv", row.names = TRUE)

# ----------------------------------------------------------------------- 