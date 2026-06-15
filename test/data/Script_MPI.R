####################################################################################################################
## Preparation                                                                                                    ##
####################################################################################################################

## Loading packages and reading data 
library(metafor)
library(readr)
library(psych)
library(ggplot2)
library(clubSandwich)
library(robumeta)


MAPeerInf <- read_delim("Data_MPI.csv", ";", escape_double = FALSE, trim_ws = TRUE)
View(MAPeerInf)

## Create datasets for the analyses in subsets (e.g., for different behavioral domains and for consecutive waves only)

MAPeerInfExt <- subset(MAPeerInf, Behav3L == 1)
MAPeerInfInt <- subset(MAPeerInf, Behav3L == 2)
MAPeerInfAc <- subset(MAPeerInf, Behav3L == 3)
MAPeerInfCons <- subset(MAPeerInf, ConsecutiveW == 1)
MAPeerInfSens <- subset(MAPeerInf, N < 9000)
MAPeerInfSCMExcl <- subset(MAPeerInf, SCM == 0)



####################################################################################################################
## Descriptives                                                                                                   ##
####################################################################################################################

## Paper level 
summary(factor(MAPeerInf$PaperLevel))
MAPeerInfManL <- subset(MAPeerInf, PaperLevel == 1)
View(MAPeerInfManL)

    #Descriptive stats at the paper level

    #Publication year
    summary(MAPeerInfManL$PubYear)

    #Publication type (0=Peer-reviewed journal article; 1=Dissertation)
    summary(factor(MAPeerInfManL$PubType))
    
    #Time lag between consecutive waves (in months)
    summary(MAPeerInfManL$TimeLagM)
    summary(factor(MAPeerInfManL$TimeLagM))
    sd(MAPeerInfManL$TimeLagM, na.rm = TRUE)
    
    
## Study level 
summary(factor(MAPeerInf$StudyLevel))
MAPeerInfStudyL <- subset(MAPeerInf, StudyLevel == 1)
View(MAPeerInfStudyL)
    
    #Descriptive stats at the study level
    
    #Country (two-letter country codes International Organization for Standardization)
    summary(factor(MAPeerInfStudyL$Country))

    #Continent (1=North America; 2=Europe, 3=Asia)
    summary(factor(MAPeerInfStudyL$Continent))
    
    #Sample size 
    summary(MAPeerInfStudyL$N)
    sum(MAPeerInfStudyL$N)
    
    #Percentage girls
    summary(MAPeerInfStudyL$PGirlsDescr)
    sd(MAPeerInfStudyL$PGirlsDescr, na.rm = TRUE)
    
    #Age baseline
    summary(MAPeerInfStudyL$AgeDescr)
    sd(MAPeerInfStudyL$AgeDescr, na.rm = TRUE)
    
    #Number of effect sizes per each study
    summary(MAPeerInfStudyL$NES)
    sd(MAPeerInfStudyL$NES)
 
    #Peer relationhsip type (0= Close friend; 1=Multiple friends)
    summary(factor(MAPeerInfStudyL$PeerType))
    
    #Peer context (1=Classroom; 2=Grade; 3=School; 4=Not limited to school)
    summary(factor(MAPeerInfStudyL$PeerContext))
       
    #Social Cognitive Map studies (0=Sociometric nomination; 1=Social Cognitive Map)
    summary(factor(MAPeerInfStudyL$SCM))
    

## Descriptive statistics at the effect size level
summary(MAPeerInf$CLES)
summary(MAPeerInfCons$CLES)
    
    #Behavior (1=Externalizing; 2=Internalizing; 3=Academic)
    summary(factor(MAPeerInf$Behav3L))
    
    #Peer context (1=Classroom; 2=Grade; 3=School; 4=Not limited to school)
    summary(factor(MAPeerInf$PeerContext))
    
    #Peer relationship type (0= Close friend; 1=Multiple friends)
    summary(factor(MAPeerInf$PeerType))
    
    #Publication type (0=Peer-reviewed journal article; 1=Dissertation)
    summary(factor(MAPeerInf$PubType))
    
    #Continent (1=North America; 2=Europe, 3=Asia)
    summary(factor(MAPeerInf$Continent))
    
    #Ethnicity (0= >75% majority; 1=Mixed)
    summary(factor(MAPeerInf$Ethnicity))
   
    #Report type (1 =Self-report; 2=Teacher report; 3=Peer report; 4=School records; 5=Multi-reporter)
    summary(factor(MAPeerInf$ReportType))
      
    #Social Cognitive Map studies (0=Sociometric nomination; 1=Social Cognitive Map)
    summary(factor(MAPeerInf$SCM))
    

    #Descriptive statistics behaviors at the effect size level

      #Externalizing (1=Aggression; 2=Problem behavior; 3=Substance use)
      summary(factor(MAPeerInf$Externalizing))
      #Internalizing (0=Depression; 1=Other internalizing)
      summary(factor(MAPeerInf$Internalizing))
      #Academic (0=Acheievement; 1=Engagement/motivation)
      summary(factor(MAPeerInf$Academic))
    
      
    
####################################################################################################################
## Mean cross-lagged effect size                                                                                  ##
####################################################################################################################

## Mean ES all data
overallCL <- rma.mv(CLES, CLVar, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
overallCL
#Apply RVE correction
coef_test(overallCL, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(overallCL, vcov="CR2",level = 0.95, test = "Satterthwaite")


## Mean ES data for consecutive waves only
summary(MAPeerInfCons$CLES)
overallCLCons <- rma.mv(CLES, CLVar, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
overallCLCons
#Apply RVE correction
coef_test(overallCLCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(overallCLCons, vcov="CR2",level = 0.95, test = "Satterthwaite")


##Mean ES without Social Cognitive Map studies
overallCLSCMExcl <- rma.mv(CLES, CLVar, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
overallCLSCMExcl
#Apply RVE correction
coef_test(overallCLSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(overallCLSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")



####################################################################################################################
## Tests of heterogeneity effect sizes                                                                            ##
####################################################################################################################

## Heterogeneity ESID
NoESVar <- rma.mv(CLES, CLVar, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID),sigma2=c(0,NA,NA), tdist=TRUE, data=MAPeerInf)
fitstats(overallCL)
fitstats(NoESVar)
anova(overallCL,NoESVar)

## Heterogeneity WaveID
NoWaveVar <- rma.mv(CLES, CLVar, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID),sigma2=c(NA,0,NA), tdist=TRUE, data=MAPeerInf)
anova(overallCL,NoWaveVar)

## Heterogeneity idES
NoStudyVar <- rma.mv(CLES, CLVar, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID),sigma2=c(NA,NA,0), tdist=TRUE, data=MAPeerInf)
anova(overallCL,NoStudyVar)



####################################################################################################################
## Amount of variance on the different levels                                                                     ##
####################################################################################################################

#Median Sampling Variance (level 1)
median(MAPeerInf$CLVar, na.rm = TRUE)
#Within-study within-wave variance (level2)
overallCL$sigma2[1]
#Within-study between-wave variance (level 3)
overallCL$sigma2[2]
#Between-study variance (level 4)
overallCL$sigma2[3]

TotalVariance <- median(MAPeerInf$CLVar, na.rm = TRUE) + overallCL$sigma2[1] + overallCL$sigma2[2] + overallCL$sigma2[3]
TotalVariance

PercV1 <- (median(MAPeerInf$CLVar, na.rm = TRUE) * 100) / TotalVariance
PercV2 <- (overallCL$sigma2[1] * 100) / TotalVariance
PercV3 <- (overallCL$sigma2[2] * 100) / TotalVariance
PercV4 <- (overallCL$sigma2[3] * 100) / TotalVariance
PercV1
PercV2
PercV3
PercV4



####################################################################################################################
## Moderators (Main study moderators)                                                                             ##
####################################################################################################################

## Type of behavior: overall analyses (1=Externalizing; 2=Internalizing; 3=Academic)

Behav3L<- rma.mv(CLES, CLVar, mods=~ factor (Behav3L), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
Behav3L
#Apply RVE correction
coef_test(Behav3L, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(Behav3L, vcov="CR2",level = 0.95, test = "Satterthwaite")


#Without intercept to see estimates for each category
Behav3LNoInt <- rma.mv(CLES, CLVar, mods=~ factor (Behav3L)-1, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
Behav3LNoInt
#Apply RVE correction
coef_test(Behav3LNoInt, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(Behav3LNoInt, vcov="CR2",level = 0.95, test = "Satterthwaite")


#For consecutive waves only
Behav3LCons <- rma.mv(CLES, CLVar, mods=~ factor (Behav3L), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
Behav3LCons
#Apply RVE correction
coef_test(Behav3LCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(Behav3LCons, vcov="CR2",level = 0.95, test = "Satterthwaite")


#Without Social Cognitive Map studies
Behav3LSCMExcl<- rma.mv(CLES, CLVar, mods=~ factor (Behav3L), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
Behav3LSCMExcl
#Apply RVE correction
coef_test(Behav3LSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(Behav3LSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")



    ## Externalizing domain subset (1=Aggression; 2=Problem behavior; 3=Substance use)
    Externalizing<- rma.mv(CLES, CLVar, mods=~ factor (Externalizing), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
    Externalizing
    #Apply RVE correction
    coef_test(Externalizing, vcov = "CR2", cluster = MAPeerInf$StudyID)
    #Get the 95% CIs
    conf_int(Externalizing, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    #Without intercept to see estimates for each category
    ExternalizingNoint<- rma.mv(CLES, CLVar, mods=~ factor (Externalizing)-1, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
    ExternalizingNoint
    #Apply RVE correction
    coef_test(ExternalizingNoint, vcov = "CR2", cluster = MAPeerInf$StudyID)
    #Get the 95% CIs
    conf_int(ExternalizingNoint, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    #For consecutive waves only
    ExternalizingCons<- rma.mv(CLES, CLVar, mods=~ factor (Externalizing), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
    ExternalizingCons
    #Apply RVE correction
    coef_test(ExternalizingCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
    #Get the 95% CIs
    conf_int(ExternalizingCons, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    #Without Social Cognitive Map studies
    ExternalizingSCMExcl<- rma.mv(CLES, CLVar, mods=~ factor (Externalizing), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
    ExternalizingSCMExcl
    #Apply RVE correction
    coef_test(ExternalizingSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
    #Get the 95% CIs
    conf_int(Externalizing, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    
    ## Internalizing domain subset (0=Depression; 1=Other internalizing)
    Internalizing<- rma.mv(CLES, CLVar, mods=~ factor (Internalizing), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
    Internalizing
    #Apply RVE correction
    coef_test(Internalizing, vcov = "CR2", cluster = MAPeerInf$StudyID)
    #Get the 95% CIs
    conf_int(Internalizing, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    #Without intercept to see estimates for each category
    InternalizingNoInt <- rma.mv(CLES, CLVar, mods=~ factor (Internalizing)-1, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
    InternalizingNoInt
    #Apply RVE correction
    coef_test(InternalizingNoInt, vcov = "CR2", cluster = MAPeerInf$StudyID)
    #Get the 95% CIs
    conf_int(InternalizingNoInt, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    #For consecutive waves only
    InternalizingCons<- rma.mv(CLES, CLVar, mods=~ factor (Internalizing), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
    InternalizingCons
    #Apply RVE correction
    coef_test(InternalizingCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
    #Get the 95% CIs
    conf_int(InternalizingCons, vcov="CR2",level = 0.95, test = "Satterthwaite")

    
    ## Academic domain subset (0=Acheievement; 1=Engagement/motivation)
    Academic<- rma.mv(CLES, CLVar, mods=~ factor (Academic), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
    Academic
    #Apply RVE correction
    coef_test(Academic, vcov = "CR2", cluster = MAPeerInf$StudyID)
    #Get the 95% CIs
    conf_int(Academic, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    #Without intercept to see estimates for each category
    AcademicNoInt<- rma.mv(CLES, CLVar, mods=~ factor (Academic)-1, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
    AcademicNoInt
    #Apply RVE correction
    coef_test(AcademicNoInt, vcov = "CR2", cluster = MAPeerInf$StudyID)
    #Get the 95% CIs
    conf_int(AcademicNoInt, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    #For consecutive waves only
    AcademicCons<- rma.mv(CLES, CLVar, mods=~ factor (Academic), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
    AcademicCons
    #Apply RVE correction
    coef_test(AcademicCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
    #Get the 95% CIs
    conf_int(AcademicCons, vcov="CR2",level = 0.95, test = "Satterthwaite")

    #Without Social Cognitive Map studies
    AcademicSCMExcl<- rma.mv(CLES, CLVar, mods=~ factor (Academic), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
    AcademicSCMExcl
    #Apply RVE correction
    coef_test(AcademicSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
    #Get the 95% CIs
    conf_int(AcademicSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")

    
    
##Peer relationship type (0= Close friend; 1=Multiple friends)
    
PeerType <- rma.mv(CLES, CLVar, mods=~ factor (PeerType), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
PeerType
#Apply RVE correction
coef_test(PeerType, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(PeerType, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
#Without intercept to see estimates for each category 
PeerTypeNoInt <- rma.mv(CLES, CLVar, mods=~ factor (PeerType)-1, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
PeerTypeNoInt
#Apply RVE correction
coef_test(PeerTypeNoInt, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(PeerTypeNoInt, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
#For consecutive waves only 
PeerTypeCons <- rma.mv(CLES, CLVar, mods=~ factor (PeerType), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
PeerTypeCons
#Apply RVE correction
coef_test(PeerTypeCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(PeerTypeCons, vcov="CR2",level = 0.95, test = "Satterthwaite")
 
#Without Social Cognitive Map studies
PeerTypeSCMExcl <- rma.mv(CLES, CLVar, mods=~ factor (PeerType), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
PeerTypeSCMExcl
#Apply RVE correction
coef_test(PeerTypeSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(PeerTypeSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")   
    


##Peer Context (1=Classroom; 2=Grade; 3=School; 4=Not limited to school)

PeerContext <- rma.mv(CLES, CLVar, mods=~ factor (PeerContext), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
PeerContext
#Apply RVE correction
coef_test(PeerContext, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(PeerContext, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    #Use this to change reference category of Peer Context for postdoc comparisons
    MAPeerInf$PeerContext <- relevel(factor(MAPeerInf$PeerContext), ref="2")

#Without intercept to see estimates for each category 
PeerContextNoInt <- rma.mv(CLES, CLVar, mods=~ factor (PeerContext)-1, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
PeerContextNoInt
#Apply RVE correction
coef_test(PeerContextNoInt, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(PeerContextNoInt, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
#For consecutive waves only 
PeerContextCons <- rma.mv(CLES, CLVar, mods=~ factor (PeerContext), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
PeerContextCons
#Apply RVE correction
coef_test(PeerContextCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(PeerContextCons, vcov="CR2",level = 0.95, test = "Satterthwaite")    
   
    #Use this to change reference category of Peer Context for postdoc comparisons
    MAPeerInfCons$PeerContext <- relevel(factor(MAPeerInfCons$PeerContext), ref="2")
    
#Without Social Cognitive Map studies
PeerContextSCMExcl <- rma.mv(CLES, CLVar, mods=~ factor (PeerContext), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
PeerContextSCMExcl
#Apply RVE correction
coef_test(PeerContextSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(PeerContextSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")   
    
    #Use this to change reference category of Peer Context for postdoc comparisons
    MAPeerInfSCMExcl$PeerContext <- relevel(factor(MAPeerInfSCMExcl$PeerContext), ref="2")
  
    
    
## Mean age at wave of ES calculation

# Linear effect
AgeWave <- rma.mv(CLES, CLVar, mods=~ AgeWave, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
AgeWave
#Apply RVE correction
coef_test(AgeWave, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(AgeWave, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
#For consecutive waves only
AgeWaveCons <- rma.mv(CLES, CLVar, mods=~ AgeWave, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
AgeWaveCons
#Apply RVE correction
coef_test(AgeWaveCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(AgeWaveCons, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
#Without Social Cognitive Map studies
AgeWaveSCMExcl <- rma.mv(CLES, CLVar, mods=~ AgeWave, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
AgeWaveSCMExcl
#Apply RVE correction
coef_test(AgeWaveSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(AgeWaveSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    
# Quadratic effect
MAPeerInf$AgeWaveSq <- MAPeerInf$AgeWave^2
AgeWaveSq <- rma.mv(CLES, CLVar, mods=~ AgeWave + AgeWaveSq, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
AgeWaveSq
#Apply RVE correction
coef_test(AgeWaveSq, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(AgeWaveSq, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
#For consecutive waves only
MAPeerInfCons$AgeWaveSq <- MAPeerInfCons$AgeWave^2
AgeWaveSqCons <- rma.mv(CLES, CLVar, mods=~ AgeWave + AgeWaveSq, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
AgeWaveSqCons
#Apply RVE correction
coef_test(AgeWaveSqCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(AgeWaveSqCons, vcov="CR2",level = 0.95, test = "Satterthwaite")
   
#Without Social Cognitive Map studies
MAPeerInfSCMExcl$AgeWaveSq <- MAPeerInfSCMExcl$AgeWave^2
AgeWaveSqSCMExcl <- rma.mv(CLES, CLVar, mods=~ AgeWave + AgeWaveSq, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
AgeWaveSqSCMExcl
#Apply RVE correction
coef_test(AgeWaveSqSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(AgeWaveSqSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
    
    
## TimeLag between assessments (in years)

#Center TimeLag using weighted mean
weighted.mean(MAPeerInf$TimeLagY, MAPeerInf$CLVar, na.rm = TRUE)
MAPeerInf$TimeLagYWC <- MAPeerInf$TimeLagY-1.703539


#Test model including both linear and quadratic terms (see Lag-as-Moderator Meta-Analysis framework, Card, 2019)
MAPeerInf$TimeLagSqYWC <-MAPeerInf$TimeLagYWC^2
TimeLagSqYWC<- rma.mv(CLES, CLVar, mods=~ TimeLagYWC+TimeLagSqYWC, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
TimeLagSqYWC
#Apply RVE correction
coef_test(TimeLagSqYWC, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(TimeLagSqYWC, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Without Social Cognitive Map studies
#Center TimeLag using weighted mean
weighted.mean(MAPeerInfSCMExcl$TimeLagY, MAPeerInfSCMExcl$CLVar, na.rm = TRUE)
MAPeerInfSCMExcl$TimeLagYWC <- MAPeerInfSCMExcl$TimeLagY-1.75195

#Test model including both linear and quadratic terms (see Lag-as-Moderator Meta-Analysis framework, Card, 2019)
MAPeerInfSCMExcl$TimeLagSqYWC <- MAPeerInfSCMExcl$TimeLagYWC^2
TimeLagSqYSCMExcl<- rma.mv(CLES, CLVar, mods=~ TimeLagYWC + TimeLagSqYWC, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
TimeLagSqYSCMExcl
#Apply RVE correction
coef_test(TimeLagSqYSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(TimeLagSqYSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")
    


####################################################################################################################
## Moderators (other moderators)                                                                                  ##
####################################################################################################################
  
## Publication type (0=Peer-reviewed journal article; 1=Dissertation)

PubType <- rma.mv(CLES, CLVar, mods=~ factor(PubType),  random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
PubType
#Apply RVE correction
coef_test(PubType, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(PubType, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Without intercept to see estimates for each category  
PubTypeNoInt <- rma.mv(CLES, CLVar, mods=~ factor (PubType)-1, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
PubTypeNoInt 
#Apply RVE correction
coef_test(PubTypeNoInt, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(PubTypeNoInt, vcov="CR2",level = 0.95, test = "Satterthwaite")

#For consecutive waves only    
PubTypeCons <- rma.mv(CLES, CLVar, mods=~ factor(PubType),  random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
PubTypeCons
#Apply RVE correction
coef_test(PubTypeCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(PubTypeCons, vcov="CR2",level = 0.95, test = "Satterthwaite")
    
#Without Social Cognitive Map studies
PubTypeSCMExcl <- rma.mv(CLES, CLVar, mods=~ factor(PubType),  random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
PubTypeSCMExcl
#Apply RVE correction
coef_test(PubTypeSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(PubTypeSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")



## Publication year

PubYear <- rma.mv(CLES, CLVar, mods=~ PubYear, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
PubYear
#Apply RVE correction
coef_test(PubYear, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(PubYear, vcov="CR2",level = 0.95, test = "Satterthwaite")

#For consecutive waves only  
PubYearCons <- rma.mv(CLES, CLVar, mods=~ PubYear, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
PubYearCons
#Apply RVE correction
coef_test(PubTypeCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(PubYearCons, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Without Social Cognitive Map studies
PubYearSCMExcl <- rma.mv(CLES, CLVar, mods=~ PubYear, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
PubYearSCMExcl
#Apply RVE correction
coef_test(PubYearSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(PubYearSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")



## Continent (1=North America; 2=Europe, 3=Asia)

Continent <- rma.mv(CLES, CLVar, mods=~ factor (Continent), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
Continent
#Apply RVE correction
coef_test(Continent, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(Continent, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Without intercept to see estimates for each category  
ContinentNoInt <- rma.mv(CLES, CLVar, mods=~ factor (Continent)-1, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
ContinentNoInt
#Apply RVE correction
coef_test(ContinentNoInt, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(ContinentNoInt, vcov="CR2",level = 0.95, test = "Satterthwaite")

#For consecutive waves only  
ContinentCons <- rma.mv(CLES, CLVar, mods=~ factor (Continent), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
ContinentCons
#Apply RVE correction
coef_test(ContinentCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(ContinentCons, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Without Social Cognitive Map studies
ContinentSCMExcl <- rma.mv(CLES, CLVar, mods=~ factor (Continent), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
ContinentSCMExcl
#Apply RVE correction
coef_test(ContinentSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(ContinentSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")



## Gender (percentage girls)

PGirls <- rma.mv(CLES, CLVar, mods=~ PGirls, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
PGirls
#Apply RVE correction
coef_test(PGirls, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(PGirls, vcov="CR2",level = 0.95, test = "Satterthwaite")

#For consecutive waves only 
PGirlsCons <- rma.mv(CLES, CLVar, mods=~ PGirls, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
PGirlsCons
#Apply RVE correction
coef_test(PGirlsCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(PGirlsCons, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Without Social Cognitive Map studies
PGirlsSCMExcl <- rma.mv(CLES, CLVar, mods=~ PGirls, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
PGirlsSCMExcl
#Apply RVE correction
coef_test(PGirlsSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(PGirlsSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")



## Ethnicity (0= >75% majority; 1=Mixed)

Ethnicity <- rma.mv(CLES, CLVar, mods=~ factor (Ethnicity), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
Ethnicity
#Apply RVE correction
coef_test(Ethnicity, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(Ethnicity, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Without intercept to see estimates for each category 
EthnicityNoInt <- rma.mv(CLES, CLVar, mods=~ factor (Ethnicity)-1, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
EthnicityNoInt
#Apply RVE correction
coef_test(EthnicityNoInt, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(EthnicityNoInt, vcov="CR2",level = 0.95, test = "Satterthwaite")

#For consecutive waves only 
EthnicityCons <- rma.mv(CLES, CLVar, mods=~ factor (Ethnicity), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
EthnicityCons
#Apply RVE correction
coef_test(EthnicityCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(EthnicityCons, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Without Social Cognitive Map studies
EthnicitySCMExcl <- rma.mv(CLES, CLVar, mods=~ factor (Ethnicity), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
EthnicitySCMExcl
#Apply RVE correction
coef_test(EthnicitySCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(EthnicitySCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")

      ##Additional ethnicity moderation 

      #Percentage White participants
      White<- rma.mv(CLES, CLVar, mods=~ White, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
      White
      #Apply RVE correction
      coef_test(White, vcov = "CR2", cluster = MAPeerInf$StudyID)
      #Get the 95% CIs
      conf_int(White, vcov="CR2",level = 0.95, test = "Satterthwaite")
      
      #Without Social Cognitive Map studies
      WhiteSCMExcl <- rma.mv(CLES, CLVar, mods=~ White, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
      WhiteSCMExcl
      #Apply RVE correction
      coef_test(WhiteSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
      #Get the 95% CIs
      conf_int(WhiteSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")
      
      #Percentage African American participants (in U.S. samples only)
      Black<- rma.mv(CLES, CLVar, mods=~ Black, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
      Black
      #Apply RVE correction
      coef_test(Black, vcov = "CR2", cluster = MAPeerInf$StudyID)
      #Get the 95% CIs
      conf_int(Black, vcov="CR2",level = 0.95, test = "Satterthwaite")
      
      #Without Social Cognitive Map studies
      BlackSCMExcl <- rma.mv(CLES, CLVar, mods=~ Black, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
      BlackSCMExcl
      #Apply RVE correction
      coef_test(BlackSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
      #Get the 95% CIs
      conf_int(BlackSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")
      
      #Proportion Latinx/Hispanic participants (in U.S. samples only)
      Hispanic<- rma.mv(CLES, CLVar, mods=~ Hispanic, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
      Hispanic
      #Apply RVE correction
      coef_test(Hispanic, vcov = "CR2", cluster = MAPeerInf$StudyID)
      #Get the 95% CIs
      conf_int(Hispanic, vcov="CR2",level = 0.95, test = "Satterthwaite")
      
      #Without Social Cognitive Map studies
      HispanicSCMExcl <- rma.mv(CLES, CLVar, mods=~ Hispanic, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
      HispanicSCMExcl
      #Apply RVE correction
      coef_test(HispanicSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
      #Get the 95% CIs
      conf_int(HispanicSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")
      
      #Percentage Asian American participants (in U.S. samples only)
      Asian<- rma.mv(CLES, CLVar, mods=~ Asian, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
      Asian
      #Apply RVE correction
      coef_test(Asian, vcov = "CR2", cluster = MAPeerInf$StudyID)
      #Get the 95% CIs
      conf_int(Asian, vcov="CR2",level = 0.95, test = "Satterthwaite")

      #Without Social Cognitive Map studies
      AsianSCMExcl <- rma.mv(CLES, CLVar, mods=~ Asian, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
      AsianSCMExcl
      #Apply RVE correction
      coef_test(AsianSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
      #Get the 95% CIs
      conf_int(AsianSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")
      
      
## Report type (1 =Self-report; 2=Teacher report; 3=Peer report; 4=School records; 5=Multi-reporter)

ReportType <- rma.mv(CLES, CLVar, mods=~ factor (ReportType), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
ReportType
#Apply RVE correction
coef_test(ReportType, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(ReportType, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Without intercept to see estimates for each category 
ReportTypeNoInt <- rma.mv(CLES, CLVar, mods=~ factor (ReportType)-1, random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
ReportTypeNoInt
#Apply RVE correction
coef_test(ReportTypeNoInt, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(ReportTypeNoInt, vcov="CR2",level = 0.95, test = "Satterthwaite")

#For consecutive waves only 
ReportTypeCons <- rma.mv(CLES, CLVar, mods=~ factor (ReportType), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
ReportTypeCons
#Apply RVE correction
coef_test(ReportTypeCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(ReportTypeCons, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Without Social Cognitive Map studies
ReportTypeSCMExcl <- rma.mv(CLES, CLVar, mods=~ factor (ReportType), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSCMExcl)
ReportTypeSCMExcl
#Apply RVE correction
coef_test(ReportTypeSCMExcl, vcov = "CR2", cluster = MAPeerInfSCMExcl$StudyID)
#Get the 95% CIs
conf_int(ReportTypeSCMExcl, vcov="CR2",level = 0.95, test = "Satterthwaite")



####################################################################################################################
## Multivariate Model (including multiple moderators)                                                             ##
####################################################################################################################

## Model with five main moderators (behavior, peer type, peer context, age, time-lag [linear and quadratic trend])

#Center TimeLag using weighted mean (note that this weighted mean was calculated only using effect sizes with available data on all 5 moderators)
MAPeerInf$TimeLagYWC <- MAPeerInf$TimeLagY-1.639

# Test model including both linear and quadratic terms (see Lag-as-Moderator Meta-Analysis framework, Card, 2019)
MAPeerInf$TimeLagSqYWC <-MAPeerInf$TimeLagYWC^2
AgeTLagSqBehPeerCPeerT <- rma.mv(CLES, CLVar, mods=~ AgeWave + TimeLagYWC + TimeLagSqYWC + factor (PeerContext)+factor (PeerType)+ factor (Behav3L), random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
AgeTLagSqBehPeerCPeerT
#Apply RVE correction
coef_test(AgeTLagSqBehPeerCPeerT, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(AgeTLagSqBehPeerCPeerT, vcov="CR2",level = 0.95, test = "Satterthwaite")

    #Use this to change reference category of Peer Context for postdoc comparisons
    MAPeerInf$PeerContext <- relevel(factor(MAPeerInf$PeerContext), ref="2")

####################################################################################################################
## Publication bias analyses                                                                                      ##
####################################################################################################################

##Inverse Variance Moderation 

MAPeerInf$InvVar <- 1 / MAPeerInf$CLVar
InvVarOverall <- rma.mv(CLES, CLVar, mods=~ InvVar,  random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInf)
InvVarOverall
#Apply RVE correction
coef_test(InvVarOverall, vcov = "CR2", cluster = MAPeerInf$StudyID)
#Get the 95% CIs
conf_int(InvVarOverall, vcov="CR2",level = 0.95, test = "Satterthwaite")

#Sensitivity analyses (N<9000)
MAPeerInfSens$InvVar <- 1 / MAPeerInfSens$CLVar
InvVarOverallSens <- rma.mv(CLES, CLVar, mods=~ InvVar,  random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfSens)
InvVarOverallSens
#Apply RVE correction
coef_test(InvVarOverallSens, vcov = "CR2", cluster = MAPeerInfSens$StudyID)
#Get the 95% CIs
conf_int(InvVarOverallSens, vcov="CR2",level = 0.95, test = "Satterthwaite")

#For consecutive waves only 
MAPeerInfCons$InvVar <- 1 / MAPeerInfCons$CLVar
InvVarCons <- rma.mv(CLES, CLVar, mods=~ InvVar,  random = list(~1 | ESID, ~1 | WaveID, ~1 | StudyID), tdist=TRUE, data=MAPeerInfCons)
InvVarCons
#Apply RVE correction
coef_test(InvVarCons, vcov = "CR2", cluster = MAPeerInfCons$StudyID)
#Get the 95% CIs
conf_int(InvVarCons, vcov="CR2",level = 0.95, test = "Satterthwaite")


## Funnel plots (click on 'Export' and 'save as image' to download plots + adapt the size of the figure)

#For all effect sizes (see Figure 6, panel A)
funnel(overallCL,  yaxis="vinv", xlab = "Effect size")
#For consecutive waves only (see Figure 6, panel B)
funnel(overallCLCons,  yaxis="vinv", xlab = "Effect size")



####################################################################################################################
## Additional plots and figures                                                                                                  
####################################################################################################################


## Forest plot for all effect sizes (see Figure 3A)

forest(overallCL,
       xlim=c(-1,1),        ### adjust horizontal plot region limits
       order="obs",             ### order by size of yi
       slab=NA, annotate=FALSE, ### remove study labels and annotations
       efac=0,                  ### remove vertical bars at end of CIs
       col="gray40",            ### change color of points/CIs
       psize=3,                 ### increase point size
       cex.lab=1, cex.axis=1,
       xlab="Estimated cross-lagged effects",
       lty=c("solid","blank"))
addpoly(overallCL, mlab="",annotate=FALSE, cex=2, cex.axis=0.40)
text(.35, .35, "Mean estimate", pos=1, offset=0.17, cex=1)


##Forest plot for consecutive waves only (see Figure 3B)

forest(overallCLCons,
       xlim=c(-1,1),        ### adjust horizontal plot region limits
       order="obs",             ### order by size of yi
       slab=NA, annotate=FALSE, ### remove study labels and annotations
       efac=0,                  ### remove vertical bars at end of CIs
       col="gray40",            ### change color of points/CIs
       psize=2,                 ### increase point size
       cex.lab=1, cex.axis=1,
       xlab="Estimated cross-lagged effects",
       lty=c("solid","blank"))
addpoly(overallCLCons, mlab="",annotate=FALSE, cex=2, cex.axis=0.40)
text(.35, .35, "Mean estimate", pos=1, offset=0.17, cex=1)



#Plot effect of age on effect sizes (see Figure 4)

apatheme=theme_bw()+
  theme(panel.grid.major=element_blank(),
        panel.grid.minor=element_blank(),
        panel.border=element_blank(),
        axis.line=element_line(),
        text=element_text(family='Calibri',size=12), 
        legend.title=element_blank())


Data <- read_delim("Data_MPI.csv",";", escape_double = FALSE, trim_ws = TRUE)
fig = ggplot(Data, aes(x=AgeWave, y=CLES, size=1/CLVar)) +
  geom_point(aes(color=factor(Behavior)))+
  labs(x='Age at Baseline', y='Effect Size') + 
  scale_size_continuous(guide = FALSE)+
  geom_smooth(method=lm,formula=y~x, colour="black")+
  scale_linetype_manual(values=c('solid'),
                        breaks=c('DDD'), 
                        name='Simple\nSlope')+
  apatheme
fig
fig+scale_x_continuous(breaks = c(4,6,8,10,12,14,16,18))+
  theme(legend.position = c(0.25, 0.9))+
  scale_color_manual(labels = c("Externalizing behaviors", "Internalizing behaviors","Academic behaviors","Other behaviors"), values = c("red1","dodgerblue1","green4","grey39"))



##Plot effect of time lag on effect sizes (see Figure 5)


Data <- read_delim("Data_MPI_Res.csv", ";", escape_double = FALSE, trim_ws = TRUE)
fig = ggplot(Data, aes(x=TimeLagY, y=CLES, size=1/CLVar)) +
  geom_point(aes(color=factor(Behavior)))+
  labs(x='Years between Consecutive Assessments', y='Effect Size')+
  scale_size_continuous(guide = FALSE)+
  geom_smooth(method=lm,formula=y~x+I(x^2), colour="black")+
  scale_linetype_manual(values=c('solid'),
                        breaks=c('DDD'), 
                        name='Simple\nSlope')+
  apatheme
fig
fig+scale_x_continuous(breaks = c(0,1,2,3,4,5,6,7,8))+
  theme(legend.position = c(0.8, 0.9))+
  scale_color_manual(labels = c("Externalizing behaviors", "Internalizing behaviors","Academic behaviors","Other behaviors"), values = c("red1","dodgerblue1","green4","grey39"))


