# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# LIFE SATISFACTION AND DOMAIN SATISFACTION: A SYSTEMATIC REVIEW AND META-ANALYSIS 
# (7) SUPPLEMENTAL ANALYSES 

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# SENSITIVITY ANALYSES: DYNAMIC PANEL MODELS (TABLE S13)
# ----------------------------------------------------------------------- 
# -----------------------------------------------------------------------

### LOAD REQUIRED PACKAGES ####################################################

## load metaSEM
if(!require(metaSEM)){install.packages('metaSEM')}
library(metaSEM)
library(readxl)

## load extra functions to read in data
source("http://www.suzannejak.nl/MASEM_functions.R")

### PREPARE DATA ###############################################################

## Read in data 
data.full <- read_excel("Data - Life Satisfaction and Domain Satisfaction.xlsx", na = "NA")
dat <- data.full[which(data.full$`Exclusion criteria` == 0), ]
head(dat)

#Remove outliers
dat <- dat[-c(11, 146, 264, 342, 346),]

dat$UniqueArticle<- as.numeric(dat$`Unique article`)
dat$UniqueSample<- as.numeric(dat$`Unique sample`)
dat$Sample_ID <- as.numeric(dat$`Sample or subsample ID`)

# -----------------------------------------------------------------------
# LIFE SATISFACTION AND RELATIONSHIP SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_2 <- subset(dat, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 2)

# Obtain k and N
length(unique(dat_2$Sample_ID))
dat.sample_2 <- subset(dat_2, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_2[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_2$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

##Dynamic panel model with equality constraints
DPM_2 <- ' 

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

RAM1 <- lavaan2RAM(DPM_2, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM_2 <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM_2, fitIndices = TRUE)

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# LIFE SATISFACTION AND HEALTH SATISFACTION
# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

dat_3 <- subset(dat, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 3)

# Obtain k and N
length(unique(dat_3$Sample_ID))
dat.sample_3 <- subset(dat_3, AuxVar == 1)
sum(dat.sample_3$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_3[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_3$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

##Dynamic panel model with equality constraints
DPM_3 <- ' 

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

RAM1 <- lavaan2RAM(DPM_3, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM_3 <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM_3, fitIndices = TRUE)

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# LIFE SATISFACTION AND JOB SATISFACTION
# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

dat_4 <- subset(dat, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 4)

# Obtain k and N
length(unique(dat_4$Sample_ID))
dat.sample_4 <- subset(dat_4, AuxVar == 1)
sum(dat.sample_4$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_4[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_4$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

##Dynamic panel model with equality constraints
DPM_4 <- ' 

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

RAM1 <- lavaan2RAM(DPM_4, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM_4 <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM_4, fitIndices = TRUE)

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# LIFE SATISFACTION AND FINANCIAL SATISFACTION
# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

dat_5 <- subset(dat, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 5)

# Obtain k and N
length(unique(dat_5$Sample_ID))
dat.sample_5 <- subset(dat_5, AuxVar == 1)
sum(dat.sample_5$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_5[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_5$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

##Dynamic panel model with equality constraints
DPM_5 <- ' 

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

RAM1 <- lavaan2RAM(DPM_5, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM_5 <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM_5, fitIndices = TRUE)

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# LIFE SATISFACTION AND SOCIAL SATISFACTION
# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

dat_6 <- subset(dat, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 6)

# Obtain k and N
length(unique(dat_6$Sample_ID))
dat.sample_6 <- subset(dat_6, AuxVar == 1)
sum(dat.sample_6$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_6[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_6$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

##Dynamic panel model with equality constraints
DPM_6 <- ' 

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

RAM1 <- lavaan2RAM(DPM_6, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM_6 <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM_6, fitIndices = TRUE)

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# LIFE SATISFACTION AND FAMILY SATISFACTION
# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

dat_7 <- subset(dat, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 7)

# Obtain k and N
length(unique(dat_7$Sample_ID))
dat.sample_7 <- subset(dat_7, AuxVar == 1)
sum(dat.sample_7$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_7[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_7$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

##Dynamic panel model with equality constraints
DPM_7 <- ' 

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

RAM1 <- lavaan2RAM(DPM_7, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM_7 <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM_7, fitIndices = TRUE)

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# LIFE SATISFACTION AND LEISURE SATISFACTION
# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

dat_8 <- subset(dat, `Satisfaction Measure (SM) 1` == 1 & `Satisfaction Measure (SM) 2` == 8)

# Obtain k and N
length(unique(dat_8$Sample_ID))
dat.sample_8 <- subset(dat_8, AuxVar == 1)
sum(dat.sample_8$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_8[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_8$N

## View number of studies and total sample size per correlation
pattern.na(cormatrices, show.na=FALSE)
pattern.n(cormatrices, n=n)

## Calculate the sampling covariance matrix of the correlations
my.df <- Cor2DataFrame(cormatrices, n, acov = "weighted")

### SPECIFY MODEL IN LAVAAN SYNTAX ############################################

##Dynamic panel model with equality constraints
DPM_8 <- ' 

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

RAM1 <- lavaan2RAM(DPM_8, obs.variables=varnames)
RAM1
T1 <- create.Tau2(RAM=RAM1, RE.type="Diag", Transform="expLog", RE.startvalues=0.05)
M1 <- create.vechsR(A0=RAM1$A, S0=RAM1$S, F0=RAM1$F)

###FIT MODEL###################################################################

## fit DPM with osmasem
mx.fitDPM_8 <- osmasem(model.name="DPM", Mmatrix=M1, Tmatrix=T1, data=my.df)

## see results
summary(mx.fitDPM_8, fitIndices = TRUE)
