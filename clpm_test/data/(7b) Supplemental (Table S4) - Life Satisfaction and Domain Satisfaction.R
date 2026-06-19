# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# LIFE SATISFACTION AND DOMAIN SATISFACTION: A SYSTEMATIC REVIEW AND META-ANALYSIS 
# (7) SUPPLEMENTAL ANALYSES 

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# -----------------------------------------------------------------------
# DYNAMIC PANEL MODELS: TWO DOMAIN SATISFACTIONS (TABLE S4)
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

dat$UniqueArticle<- as.numeric(dat$`Unique article`)
dat$UniqueSample<- as.numeric(dat$`Unique sample`)
dat$Sample_ID <- as.numeric(dat$`Sample or subsample ID`)

# -----------------------------------------------------------------------
# RELATIONSHIP SATISFACTION
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# RELATIONSHIP SATISFACTION AND HEALTH SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_23 <- subset(dat, `Satisfaction Measure (SM) 1` == 2 & `Satisfaction Measure (SM) 2` == 3)

# Obtain k and N
length(unique(dat_23$Sample_ID))
dat.sample_2 <- subset(dat_23, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_23[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_23$N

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
# RELATIONSHIP SATISFACTION AND JOB SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_24 <- subset(dat, `Satisfaction Measure (SM) 1` == 2 & `Satisfaction Measure (SM) 2` == 4)

# Obtain k and N
length(unique(dat_24$Sample_ID))
dat.sample_2 <- subset(dat_24, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_24[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_24$N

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
# RELATIONSHIP SATISFACTION AND FINANCIAL SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_25 <- subset(dat, `Satisfaction Measure (SM) 1` == 2 & `Satisfaction Measure (SM) 2` == 5)

# Obtain k and N
length(unique(dat_25$Sample_ID))
dat.sample_2 <- subset(dat_25, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_25[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_25$N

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
# RELATIONSHIP SATISFACTION AND SOCIAL SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_26 <- subset(dat, `Satisfaction Measure (SM) 1` == 2 & `Satisfaction Measure (SM) 2` == 6)

# Obtain k and N
length(unique(dat_26$Sample_ID))
dat.sample_2 <- subset(dat_26, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_26[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_26$N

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
# RELATIONSHIP SATISFACTION AND FAMILY SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_28 <- subset(dat, `Satisfaction Measure (SM) 1` == 2 & `Satisfaction Measure (SM) 2` == 7)

# Obtain k and N
length(unique(dat_28$Sample_ID))
dat.sample_2 <- subset(dat_28, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_28[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_28$N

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
# RELATIONSHIP SATISFACTION AND LEISURE SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_28 <- subset(dat, `Satisfaction Measure (SM) 1` == 2 & `Satisfaction Measure (SM) 2` == 8)

# Obtain k and N
length(unique(dat_28$Sample_ID))
dat.sample_2 <- subset(dat_28, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_28[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_28$N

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
# HEALTH SATISFACTION
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# HEALTH SATISFACTION AND JOB SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_34 <- subset(dat, `Satisfaction Measure (SM) 1` == 3 & `Satisfaction Measure (SM) 2` == 4)

# Obtain k and N
length(unique(dat_34$Sample_ID))
dat.sample_2 <- subset(dat_34, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_34[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_34$N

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
# HEALTH SATISFACTION AND FINANCIAL SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_35 <- subset(dat, `Satisfaction Measure (SM) 1` == 3 & `Satisfaction Measure (SM) 2` == 5)

# Obtain k and N
length(unique(dat_35$Sample_ID))
dat.sample_2 <- subset(dat_35, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_35[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_35$N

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
# HEALTH SATISFACTION AND SOCIAL SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_36 <- subset(dat, `Satisfaction Measure (SM) 1` == 3 & `Satisfaction Measure (SM) 2` == 6)

# Obtain k and N
length(unique(dat_36$Sample_ID))
dat.sample_2 <- subset(dat_36, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_36[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_36$N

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
# HEALTH SATISFACTION AND FAMILY SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_37 <- subset(dat, `Satisfaction Measure (SM) 1` == 3 & `Satisfaction Measure (SM) 2` == 7)

# Obtain k and N
length(unique(dat_37$Sample_ID))
dat.sample_2 <- subset(dat_37, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_37[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_37$N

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
# HEALTH SATISFACTION AND LEISURE SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_38 <- subset(dat, `Satisfaction Measure (SM) 1` == 3 & `Satisfaction Measure (SM) 2` == 8)

# Obtain k and N
length(unique(dat_38$Sample_ID))
dat.sample_2 <- subset(dat_38, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_38[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_38$N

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
# JOB SATISFACTION
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# JOB SATISFACTION AND FINANCIAL SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_45 <- subset(dat, `Satisfaction Measure (SM) 1` == 4 & `Satisfaction Measure (SM) 2` == 5)

# Obtain k and N
length(unique(dat_45$Sample_ID))
dat.sample_2 <- subset(dat_45, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_45[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_45$N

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
# JOB SATISFACTION AND SOCIAL SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_46 <- subset(dat, `Satisfaction Measure (SM) 1` == 4 & `Satisfaction Measure (SM) 2` == 6)

# Obtain k and N
length(unique(dat_46$Sample_ID))
dat.sample_2 <- subset(dat_46, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_46[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_46$N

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
# JOB SATISFACTION AND FAMILY SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_47 <- subset(dat, `Satisfaction Measure (SM) 1` == 4 & `Satisfaction Measure (SM) 2` == 7)

# Obtain k and N
length(unique(dat_47$Sample_ID))
dat.sample_2 <- subset(dat_47, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_47[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_47$N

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
# JOB SATISFACTION AND LEISURE SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_48 <- subset(dat, `Satisfaction Measure (SM) 1` == 4 & `Satisfaction Measure (SM) 2` == 8)

# Obtain k and N
length(unique(dat_48$Sample_ID))
dat.sample_2 <- subset(dat_48, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_48[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_48$N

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
# FINANCIAL SATISFACTION
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# FINANCIAL SATISFACTION AND SOCIAL SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_56 <- subset(dat, `Satisfaction Measure (SM) 1` == 5 & `Satisfaction Measure (SM) 2` == 6)

# Obtain k and N
length(unique(dat_56$Sample_ID))
dat.sample_2 <- subset(dat_56, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_56[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_56$N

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
# FINANCIAL SATISFACTION AND FAMILY SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_57 <- subset(dat, `Satisfaction Measure (SM) 1` == 5 & `Satisfaction Measure (SM) 2` == 7)

# Obtain k and N
length(unique(dat_57$Sample_ID))
dat.sample_2 <- subset(dat_57, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_57[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_57$N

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
# FINANCIAL SATISFACTION AND LEISURE SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_58 <- subset(dat, `Satisfaction Measure (SM) 1` == 5 & `Satisfaction Measure (SM) 2` == 8)

# Obtain k and N
length(unique(dat_58$Sample_ID))
dat.sample_2 <- subset(dat_58, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_58[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_58$N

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
# SOCIAL SATISFACTION
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# SOCIAL SATISFACTION AND FAMILY SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_67 <- subset(dat, `Satisfaction Measure (SM) 1` == 6 & `Satisfaction Measure (SM) 2` == 7)

# Obtain k and N
length(unique(dat_67$Sample_ID))
dat.sample_2 <- subset(dat_67, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_67[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_67$N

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
# SOCIAL SATISFACTION AND LEISURE SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_68 <- subset(dat, `Satisfaction Measure (SM) 1` == 6 & `Satisfaction Measure (SM) 2` == 8)

# Obtain k and N
length(unique(dat_68$Sample_ID))
dat.sample_2 <- subset(dat_68, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_68[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_68$N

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
# FAMILY SATISFACTION
# -----------------------------------------------------------------------

# -----------------------------------------------------------------------
# FAMILY SATISFACTION AND LEISURE SATISFACTION
# -----------------------------------------------------------------------

# x = Life satisfaction 
# y = Domain satisfaction

dat_78 <- subset(dat, `Satisfaction Measure (SM) 1` == 7 & `Satisfaction Measure (SM) 2` == 8)

# Obtain k and N
length(unique(dat_78$Sample_ID))
dat.sample_2 <- subset(dat_78, AuxVar == 1)
sum(dat.sample_2$N)

## define number and names of manifest variables
nvar <- 6
varnames <- c("x1","x2","x3","y1","y2","y3")
labels <- list(varnames,varnames)

## create correlation matrices out of data 
cormatrices <- readstack(dat_78[,24:38], no.var = nvar, var.names = varnames, diag = FALSE)

## create vector with sample sizes
n <-  dat_78$N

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
